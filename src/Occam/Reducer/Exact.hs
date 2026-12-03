-- | Exact statement-deletion search using verified rejection certificates.
module Occam.Reducer.Exact (
    RejectionCertificate (..),
    matchesCertificate,
    ExactSearchResult (..),
    ExactSearchStatus (..),
    searchExactFromAccepted,
    searchExactFromIncumbent,
    searchExactAcceptedStatements,
    exactStatementAuditEvidence,
    reduceExactStatementDomain,
    reduceExactRewriteDomain,
) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Function (on)
import Data.HashSet qualified as HashSet
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, groupBy, sortOn, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)
import Occam.Certificate (buildEarlyRejectCertifier, missingDefinitionCertificate)
import Occam.Certificate.PrefixCache (
    FailingPrefixCache,
    NativeFailure (..),
    checkFailingPrefix,
    matchingFailingPrefixLength,
    matchingNativeFailure,
 )
import Occam.Certificate.Signed (RejectionCertificate (..), matchesCertificate)
import Occam.Core.Oracle (OracleOutcome (..))
import Occam.Core.Semantics (SessionInit)
import Occam.Core.Types (ResultTrace, Span (spanStartByte), Statement (..), StatementId (..))
import Occam.Logger (Logger, logInfo')
import Occam.Parser (
    ColumnTarget (..),
    ParserEdit (..),
    SQLDialect,
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Pool (OraclePool, poolMetricsStore, poolOracle, reportCandidateCount)
import Occam.Reducer.Config (
    ExactDomain (..),
    ReductionConfig (..),
    ReductionEvidence (..),
    ReductionResult (..),
    ReductionStage (..),
    StageReporter,
 )
import Occam.Reducer.Statement (cutRemovedStatementInts, statementDeletionExtents, statementIdsInt)
import Occam.Reducer.Support (
    columnParseOptions,
    parseStatements,
    parseStatementsFast,
    parseUnitsOrThrow,
    reuseLatestSQLWithSeed,
    timedReductionStage,
 )
import Occam.Reducer.Syntax.Snapshot (applyParserEdits, bundleBytes, singleBytes)

data ExactSearchStatus
    = ExactOptimal
    | ExactNodeBudgetReached
    | ExactOracleInconclusive
    deriving (Eq, Show)

data ExactSearchResult = ExactSearchResult
    { exactKept :: !IntSet
    , exactStatus :: !ExactSearchStatus
    , exactProbes :: !Natural
    , exactSolverNodes :: !Natural
    , exactSolverNanos :: !Word64
    , exactCertificateWidths :: ![Int]
    , exactFallbackRejections :: !Natural
    }
    deriving (Eq, Show)

{- | Minimize the sum of retained weights in the full binary deletion domain.
The keys are stable edit IDs and the all-kept assignment must have been accepted
by this deterministic oracle. The optional node budget is cumulative across all
optimizer invocations. Limits and inconclusive verdicts return the accepted input
with an interrupted status.

The certificate provider is scoped to this domain and oracle context. It may
return evidence only when every matching completion rejects. It receives only
definitely rejected masks. Malformed certificates fall back to exact verdicts.
-}
searchExactFromAccepted ::
    Maybe Natural ->
    IntMap Natural ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO ExactSearchResult
searchExactFromAccepted limit weights = searchExactFromIncumbent limit weights (IntMap.keysSet weights)

{- | Improve an accepted incumbent in a fixed domain. The incumbent may be a
strict subset of the domain. All probes can still use the entire domain.
-}
searchExactFromIncumbent ::
    Maybe Natural ->
    IntMap Natural ->
    IntSet ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO ExactSearchResult
searchExactFromIncumbent limit weights incumbent oracle explain =
    searchExactWithEvidence limit weights incumbent oracle (pure . explain)

searchExactWithEvidence ::
    Maybe Natural ->
    IntMap Natural ->
    IntSet ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> IO (Maybe RejectionCertificate)) ->
    IO ExactSearchResult
searchExactWithEvidence limit weights incumbent oracle explain
    | incumbent `IntSet.isSubsetOf` domain = search [] initialFrontier initial
    | otherwise = ioError (userError "Exact search incumbent lies outside the edit domain")
    where
        domain = IntMap.keysSet weights
        incumbentCost = sum (IntMap.restrictKeys weights incumbent)
        initial = ExactSearchResult incumbent ExactOptimal 0 0 0 [] 0
        initialFrontier = insertRegion 0 (Region IntSet.empty IntSet.empty Nothing) Map.empty

        search exclusions frontier stats = do
            start <- getMonotonicTimeNSec
            (!candidate, !nodes) <-
                evaluate $
                    runState
                        (runExceptT (cheapestImprovement limit weights exclusions incumbentCost frontier))
                        (exactSolverNodes stats)
            end <- getMonotonicTimeNSec
            let counted = stats {exactSolverNodes = nodes, exactSolverNanos = exactSolverNanos stats + (end - start)}
            case candidate of
                Left () -> pure (finish ExactNodeBudgetReached incumbent counted)
                Right Nothing -> pure (finish ExactOptimal incumbent counted)
                Right (Just (cost, region, remaining)) -> do
                    let kept = regionKeep region
                    outcome <- oracle kept
                    let tested = counted {exactProbes = exactProbes counted + 1}
                    case outcome of
                        OracleAccepted -> pure (finish ExactOptimal kept tested)
                        OracleInconclusive -> pure (finish ExactOracleInconclusive incumbent tested)
                        OracleRejected -> do
                            evidence <- explain kept
                            case evidence of
                                Just certificate | validFor kept certificate -> do
                                    let width = IntSet.size (certificateKeep certificate) + IntSet.size (certificateDelete certificate)
                                        learned = tested {exactCertificateWidths = width : exactCertificateWidths tested}
                                    search (certificate : exclusions) (insertRegion cost region remaining) learned
                                _ -> do
                                    let exact = RejectionCertificate kept (domain `IntSet.difference` kept)
                                        unchecked = region {regionExactRejection = Just exact}
                                        learned = tested {exactFallbackRejections = exactFallbackRejections tested + 1}
                                    search exclusions (insertRegion cost unchecked remaining) learned

        finish status kept stats =
            stats
                { exactStatus = status
                , exactKept = kept
                , exactCertificateWidths = reverse (exactCertificateWidths stats)
                }

        validFor kept certificate =
            certificateDelete certificate `IntSet.isSubsetOf` domain
                && matchesCertificate certificate kept
                && not (matchesCertificate certificate incumbent)

{- | Search exact source-byte deletions after a successful preflight. Statement
IDs and extents come from a single parse of the accepted source snapshot.
-}
searchExactAcceptedStatements ::
    Maybe Natural ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO (ByteString, ExactSearchResult)
searchExactAcceptedStatements limit pool sql statements =
    fmap fst . searchExactStatementsWithEvidence limit pool sql statements . CallerCertificates

data StatementCertificates
    = CallerCertificates (IntSet -> Maybe RejectionCertificate)
    | NativeCertificates !(Maybe FailingPrefixCache) (IntSet -> Maybe RejectionCertificate)

data CertificateCoverage = CertificateCoverage
    { dynamicCoverage :: !Int
    , staticCoverage :: !Int
    , missingSymbolCoverage :: !Int
    }

searchExactStatementsWithEvidence ::
    Maybe Natural ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    StatementCertificates ->
    IO ((ByteString, ExactSearchResult), CertificateCoverage)
searchExactStatementsWithEvidence limit pool sql statements certificates = do
    when (IntMap.size extents /= length statements || any invalid weighted) $
        ioError (userError "Exact search requires unique statement IDs and positive source extents")
    let weights = fmap fromIntegral extents
    coverage <- newIORef (CertificateCoverage 0 0 0)
    let explain = case certificates of
            CallerCertificates provider -> pure . provider
            NativeCertificates failures baseline -> explainRejection coverage failures baseline
    result <- searchExactWithEvidence limit weights (IntMap.keysSet weights) probe explain
    measured <- readIORef coverage
    pure ((render (exactKept result), result), measured)
    where
        weighted = statementDeletionExtents sql statements
        extents = IntMap.fromList [(unStatementId (stmtId stmt), bytes) | (stmt, bytes) <- weighted]
        invalid (stmt, bytes) = bytes <= 0 || spanStartByte (stmtSpan stmt) < 0
        render = cutRemovedStatementInts sql statements
        probe kept = do
            let candidate = render kept
            reportCandidateCount pool candidate (IntSet.size kept)
            poolOracle pool candidate

        explainRejection coverage failures explain kept = do
            (dynamic, symbol) <- case failures of
                Nothing -> pure (Nothing, Nothing)
                Just cache -> do
                    let candidate = render kept
                    matching <- matchingFailingPrefixLength cache candidate
                    native <- matchingNativeFailure cache candidate
                    pure
                        ( do
                            certificate <- matching >>= prefixCertificate kept
                            if all
                                (\failure -> nativeFailureOrdinal failure + 1 == IntSet.size (certificateKeep certificate))
                                native
                                then Just certificate
                                else Nothing
                        , native >>= nativeFailureMissingSymbol
                        )
            let static = explain kept
            modifyIORef' coverage $ \previous ->
                CertificateCoverage
                    (dynamicCoverage previous + fromEnum (isJust dynamic))
                    (staticCoverage previous + fromEnum (isJust static))
                    (missingSymbolCoverage previous + fromEnum (isJust dynamic && isJust symbol))
            -- The static model is a coverage baseline. A reference can resolve
            -- to an engine catalog object after a script-defined name is deleted.
            -- Only the observed failing prefix can rule out these completions.
            pure dynamic

        -- Fix the source decisions through the last extent touched by the failing
        -- prefix. Later decisions can only change bytes after this prefix.
        prefixCertificate kept end = pin endAfterPreamble IntSet.empty IntSet.empty weighted
            where
                endAfterPreamble = end - maybe (BS.length sql) (spanStartByte . stmtSpan) (listToMaybe statements)
                pin remaining keptPins deletedPins rest
                    | remaining <= 0 = Just (RejectionCertificate keptPins deletedPins)
                    | otherwise = case rest of
                        [] -> Nothing
                        (stmt, width) : more
                            | let sid = unStatementId (stmtId stmt)
                            , IntSet.member sid kept ->
                                pin (remaining - width) (IntSet.insert sid keptPins) deletedPins more
                            | otherwise ->
                                pin remaining keptPins (IntSet.insert (unStatementId (stmtId stmt)) deletedPins) more

-- | Production exact search. The caller has preflighted the original SQL.
reduceExactStatementDomain ::
    Maybe (ByteString, (SessionInit, [StatementUnit])) ->
    Maybe FailingPrefixCache ->
    (ByteString -> IO (Maybe ResultTrace)) ->
    StageReporter ->
    SQLDialect ->
    Logger ->
    OraclePool ->
    ByteString ->
    IO ReductionResult
reduceExactStatementDomain seed failures lookupTrace reporter dialect logger pool sql = do
    trace <- lookupTrace sql
    let parseFast = parseStatementsFast (poolMetricsStore pool) dialect
        parse = if isJust trace then parseStatements (poolMetricsStore pool) dialect else parseFast
    parseOriginal <- reuseLatestSQLWithSeed seed parse
    (candidate, evidence) <- timedReductionStage reporter logger StageExactSearch sql do
        (_, units) <- parseOriginal sql
        let statements = map unitStatement units
            cert = buildEarlyRejectCertifier sql units trace
        ((out, result), coverage) <-
            searchExactStatementsWithEvidence
                Nothing
                pool
                sql
                statements
                (NativeCertificates failures (missingDefinitionCertificate cert))
        logInfo'
            logger
            "reducer"
            "Exact statement search finished"
            [ ("status", toJSON (show (exactStatus result)))
            , ("probes", toJSON (exactProbes result))
            , ("solver_nodes", toJSON (exactSolverNodes result))
            , ("certificate_widths", toJSON (exactCertificateWidths result))
            , ("fallback_rejections", toJSON (exactFallbackRejections result))
            , ("dynamic_certificate_coverage", toJSON (dynamicCoverage coverage))
            , ("static_certificate_coverage", toJSON (staticCoverage coverage))
            , ("native_missing_symbol_coverage", toJSON (missingSymbolCoverage coverage))
            ]
        reparsed <- if out == sql then pure units else snd <$> parseFast out
        let auditEvidence = exactStatementAuditEvidence sql statements out (map unitStatement reparsed) result
        pure
            ( out
            , if exactStatus result == ExactOptimal
                then Just (ExactReductionEvidence out (isJust auditEvidence) OriginalStatementDomain)
                else Nothing
            )
    pure (ReductionResult candidate evidence)

{- | Minimize over descendants of the accepted input under strictly shrinking
deletions and frontend rewrites. Oracle verdicts constrain the output only.
A rejected snapshot can still expose rewrites on a path to the optimum.
-}
reduceExactRewriteDomain ::
    Maybe FailingPrefixCache ->
    StageReporter ->
    ReductionConfig ->
    Logger ->
    OraclePool ->
    ByteString ->
    IO ReductionResult
reduceExactRewriteDomain failures reporter config logger pool sql = do
    (out, ()) <-
        timedReductionStage reporter logger StageExactSearch sql $
            (,()) <$> visit sql (HashSet.singleton sql) (Set.singleton (BS.length sql, sql))
    pure (ReductionResult out (Just (ExactReductionEvidence out True RewriteDomain)))
    where
        options = columnParseOptions (reductionColumnMode config) (reductionDialect config)
        visit best seen frontier
            | BS.null best = pure best
            | Just ((size, current), rest) <- Set.minView frontier = do
                (_, units, bundles) <- parseUnitsOrThrow (poolMetricsStore pool) options current
                let statements = map unitStatement units
                improved <-
                    if size < BS.length best
                        then testCandidate best current (length statements)
                        else pure best
                if BS.null improved
                    then pure improved
                    else do
                        let domain = statementIdsInt statements
                            deletions =
                                [ cutRemovedStatementInts current statements (IntSet.delete sid domain)
                                | sid <- IntSet.toList domain
                                ]
                            edits = concatMap (maybe [] factEdits . unitFacts) units
                            rewrites = mapMaybe (singleBytes current) edits
                            columns = mapMaybe (bundleBytes current) (filter (isNothing . targetBlocked) bundles)
                            batches
                                | reductionAstBatching config = exactBatches current edits
                                | otherwise = []
                            (!seen', !frontier') = foldl' (enqueue size) (seen, rest) (deletions ++ rewrites ++ columns ++ batches)
                        visit improved seen' frontier'
            | otherwise = pure best

        enqueue parentSize (!seen, !frontier) bytes
            | BS.length bytes >= parentSize || HashSet.member bytes seen = (seen, frontier)
            | otherwise = (HashSet.insert bytes seen, Set.insert (BS.length bytes, bytes) frontier)

        testCandidate best candidate count = do
            certified <- maybe (pure False) (`checkFailingPrefix` candidate) failures
            if certified
                then pure best
                else do
                    reportCandidateCount pool candidate count
                    poolOracle pool candidate >>= \case
                        OracleAccepted -> pure candidate
                        OracleRejected -> pure best
                        OracleInconclusive -> ioError (userError "Exact rewrite search received an inconclusive verdict")

exactBatches :: ByteString -> [ParserEdit] -> [ByteString]
exactBatches sql edits =
    [ bytes
    | group <- groupBy ((==) `on` parserEditCategory) (sortOn parserEditCategory edits)
    , first : rest <- tails group
    , bytes <- extensions [first] rest
    ]
    where
        extensions prefix rest =
            [ result
            | next : after <- tails rest
            , let combined = next : prefix
            , Just bytes <- [applyParserEdits sql combined]
            , result <- bytes : extensions combined after
            ]

{- | Reuse the fixed-domain proof when the normal audit's reparse has exactly
the retained deletion boundaries. Every singleton deletion then lies in the
proven domain and strictly improves the byte cost.
-}
exactStatementAuditEvidence ::
    ByteString ->
    [Statement] ->
    ByteString ->
    [Statement] ->
    ExactSearchResult ->
    Maybe ReductionEvidence
exactStatementAuditEvidence base original sql reparsed result
    | exactStatus result == ExactOptimal
    , originalDeletionBoundaries base original sql reparsed (exactKept result)
    , sql == cutRemovedStatementInts base original (exactKept result) =
        Just (ReductionEvidence sql True)
    | otherwise = Nothing

originalDeletionBoundaries ::
    ByteString -> [Statement] -> ByteString -> [Statement] -> IntSet -> Bool
originalDeletionBoundaries base original sql reparsed kept =
    all (> 0) retainedLengths
        && scanl (+) preamble retainedLengths == map start reparsed ++ [BS.length sql]
    where
        start = spanStartByte . stmtSpan
        preamble = maybe (BS.length base) start (listToMaybe original)
        retainedLengths =
            [ bytes
            | (stmt, bytes) <- statementDeletionExtents base original
            , IntSet.member (unStatementId (stmtId stmt)) kept
            ]

type SearchBudget = ExceptT () (State Natural)

data Region = Region
    { regionKeep :: !IntSet
    , regionDelete :: !IntSet
    , regionExactRejection :: !(Maybe RejectionCertificate)
    }

type Frontier = Map Natural [Region]

insertRegion :: Natural -> Region -> Frontier -> Frontier
insertRegion cost region = Map.insertWith (++) cost [region]

{- | Each queued region fixes decisions for disjoint parts of the edit domain.
Its lower bound is attained by keeping only its forced units. When that mask
matches a rejection certificate, every remaining completion must keep at
least one of the certificate's deleted pins. Split by the first such pin kept.
The frontier survives across oracle calls. Exact rejections only need to split
the region that generated the rejected mask.
-}
cheapestImprovement ::
    Maybe Natural ->
    IntMap Natural ->
    [RejectionCertificate] ->
    Natural ->
    Frontier ->
    SearchBudget (Maybe (Natural, Region, Frontier))
cheapestImprovement limit weights exclusions incumbentCost = visit
    where
        visit frontier = case Map.minViewWithKey frontier of
            Just ((cost, region : sameCost), higherCosts) -> do
                nodes <- lift get
                when (maybe False (nodes >=) limit) (throwE ())
                lift (put $! nodes + 1)
                let rest = if null sameCost then higherCosts else Map.insert cost sameCost higherCosts
                    kept = regionKeep region
                    deleted = regionDelete region
                    violated = case regionExactRejection region of
                        Just exact -> Just exact
                        Nothing -> find (`matchesCertificate` kept) exclusions
                case violated of
                    Nothing | cost < incumbentCost -> pure (Just (cost, region, rest))
                    Nothing -> pure Nothing
                    Just certificate ->
                        visit
                            (splitRegion cost kept deleted (certificateDelete certificate `IntSet.difference` deleted) rest)
            _ -> pure Nothing

        splitRegion cost kept = go
            where
                go !deleted pins !frontier = case IntSet.minView pins of
                    Nothing -> frontier
                    Just (sid, rest) ->
                        let nextCost = cost + (weights IntMap.! sid)
                            next = Region (IntSet.insert sid kept) deleted Nothing
                            frontier' =
                                if nextCost < incumbentCost
                                    then insertRegion nextCost next frontier
                                    else frontier
                         in go (IntSet.insert sid deleted) rest frontier'
