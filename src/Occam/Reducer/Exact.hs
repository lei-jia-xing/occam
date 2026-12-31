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

import Control.Applicative ((<|>))
import Control.Exception (evaluate, throw, throwIO)
import Control.Monad (foldM, guard, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Function (on)
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, groupBy, sortBy, sortOn, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.Unboxed qualified as Unboxed
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)
import Occam.Certificate (
    EarlyRejectCertifier (certExactPrefixLengths),
    buildEarlyRejectCertifier,
    noResultCertificate,
    traceCertificateDecision,
 )
import Occam.Certificate.MissingDef (
    nativeMissingRelationRequirements,
    nativeSqliteTransactionRequirements,
 )
import Occam.Certificate.PrefixCache (
    FailingPrefixCache,
    MissingSymbol (..),
    NativeFailure (..),
    checkFailingPrefix,
    matchingFailingPrefix,
 )
import Occam.Certificate.Signed (RejectionCertificate (..), matchesCertificate)
import Occam.Core.Oracle (InvariantViolation (..), OracleOutcome (..))
import Occam.Core.Semantics (SessionInit)
import Occam.Core.Types (
    EarlyRejectReason (..),
    ResultTrace (..),
    Span (spanStartByte),
    Statement (..),
    StatementId (..),
    traceResultStatement,
 )
import Occam.Frontend.OracleProof (CatalogEffect (..), catalogEffects)
import Occam.Logger (Logger, logInfo')
import Occam.Metrics (FamilyTag (TagUnknown))
import Occam.Parser (
    ColumnTarget (..),
    ParserEdit (..),
    SQLDialect (SQLite),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Pool (OraclePool, poolMetricsStore, poolOracle, poolTrace, reportCandidateCount)
import Occam.Reducer.Config (
    ExactDomain (..),
    ReductionConfig (..),
    ReductionEvidence (..),
    ReductionResult (..),
    ReductionStage (..),
    StageEvent (StatementDeletionLowerBound),
    StageReporter,
 )
import Occam.Reducer.Statement (cutRemovedStatementInts, statementDeletionExtents, statementIdsInt)
import Occam.Reducer.Support (
    columnParseOptions,
    lastMay,
    parseStatements,
    parseStatementsFast,
    parseUnitsOrThrow,
    reuseLatestSQLWithSeed,
    timedReductionStage,
 )
import Occam.Reducer.Syntax.Snapshot (applyParserEdits, bundleBytes, singleBytes)
import Occam.Trace (TraceEvent (..), TraceExactDomain (..))
import Occam.Trace.Runtime (
    bundleDraft,
    deletionDraft,
    editDraft,
    emitTrace,
    noteTraceCandidate,
    recordResultEvidence,
    traceExactCertificate,
    traceReject,
 )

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
    searchExactWithEvidence
        limit
        weights
        incumbent
        []
        Nothing
        (AdjacentExtents IntMap.empty)
        (const (pure ()))
        (const (pure ()))
        oracle
        (pure . explain)

searchExactWithEvidence ::
    Maybe Natural ->
    IntMap Natural ->
    IntSet ->
    [RejectionCertificate] ->
    Maybe [Region] ->
    ExtentEquivalence ->
    (Natural -> IO ()) ->
    (RejectionCertificate -> IO ()) ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> IO (Maybe RejectionCertificate)) ->
    IO ExactSearchResult
searchExactWithEvidence limit weights incumbent initialExclusions projected equivalence reportBound reportCertificate oracle explain
    | incumbent `IntSet.isSubsetOf` domain = do
        reportBound (maybe incumbentCost (min incumbentCost . fst) (Map.lookupMin initialFrontier))
        search initialExclusions initialFrontier initial
    | otherwise = throwIO (InvariantViolation "Exact search incumbent lies outside the edit domain")
    where
        domain = IntMap.keysSet weights
        order = case orderEdits weights equivalence of
            Left err -> throw (InvariantViolation (T.unpack err))
            Right value -> value
        incumbentCost = sum (IntMap.restrictKeys weights incumbent)
        initial = ExactSearchResult incumbent ExactOptimal 0 0 0 [] 0
        initialFrontier = case projected of
            Nothing ->
                let allRanks = IntSet.fromDistinctAscList [0 .. IntMap.size weights - 1]
                 in insertRegion 0 (Region IntSet.empty allRanks False) Map.empty
            Just regions -> foldl' add Map.empty regions
        add frontier region =
            let cost = sum (IntMap.restrictKeys weights (regionKeep region))
                ranked = region {regionUndecided = rankEdits order (regionUndecided region)}
             in insertRegion cost ranked frontier

        search exclusions frontier stats = do
            start <- getMonotonicTimeNSec
            (!candidate, !nodes) <-
                evaluate $
                    runState
                        (runExceptT (cheapestImprovement limit order exclusions incumbentCost frontier))
                        (exactSolverNodes stats)
            end <- getMonotonicTimeNSec
            let counted = stats {exactSolverNodes = nodes, exactSolverNanos = exactSolverNanos stats + (end - start)}
            case candidate of
                Left () -> pure (finish ExactNodeBudgetReached incumbent counted)
                Right Nothing -> do
                    reportBound incumbentCost
                    pure (finish ExactOptimal incumbent counted)
                Right (Just (cost, region, remaining)) -> do
                    -- The next probe still belongs to the frontier until the
                    -- oracle settles. Report its cost before budget checks or IO.
                    reportBound cost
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
                                    reportCertificate certificate
                                    let width = IntSet.size (certificateKeep certificate) + IntSet.size (certificateDelete certificate)
                                        learned = tested {exactCertificateWidths = width : exactCertificateWidths tested}
                                    search (certificate : exclusions) (insertRegion cost region remaining) learned
                                _ -> do
                                    let unchecked = region {regionRejected = True}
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
    fmap fst
        . searchExactStatementsWithEvidence limit pool sql statements (const (pure ()))
        . CallerCertificates

data StatementCertificates
    = CallerCertificates (IntSet -> Maybe RejectionCertificate)
    | NativeCertificates
        !(Maybe FailingPrefixCache)
        !IntSet
        !(Maybe RejectionCertificate)
        !(Maybe [Region])
        !(IntMap (MissingSymbol, IntSet))

data CertificateCoverage = CertificateCoverage
    { preflightPrefixCoverage :: !Int
    , dynamicCoverage :: !Int
    , missingSymbolCoverage :: !Int
    , missingRelationCoverage :: !Int
    , transactionCoverage :: !Int
    }

searchExactStatementsWithEvidence ::
    Maybe Natural ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    (Int -> IO ()) ->
    StatementCertificates ->
    IO ((ByteString, ExactSearchResult), CertificateCoverage)
searchExactStatementsWithEvidence limit pool sql statements reportBound certificates = do
    when (IntMap.size extents /= length statements || any invalid weighted) $
        throwIO
            (InvariantViolation "Exact search requires unique statement IDs and positive source extents")
    let weights = fmap fromIntegral extents
        domain = IntMap.keysSet weights
    coverage <- newIORef (CertificateCoverage 0 0 0 0 0)
    let (initialExclusions, projected, rejectedPrefixes, explain, byteVerdictsOnly) = case certificates of
            CallerCertificates provider -> ([], Nothing, IntSet.empty, pure . provider, False)
            NativeCertificates Nothing prefixes Nothing Nothing _
                | IntSet.null prefixes ->
                    ([], Nothing, IntSet.empty, const (pure Nothing), True)
            NativeCertificates failures prefixes preflight projection requirements ->
                ( maybe [] pure preflight
                , projection
                , prefixes
                , explainRejection coverage prefixes failures requirements
                , False
                )
        equivalence
            -- Projection can force specific ordinals. Partial rejection pins
            -- need the ordinary region partition.
            | not contiguousIds || isJust projected = AdjacentExtents IntMap.empty
            | byteVerdictsOnly
            , Just successors <- separatedExtentCopies extentBytes =
                CanonicalSubsequences successors
            | otherwise = AdjacentExtents (repeatedExtentRuns extentBytes)
    for_ initialExclusions (traceCertificate "initial no-result certificate")
    result <-
        searchExactWithEvidence
            limit
            weights
            domain
            initialExclusions
            projected
            equivalence
            reportBytes
            (traceCertificate "learned rejection certificate")
            (probe coverage rejectedPrefixes)
            explain
    measured <- readIORef coverage
    pure ((render (exactKept result), result), measured)
    where
        weighted = statementDeletionExtents sql statements
        extentBytes =
            [ (unStatementId (stmtId stmt), BS.take width (BS.drop (spanStartByte (stmtSpan stmt)) sql))
            | (stmt, width) <- weighted
            ]
        extents = IntMap.fromList [(unStatementId (stmtId stmt), bytes) | (stmt, bytes) <- weighted]
        invalid (stmt, bytes) = bytes <= 0 || spanStartByte (stmtSpan stmt) < 0
        contiguousIds = map (unStatementId . stmtId) statements == [1 .. length statements]
        preambleBytes = maybe (BS.length sql) (spanStartByte . stmtSpan) (listToMaybe statements)
        reportBytes bound = do
            let lower = preambleBytes + fromIntegral bound
            reportBound lower
            emitTrace (poolTrace pool) (TraceExactBound ExactStatementDeletions lower (BS.length sql))
        traceCertificate origin certificate =
            traceExactCertificate
                (poolTrace pool)
                sql
                origin
                (certificateKeep certificate)
                (certificateDelete certificate)
        draft = deletionDraft "exact-statement-frontier" sql statements
        render
            | contiguousIds = indexedStatementRenderer sql statements
            | otherwise = cutRemovedStatementInts sql statements
        isRejectedPrefix rejectedPrefixes kept =
            not (IntSet.null rejectedPrefixes)
                && not (IntSet.null kept)
                && IntSet.member count rejectedPrefixes
                && IntSet.findMin kept == 1
                && IntSet.findMax kept == count
            where
                count = IntSet.size kept
        probe coverage rejectedPrefixes kept
            | isRejectedPrefix rejectedPrefixes kept = do
                modifyIORef' coverage $ \previous ->
                    previous {preflightPrefixCoverage = preflightPrefixCoverage previous + 1}
                traceReject (poolTrace pool) TagUnknown (draft kept) EarlyRejectExactPrefix 0
                pure OracleRejected
            | otherwise = do
                let candidate = render kept
                noteTraceCandidate (poolTrace pool) candidate (draft kept)
                reportCandidateCount pool candidate (IntSet.size kept)
                poolOracle pool candidate

        explainRejection _ rejectedPrefixes _ _ kept
            | isRejectedPrefix rejectedPrefixes kept = pure Nothing
        explainRejection coverage _ failures requirements kept = do
            matching <- maybe (pure Nothing) (\cache -> matchingFailingPrefix cache (render kept)) failures
            let prefix = do
                    (end, native) <- matching
                    certificate <- prefixCertificate kept end
                    guard
                        ( all
                            (\failure -> nativeFailureOrdinal failure + 1 == IntSet.size (certificateKeep certificate))
                            native
                        )
                    pure certificate
                symbol = matching >>= snd >>= nativeFailureMissingSymbol
                generalized = do
                    certificate <- prefix
                    diagnostic <- symbol
                    (sid, _) <- IntSet.maxView (certificateKeep certificate)
                    (expected, possible) <- IntMap.lookup sid requirements
                    guard
                        (normalize diagnostic == expected && possible `IntSet.isSubsetOf` certificateDelete certificate)
                    pure (diagnostic, RejectionCertificate (IntSet.singleton sid) possible)
                relation = case generalized of
                    Just (MissingRelation _, _) -> True
                    _ -> False
            modifyIORef' coverage $ \previous ->
                previous
                    { dynamicCoverage = dynamicCoverage previous + fromEnum (isJust prefix)
                    , missingSymbolCoverage = missingSymbolCoverage previous + fromEnum (isJust prefix && isJust symbol)
                    , missingRelationCoverage = missingRelationCoverage previous + fromEnum relation
                    , transactionCoverage = transactionCoverage previous + fromEnum (isJust generalized && not relation)
                    }
            -- Keep the failing statement and delete every predecessor that could
            -- supply the missing prerequisite. The other predecessors can vary.
            pure ((snd <$> generalized) <|> prefix)

        normalize = \case
            MissingRelation name -> MissingRelation (T.toLower name)
            MissingSavepoint name -> MissingSavepoint (T.toLower name)
            diagnostic -> diagnostic

        -- Fix the source decisions through the last extent touched by the failing
        -- prefix. Later decisions can only change bytes after this prefix.
        prefixCertificate kept end = pin endAfterPreamble IntSet.empty IntSet.empty weighted
            where
                endAfterPreamble = end - preambleBytes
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
    recordResultEvidence (poolTrace pool) sql (traceResultStatement <$> trace)
    let parseFast = parseStatementsFast (poolMetricsStore pool) dialect
        parse = if isJust trace then parseStatements (poolMetricsStore pool) dialect else parseFast
    parseOriginal <- reuseLatestSQLWithSeed seed parse
    (candidate, evidence) <- timedReductionStage reporter logger StageExactSearch sql do
        (_, units) <- parseOriginal sql
        let statements = map unitStatement units
            cert = buildEarlyRejectCertifier sql units trace
            preflight = trace >>= \native -> noResultCertificate sql statements native cert
            -- A preflight certificate also establishes aligned native boundaries.
            effects = maybe [] (const (catalogEffects dialect sql statements)) preflight
            relations = nativeMissingRelationRequirements effects
            transactions
                | dialect == SQLite, isJust preflight = nativeSqliteTransactionRequirements units
                | otherwise = IntMap.empty
            requirements = IntMap.union relations transactions
            projection = preflight >> trace >>= (`resultProjectionRegions` effects)
        ((out, result), coverage) <-
            searchExactStatementsWithEvidence
                Nothing
                pool
                sql
                statements
                (reporter . StatementDeletionLowerBound)
                (NativeCertificates failures (certExactPrefixLengths cert) preflight projection requirements)
        when (exactStatus result == ExactOptimal) $
            emitTrace (poolTrace pool) (TraceExactBound ExactStatementDeletions (BS.length out) (BS.length out))
        logInfo'
            logger
            "reducer"
            "Exact statement search finished"
            [ ("status", toJSON (show (exactStatus result)))
            , ("probes", toJSON (exactProbes result))
            , ("solver_nodes", toJSON (exactSolverNodes result))
            , ("certificate_widths", toJSON (exactCertificateWidths result))
            , ("no_result_certificate_width", toJSON (IntSet.size . certificateDelete <$> preflight))
            , ("result_projection_regions", toJSON (length <$> projection))
            , ("fallback_rejections", toJSON (exactFallbackRejections result))
            , ("preflight_prefix_certificate_coverage", toJSON (preflightPrefixCoverage coverage))
            , ("dynamic_certificate_coverage", toJSON (dynamicCoverage coverage))
            , ("native_missing_symbol_coverage", toJSON (missingSymbolCoverage coverage))
            , ("missing_relation_certificate_coverage", toJSON (missingRelationCoverage coverage))
            , ("transaction_certificate_coverage", toJSON (transactionCoverage coverage))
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
        timedReductionStage reporter logger StageExactSearch sql do
            parents <- traverse (const (newIORef Map.empty)) runtime
            emitTrace runtime (TraceExactBound ExactReachableRewrites 0 (BS.length sql))
            best <- visit parents sql (HashSet.singleton sql) (Set.singleton (False, BS.length sql, sql))
            emitTrace runtime (TraceExactBound ExactReachableRewrites (BS.length best) (BS.length best))
            pure (best, ())
    pure (ReductionResult out (Just (ExactReductionEvidence out True RewriteDomain)))
    where
        runtime = poolTrace pool
        options = columnParseOptions (reductionColumnMode config) (reductionDialect config)
        visit parents best seen frontier
            | BS.null best = pure best
            | Just ((_, size, current), rest) <- Set.minView frontier = do
                (_, units, bundles) <- parseUnitsOrThrow (poolMetricsStore pool) options current
                let statements = map unitStatement units
                sources <- traverse readIORef parents
                let draft = sources >>= Map.lookup current
                improved <-
                    if size < BS.length best
                        then testCandidate best current (length statements) draft
                        else pure best
                for_ runtime $ \_ ->
                    when (BS.length improved < BS.length best) $
                        emitTrace runtime (TraceExactBound ExactReachableRewrites 0 (BS.length improved))
                -- Prefer children of a verified incumbent; other descendants stay reachable.
                let deferred = current /= improved
                if BS.null improved
                    then pure improved
                    else case (,) <$> parents <*> sources of
                        Nothing ->
                            let candidates = children current statements units bundles (const id) (const id) (const id) (const id)
                                (!seen', !frontier') = foldl' (enqueue deferred size) (seen, rest) candidates
                             in visit Nothing improved seen' frontier'
                        Just (ref, prior) -> do
                            let candidates =
                                    children
                                        current
                                        statements
                                        units
                                        bundles
                                        (\kept bytes -> (bytes, deletionDraft "exact-rewrite-deletion" current statements kept))
                                        (\edit bytes -> (bytes, editDraft "exact-rewrite-edit" current [edit]))
                                        (\target bytes -> (bytes, bundleDraft "exact-rewrite-column-bundle" current target))
                                        (\batch bytes -> (bytes, editDraft "exact-rewrite-batch" current batch))
                                add state@(!seenSoFar, !pending, !known) (bytes, origin)
                                    | alreadySeen size seenSoFar bytes = state
                                    | otherwise =
                                        let (!seenAfter, !pendingAfter) = insertChild deferred seenSoFar pending bytes
                                            !updated = Map.insert bytes origin known
                                         in (seenAfter, pendingAfter, updated)
                                (!seen', !frontier', !origins) =
                                    foldl' add (seen, rest, Map.delete current prior) candidates
                            writeIORef ref origins
                            visit parents improved seen' frontier'
            | otherwise = pure best

        children ::
            ByteString ->
            [Statement] ->
            [StatementUnit] ->
            [ColumnTarget] ->
            (IntSet -> ByteString -> a) ->
            (ParserEdit -> ByteString -> a) ->
            (ColumnTarget -> ByteString -> a) ->
            ([ParserEdit] -> ByteString -> a) ->
            [a]
        children current statements units bundles deletion rewrite column batch =
            let domain = statementIdsInt statements
                deletions =
                    [ deletion kept (cutRemovedStatementInts current statements kept)
                    | sid <- IntSet.toList domain
                    , let kept = IntSet.delete sid domain
                    ]
                edits = concatMap (maybe [] factEdits . unitFacts) units
                rewrites = [rewrite edit bytes | edit <- edits, Just bytes <- [singleBytes current edit]]
                columns =
                    [ column target bytes
                    | target <- filter (isNothing . targetBlocked) bundles
                    , Just bytes <- [bundleBytes current target]
                    ]
                batches
                    | reductionAstBatching config = exactBatches batch current edits
                    | otherwise = []
             in deletions ++ rewrites ++ columns ++ batches

        enqueue deferred parentSize pending@(seen, frontier) bytes
            | alreadySeen parentSize seen bytes = pending
            | otherwise = insertChild deferred seen frontier bytes

        alreadySeen parentSize seen bytes = BS.length bytes >= parentSize || HashSet.member bytes seen
        insertChild deferred seen frontier bytes = (HashSet.insert bytes seen, Set.insert (deferred, BS.length bytes, bytes) frontier)

        testCandidate best bytes count draft = do
            let check = do
                    rejected <- maybe (pure False) (`checkFailingPrefix` bytes) failures
                    pure (if rejected then Just EarlyRejectFailingPrefix else Nothing)
            reason <- maybe check (\origin -> traceCertificateDecision runtime TagUnknown origin check) draft
            if isJust reason
                then pure best
                else do
                    for_ draft (noteTraceCandidate runtime bytes)
                    reportCandidateCount pool bytes count
                    poolOracle pool bytes >>= \case
                        OracleAccepted -> pure bytes
                        OracleRejected -> pure best
                        OracleInconclusive -> throwIO (InvariantViolation "Exact rewrite search received an inconclusive verdict")

exactBatches :: ([ParserEdit] -> ByteString -> a) -> ByteString -> [ParserEdit] -> [a]
exactBatches batchFrom sql edits =
    [ result
    | group <- groupBy ((==) `on` parserEditCategory) (sortOn parserEditCategory edits)
    , first : rest <- tails group
    , result <- extensions [first] rest
    ]
    where
        extensions prefix rest =
            [ result
            | next : after <- tails rest
            , let combined = next : prefix
            , Just bytes <- [applyParserEdits sql combined]
            , result <- batchFrom combined bytes : extensions combined after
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

{- | Keep only the last result query and writes that can affect it.
If the script's CREATE is retained, this simple table has no dependencies on
other tables. If it is deleted, a catalog object of the same name might become
visible, so leave the whole prefix undecided in that region. The native oracle
can rule out the latter region with a missing-relation certificate.
-}
resultProjectionRegions :: ResultTrace -> [(Int, CatalogEffect)] -> Maybe [Region]
resultProjectionRegions trace effects = do
    (_, _, regions) <- foldM add (Map.empty, IntSet.empty, []) (zip [0 ..] effects)
    guard (not (null regions))
    pure (reverse regions)
    where
        add (tables, preceding, regions) (ordinal, (sid, effect)) = case effect of
            CreatesTable table -> do
                guard (not observed && Map.notMember table tables)
                pure (Map.insert table (sid, IntSet.empty) tables, nextPrefix, regions)
            InsertsIntoTable table -> do
                guard (not observed)
                (creator, inserts) <- Map.lookup table tables
                pure
                    (Map.insert table (creator, IntSet.insert sid inserts) tables, nextPrefix, regions)
            ReadsTable table -> do
                guard observed
                (creator, inserts) <- Map.lookup table tables
                let local = Region (IntSet.fromList [creator, sid]) inserts False
                    catalog = Region (IntSet.singleton sid) (IntSet.delete creator preceding) False
                pure (tables, nextPrefix, catalog : local : regions)
            ReadsConstant -> do
                guard observed
                -- In this fragment no predecessor changes a literal query's
                -- rows or metadata. A mismatch in the native preflight rules
                -- out every subset whose last result comes from this query.
                let nextRegions
                        | traceDeterministic trace && IntSet.notMember ordinal (tracePrefixMatchIndices trace) = regions
                        | otherwise = Region (IntSet.singleton sid) IntSet.empty False : regions
                pure (tables, nextPrefix, nextRegions)
            UnknownCatalogEffect -> Nothing
            where
                observed = IntSet.member ordinal (traceResultIndices trace)
                nextPrefix = IntSet.insert sid preceding

type SearchBudget = ExceptT () (State Natural)

-- The exact domain uses consecutive source-order IDs here. Visit only kept
-- IDs and take one original slice per consecutive run, including the preamble.
indexedStatementRenderer :: ByteString -> [Statement] -> IntSet -> ByteString
indexedStatementRenderer sql statements = render
    where
        render kept = case IntSet.toAscList kept of
            [] -> preamble
            first : rest
                | first == 1 -> BS.concat (chunks 0 first rest)
                | BS.null preamble -> BS.concat (chunks (offset (first - 1)) first rest)
                | otherwise -> BS.concat (preamble : chunks (offset (first - 1)) first rest)
        offsets = Unboxed.fromList (map (spanStartByte . stmtSpan) statements ++ [BS.length sql])
        offset index = offsets Unboxed.! index
        preamble = BS.take (offset 0) sql
        slice start end = BS.take (offset end - start) (BS.drop start sql)
        chunks !start !end = \case
            [] -> [slice start end]
            next : rest
                | next == end + 1 -> chunks start next rest
                | otherwise -> slice start end : chunks (offset (next - 1)) next rest

data ExtentEquivalence
    = AdjacentExtents !(IntMap (Int, Int))
    | CanonicalSubsequences !(Unboxed.Vector Int)

-- A run can keep any number of copies. Keeping the first copies renders
-- exactly the same bytes as any other choice of that many copies in the run.
repeatedExtentRuns :: [(Int, ByteString)] -> IntMap (Int, Int)
repeatedExtentRuns = IntMap.fromDistinctAscList . concatMap bounds . groupBy ((==) `on` snd)
    where
        bounds ((first, _) : rest)
            | Just (end, _) <- lastMay rest = [(sid, (first, end)) | sid <- [first .. end]]
        bounds _ = []

-- Each entry gives the next source ID with the same bytes, or zero. Use
-- subsequences when equal bytes can occur on both sides of a different extent.
separatedExtentCopies :: [(Int, ByteString)] -> Maybe (Unboxed.Vector Int)
separatedExtentCopies extents
    | separated = Just (Unboxed.fromList successors)
    | otherwise = Nothing
    where
        (_, separated, successors) = foldl' add (HashMap.empty, False, []) (reverse extents)
        add (!positions, !seen, later) (sid, bytes) =
            let (previous, updated) = HashMap.alterF (,Just sid) bytes positions
                !next = fromMaybe 0 previous
             in (updated, seen || next > sid + 1, next : later)

data Region = Region
    { regionKeep :: !IntSet
    , regionUndecided :: !IntSet
    , regionRejected :: !Bool
    }

data EditOrder = EditOrder
    { editsByRank :: !(Vector (Int, Natural))
    , rankById :: IntMap Int
    -- ^ The unrestricted exact-verdict path needs only rank-to-ID lookups.
    , runsByRank :: !(IntMap (Int, Int))
    , suffixChoices :: Maybe (Vector IntSet)
    }

orderEdits :: IntMap Natural -> ExtentEquivalence -> Either T.Text EditOrder
orderEdits weights equivalence =
    let edits = Vector.fromList (sortBy (compare `on` snd) (IntMap.toAscList weights))
        ranks = IntMap.fromList [(sid, rank) | (rank, (sid, _)) <- zip [0 ..] (Vector.toList edits)]
        rankOf sid = ranks IntMap.! sid
        repeatedValid =
            case equivalence of
                AdjacentExtents repeated ->
                    all (`IntMap.member` ranks) (IntMap.keys repeated)
                        && all (\(first, end) -> IntMap.member first ranks && IntMap.member end ranks) (IntMap.elems repeated)
                CanonicalSubsequences _ -> True
        successorsValid =
            case equivalence of
                AdjacentExtents _ -> True
                CanonicalSubsequences successors ->
                    let lastId = Unboxed.length successors
                     in lastId == IntMap.size weights
                            && all (`IntMap.member` ranks) [1 .. lastId]
                            && all
                                (\sid -> let next = successors Unboxed.! (sid - 1) in next == 0 || IntMap.member next ranks)
                                [1 .. lastId]
        valid = repeatedValid && successorsValid
        runs =
            case equivalence of
                AdjacentExtents repeated ->
                    IntMap.fromList
                        [(rankOf sid, (rankOf first, rankOf end)) | (sid, (first, end)) <- IntMap.toList repeated]
                CanonicalSubsequences _ -> IntMap.empty
        suffixes =
            case equivalence of
                AdjacentExtents _ -> Nothing
                CanonicalSubsequences successors ->
                    let lastId = Unboxed.length successors
                        (_, choices) = foldl' (addChoice successors) (IntSet.empty, [IntSet.empty]) [lastId, lastId - 1 .. 1]
                     in Just (Vector.fromList choices)
        -- Store the first occurrence of each extent after each source ordinal.
        -- Consecutive suffixes share all unaffected branches of the IntSet.
        addChoice successors (!heads, rest) sid =
            let next = successors Unboxed.! (sid - 1)
                others = if next == 0 then heads else IntSet.delete (rankOf next) heads
                !updated = IntSet.insert (rankOf sid) others
             in (updated, updated : rest)
     in if valid
            then Right (EditOrder edits ranks runs suffixes)
            else Left "EditOrder invariant violated: extent IDs and equivalence metadata are inconsistent"

rankEdits :: EditOrder -> IntSet -> IntSet
rankEdits order = IntSet.map (rankById order IntMap.!)

data FrontierEntry
    = ReadyRegion !Region
    | PendingSplit !Natural !IntSet !IntSet !Int !IntSet

type Frontier = Map Natural [FrontierEntry]

insertRegion :: Natural -> Region -> Frontier -> Frontier
insertRegion cost region = Map.insertWith (++) cost [ReadyRegion region]

{- | Each queued region fixes decisions for disjoint parts of the edit domain.
Its lower bound is attained by keeping only its forced units. When that mask
matches a rejection certificate, every remaining completion must keep at
least one of the certificate's deleted pins. Split by the first such pin kept.

Visit split pins in weight order. A pending split stores the rest of those
branches under the parent cost plus the cheapest remaining pin weight. A
repeated extent can force extra copies, in which case its materialized region
rejoins the queue at the actual cost before it can be probed.

In canonical subsequence search the kept IDs form an output prefix. Each split
pin extends that prefix by a different extent at its earliest position.
-}
cheapestImprovement ::
    Maybe Natural ->
    EditOrder ->
    [RejectionCertificate] ->
    Natural ->
    Frontier ->
    SearchBudget (Maybe (Natural, Region, Frontier))
cheapestImprovement limit order exclusions incumbentCost = visit
    where
        unit rank = editsByRank order Vector.! rank

        visit frontier = case Map.minViewWithKey frontier of
            Just ((cost, entry : sameCost), higherCosts) ->
                let rest = if null sameCost then higherCosts else Map.insert cost sameCost higherCosts
                 in case entry of
                        ReadyRegion region -> inspect cost region rest
                        PendingSplit base kept undecided rank pins ->
                            let (added, region, siblings, laterPins) = splitChoice kept undecided rank pins
                                remaining = deferSplit base kept siblings laterPins rest
                                actual = base + added
                             in if actual == cost
                                    then inspect actual region remaining
                                    else visit (if actual < incumbentCost then insertRegion actual region remaining else remaining)
            _ -> pure Nothing

        inspect cost region rest = do
            nodes <- lift get
            when (maybe False (nodes >=) limit) (throwE ())
            lift (put $! nodes + 1)
            let kept = regionKeep region
                undecided = regionUndecided region
                pins
                    | regionRejected region = Just $ case suffixChoices order of
                        Just suffixes | IntSet.null kept -> suffixes Vector.! 0
                        _ -> undecided
                    | otherwise = do
                        cert <- find (`matchesCertificate` kept) exclusions
                        pure (IntSet.intersection (rankEdits order (certificateDelete cert)) undecided)
            case pins of
                Nothing | cost < incumbentCost -> pure (Just (cost, region, rest))
                Nothing -> pure Nothing
                Just choices -> visit (deferSplit cost kept undecided choices rest)

        deferSplit base kept undecided choices frontier
            | Just (rank, laterPins) <- IntSet.minView choices
            , let bound = base + snd (unit rank)
            , bound < incumbentCost =
                Map.insertWith (++) bound [PendingSplit base kept undecided rank laterPins] frontier
            | otherwise = frontier

        splitChoice kept undecided rank pins
            | Just suffixes <- suffixChoices order =
                (weight, Region (IntSet.insert sid kept) (suffixes Vector.! sid) False, undecided, pins)
            | otherwise = splitOrdinary kept undecided rank pins
            where
                (sid, weight) = unit rank

        splitOrdinary kept undecided rank pins = case IntMap.lookup rank (runsByRank order) of
            Nothing ->
                let remaining = IntSet.delete rank undecided
                 in (weight, Region (IntSet.insert sid kept) remaining False, remaining, pins)
            Just (first, end) ->
                -- Keeping this pin forces earlier copies. Its sibling regions
                -- delete this copy and all later copies in this run.
                let (smaller, greater) = IntSet.split rank undecided
                    (before, hasFirst, earlierCopies) = IntSet.splitMember first smaller
                    copies = if hasFirst then IntSet.insert first earlierCopies else earlierCopies
                    forced = IntSet.insert rank copies
                    nextKept = IntSet.foldl' (\acc copy -> IntSet.insert (fst (unit copy)) acc) kept forced
                    remaining = IntSet.union before greater
                    siblings = IntSet.union smaller (snd (IntSet.split end greater))
                    laterPins = snd (IntSet.split end pins)
                    added = fromIntegral (IntSet.size forced) * weight
                 in (added, Region nextKept remaining False, siblings, laterPins)
            where
                (sid, weight) = unit rank
