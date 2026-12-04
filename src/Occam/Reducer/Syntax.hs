-- | Intra-statement syntax rewrite fixed-point driver.
module Occam.Reducer.Syntax (
    reduceSyntaxWithDialect,
) where

import Control.Monad (foldM)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.HashSet qualified as HashSet
import Data.IORef (IORef, newIORef, readIORef)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Occam.Certificate (EarlyRejectTracker, emptyEarlyRejectCertifier)
import Occam.Core.Types (ResultTrace)
import Occam.Logger (Logger, logDebug', logInfo')
import Occam.Parser (
    ColumnTarget,
    ParseOptions (parseSyntaxOnly),
    ParserEdit,
    ParserEditCategory (..),
    StatementUnit (unitStatement),
 )
import Occam.Pool (OraclePool, poolMetricsStore)
import Occam.Reducer.Config (
    LiteralDeferralMode (..),
    ReductionConfig (..),
    astBatchPolicy,
    deferLiteralVariantsPolicy,
    deferRecursivePredicatesPolicy,
    distributedLiteralBatchPolicy,
    syntaxPolicyName,
 )
import Occam.Reducer.Statement (statementIdsInt)
import Occam.Reducer.Support (buildCertifierTracked, changedStatementIds, seconds)
import Occam.Reducer.Syntax.Batches (runCategoryBatches, runDeferredLiteralBatches)
import Occam.Reducer.Syntax.Execute (
    exhaustSyntaxCategory,
    exhaustSyntaxStream,
 )
import Occam.Reducer.Syntax.Index (
    EditBucket (..),
    SyntaxCandidate (..),
    SyntaxContext (..),
    SyntaxIndex,
    SyntaxStats (..),
    bucketCandidatesFrom,
    syntaxCategoryOrder,
    syntaxCategoryOrderName,
 )
import Occam.Reducer.Syntax.Snapshot (parseSyntaxSnapshot)

-- | Intra-statement AST\/syntax rewrite pass honoring column bundles, deferral policies, and early rejection.
reduceSyntaxWithDialect ::
    ReductionConfig ->
    EarlyRejectTracker ->
    (ByteString -> IO (Maybe ResultTrace)) ->
    ([StatementUnit] -> ByteString -> IO IntSet) ->
    Logger ->
    ParseOptions ->
    OraclePool ->
    (ParserEdit -> Bool) ->
    ByteString ->
    IO ByteString
reduceSyntaxWithDialect config tracker lookupTrace dirtyScope logger options pool shouldRun initialSQL = do
    rejectedBatches <- newIORef HashSet.empty
    let mode = reductionColumnMode config
        groupByWriteTarget = reductionDistributedLiteralBatches config && not (reductionAstBatching config)
        context =
            SyntaxContext
                { syntaxLogger = logger
                , syntaxStore = poolMetricsStore pool
                , syntaxPool = pool
                , syntaxShouldRun = shouldRun
                , syntaxMode = mode
                , syntaxDistributedLiteralBatches = reductionDistributedLiteralBatches config
                , syntaxDeferLiteralVariants = reductionDeferLiteralVariants config
                , syntaxDeferRecursivePredicates = reductionDeferRecursivePredicates config
                , syntaxAstBatching = reductionAstBatching config
                , syntaxRejectedBatches = rejectedBatches
                , syntaxKeepChunks = False
                , syntaxOptions = options {parseSyntaxOnly = parseSyntaxOnly options && not groupByWriteTarget}
                , syntaxEarlyReject = reductionEarlyReject config
                , syntaxTracker = tracker
                , syntaxCert = emptyEarlyRejectCertifier
                , syntaxLookupTrace = lookupTrace
                , syntaxDirtyScope = dirtyScope
                }
    logDebug'
        logger
        "reducer"
        "Using ordinal-forward syntax candidate schedule"
        [
            ( "search_policy"
            , toJSON
                ( syntaxPolicyName mode
                    <> distributedLiteralBatchPolicy (reductionDistributedLiteralBatches config)
                    <> deferLiteralVariantsPolicy (reductionDeferLiteralVariants config)
                    <> deferRecursivePredicatesPolicy (reductionDeferRecursivePredicates config)
                    <> astBatchPolicy (reductionAstBatching config)
                )
            )
        , ("category_order", toJSON (syntaxCategoryOrderName mode))
        ]
    stats <- newIORef (SyntaxStats 0 0 0)
    result <- runSyntaxFixedPoint context stats Nothing initialSQL
    logSyntaxStats logger =<< readIORef stats
    pure result

{- | After a productive cycle, converge the changed units and their dependents
before confirming on the whole script. The dependency graph only orders probes.
-}
runSyntaxFixedPoint ::
    SyntaxContext -> IORef SyntaxStats -> Maybe [StatementUnit] -> ByteString -> IO ByteString
runSyntaxFixedPoint context stats previous currentSQL = do
    (units, index, bundles) <- parseSyntaxSnapshot context currentSQL
    local <- refreshSyntaxCert context currentSQL units
    dirty <- case previous of
        Just old
            | let changedCount = IntSet.size (changedStatementIds old units)
            , changedCount > 0 && changedCount < length units ->
                syntaxDirtyScope context old currentSQL
        _ -> pure IntSet.empty
    if IntSet.null dirty
        then confirm local currentSQL units index bundles Nothing
        else do
            settled <- convergeDirty local stats dirty currentSQL units index bundles
            if settled == currentSQL
                then do
                    let clean = statementIdsInt (map unitStatement units) `IntSet.difference` dirty
                    confirm local currentSQL units index bundles (Just clean)
                else do
                    (freshUnits, freshIndex, freshBundles) <- parseSyntaxSnapshot context settled
                    fresh <- refreshSyntaxCert context settled freshUnits
                    confirm fresh settled freshUnits freshIndex freshBundles Nothing
    where
        confirm local sql units index bundles clean =
            sweepSyntaxCategories
                local
                stats
                units
                clean
                sql
                units
                index
                bundles
                (syntaxCategoryOrder (syntaxMode local))
                False

refreshSyntaxCert :: SyntaxContext -> ByteString -> [StatementUnit] -> IO SyntaxContext
refreshSyntaxCert context currentSQL units = do
    mTrace <- syntaxLookupTrace context currentSQL
    cert <-
        buildCertifierTracked
            (syntaxEarlyReject context)
            (syntaxTracker context)
            currentSQL
            units
            mTrace
    pure context {syntaxCert = cert}

{- | Reuse the incremental snapshot for the local cycles. Column bundles and
other cross-unit batches run during confirmation.
-}
convergeDirty ::
    SyntaxContext ->
    IORef SyntaxStats ->
    IntSet ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    IO ByteString
convergeDirty context stats dirty = go (context {syntaxKeepChunks = True})
    where
        categories = filter (/= EditColumn) (syntaxCategoryOrder (syntaxMode context))
        go local sql units index bundles = do
            (next, nextUnits, nextIndex, nextBundles) <-
                foldM (sweep local) (sql, units, index, bundles) categories
            if BS.length next < BS.length sql && length units == length nextUnits
                -- Fresh script-wide certificates require the confirmation parse.
                then go (local {syntaxCert = emptyEarlyRejectCertifier}) next nextUnits nextIndex nextBundles
                else pure next
        sweep local (sql, units, index, bundles) category = do
            (next, nextUnits, nextIndex, nextBundles, _) <-
                exhaustSyntaxCategory local stats sql units index bundles (Just dirty) category
            pure (next, nextUnits, nextIndex, nextBundles)

sweepSyntaxCategories ::
    SyntaxContext ->
    IORef SyntaxStats ->
    [StatementUnit] ->
    Maybe IntSet ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    [ParserEditCategory] ->
    Bool ->
    IO ByteString
sweepSyntaxCategories context stats origin _ currentSQL units phases bundles [] shrunk
    | shrunk = runSyntaxFixedPoint context stats (Just origin) currentSQL
    | otherwise = runDeferredSyntaxPasses context stats currentSQL units phases bundles
sweepSyntaxCategories context stats origin clean currentSQL currentUnits phases bundles (category : rest) shrunk = do
    (batchSQL, batchUnits, batchPhases, batchBundles) <-
        runCategoryBatches context stats currentSQL currentUnits phases bundles category
    let batchShrunk = BS.length batchSQL < BS.length currentSQL
        -- Bundles may span both scopes. Confirm EditColumn on the whole script.
        selection
            | shrunk || batchShrunk || category == EditColumn = Nothing
            | otherwise = clean
    (nextSQL, nextUnits, nextPhases, nextBundles, categoryShrunk) <-
        exhaustSyntaxCategory context stats batchSQL batchUnits batchPhases batchBundles selection category
    sweepSyntaxCategories
        context
        stats
        origin
        clean
        nextSQL
        nextUnits
        nextPhases
        nextBundles
        rest
        (shrunk || categoryShrunk || batchShrunk)

runDeferredSyntaxPasses ::
    SyntaxContext ->
    IORef SyntaxStats ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    IO ByteString
runDeferredSyntaxPasses context stats = go deferredSpecs
    where
        deferredLiteralsStream buckets _ ordinal =
            map SingleCandidate (bucketCandidatesFrom [DeferredLiterals] buckets ordinal)
        deferredRecursiveStream buckets _ ordinal =
            map SingleCandidate (bucketCandidatesFrom [DeferredRecursivePredicates] buckets ordinal)
        aggressiveExpressionStream buckets _ ordinal =
            map SingleCandidate (bucketCandidatesFrom [AggressiveExpressions] buckets ordinal)
        deferredSpecs =
            -- A successful ordinary edit can remove aggressive replacements
            -- for the old expression before they require oracle calls.
            [(Just EditExpression, aggressiveExpressionStream)]
                ++ [ (Just EditLiteral, deferredLiteralsStream) | syntaxDeferLiteralVariants context /= DeferLiteralsOff
                   ]
                ++ [(Nothing, deferredRecursiveStream) | syntaxDeferRecursivePredicates context]
        go [] sql units phases bundles = do
            next <- runDeferredLiteralBatches context stats sql units phases bundles
            if next == sql
                then pure sql
                else runSyntaxFixedPoint context stats (Just units) next
        go ((mCategory, stream) : more) sql units phases bundles = do
            (nextSQL, nextUnits, nextPhases, nextBundles, accepted) <-
                exhaustSyntaxStream context stats sql units phases bundles mCategory stream
            if accepted
                then runSyntaxFixedPoint context stats (Just units) nextSQL
                else go more nextSQL nextUnits nextPhases nextBundles

logSyntaxStats :: Logger -> SyntaxStats -> IO ()
logSyntaxStats logger finalStats =
    let accepted = syntaxAccepted finalStats
     in if accepted > 0
            then
                logInfo'
                    logger
                    "reducer"
                    "Syntax rewrites accepted"
                    [ ("accepted_edits", toJSON accepted)
                    , ("attempts", toJSON (syntaxAttempts finalStats))
                    , ("window_seconds", toJSON (seconds (syntaxElapsed finalStats)))
                    ]
            else
                logDebug'
                    logger
                    "reducer"
                    "Syntax replacement completed with no accepted edits"
                    [ ("attempts", toJSON (syntaxAttempts finalStats))
                    , ("window_seconds", toJSON (seconds (syntaxElapsed finalStats)))
                    ]
