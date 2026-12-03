-- | Multi-stage reduction loop and stage orchestration pipeline.
module Occam.Reducer.Pipeline (
    ObservedResultEvidence (..),
    evidenceResultStatement,
    evidenceResultTrace,
    reduceSQLWithObservedResultSeeded,
) where

import Control.Exception.Safe (finally)
import Control.Monad (guard, when)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Occam.Certificate (
    EarlyRejectCertifier,
    EarlyRejectTracker,
    FailingPrefixCache,
    newEarlyRejectTrackerWithFailures,
 )
import Occam.Core.Oracle (oracleAccepts)
import Occam.Core.Semantics (SessionInit)
import Occam.Core.Types (
    ResultStatement,
    ResultTrace,
    Statement,
    traceResultStatement,
 )
import Occam.Dependency (DependencyGraph (..))
import Occam.Frontend.Edits (escapeEdits)
import Occam.Frontend.Parser (ParsedScript (..), parseScript)
import Occam.Frontend.Span (ByteSpan (..), unsafeSliceSpan)
import Occam.Logger (Logger, logInfo', logWarn)
import Occam.Parser (ParserEdit (..), StatementUnit)
import Occam.Parser.Dialect (dialectProfile)
import Occam.Pool (OraclePool, poolMetricsStore, poolOracle)
import Occam.Proposals (projectTransactionBlocks)
import Occam.Reducer.Audit (
    AuditStats (..),
    statementAuditWithPriority,
 )
import Occam.Reducer.Closure (closureSearchWithAnalysis)
import Occam.Reducer.Config (
    ColumnMode (..),
    ReductionConfig (..),
    ReductionEvidence (..),
    ReductionResult (..),
    ReductionStage (..),
    StageReporter,
    StatementSearchPolicy (..),
    shouldActivateRankedFallback,
 )
import Occam.Reducer.DDMin (statementDdminWithCert)
import Occam.Reducer.Groups (proposeGroupDeletionsWithAnalysis)
import Occam.Reducer.Slice (sliceWithAnalysis)
import Occam.Reducer.Support (
    SQLAnalysis (..),
    StatementParser,
    analyzeSQL,
    buildCertifierTracked,
    columnParseOptions,
    dirtyStatementIds,
    logEarlyRejectStats,
    parseStatements,
    reuseLatestSQL,
    reuseLatestSQLWithSeed,
    timedReductionStage,
 )
import Occam.Reducer.Syntax (reduceSyntaxWithDialect)
import Occam.Reducer.Syntax.Snapshot (replaceSpan)

-- | Execution evidence obtained from the initial result-oracle run (count-only or full trace).
data ObservedResultEvidence
    = ObservedStatementOnly !ResultStatement
    | ObservedFullTrace !ResultTrace

-- | Project the trailing 'ResultStatement' summary out of 'ObservedResultEvidence'.
evidenceResultStatement :: ObservedResultEvidence -> ResultStatement
evidenceResultStatement (ObservedStatementOnly rs) = rs
evidenceResultStatement (ObservedFullTrace tr) = traceResultStatement tr

-- | Extract the full 'ResultTrace' when statement-by-statement tracing was enabled.
evidenceResultTrace :: ObservedResultEvidence -> Maybe ResultTrace
evidenceResultTrace (ObservedStatementOnly _) = Nothing
evidenceResultTrace (ObservedFullTrace tr) = Just tr

data IterationEnv = IterationEnv
    { iterObserveResult :: ByteString -> IO (Maybe ObservedResultEvidence)
    , iterTracker :: !EarlyRejectTracker
    , iterReporter :: !StageReporter
    , iterConfig :: !ReductionConfig
    , iterLogger :: !Logger
    , iterPool :: !OraclePool
    , iterParse :: !StatementParser
    , iterAnalyze :: ByteString -> IO SQLAnalysis
    }

sameEvidenceBytes :: ByteString -> Maybe ReductionEvidence -> Bool
sameEvidenceBytes sql = maybe False ((== sql) . evidenceBytes)

-- | Full reduction pipeline variant accepting pre-parsed initial SQL and optional failing-prefix cache.
reduceSQLWithObservedResultSeeded ::
    Maybe (ByteString, (SessionInit, [StatementUnit])) ->
    Maybe FailingPrefixCache ->
    (ByteString -> IO (Maybe ObservedResultEvidence)) ->
    StageReporter ->
    ReductionConfig ->
    Logger ->
    OraclePool ->
    ByteString ->
    IO ReductionResult
reduceSQLWithObservedResultSeeded initialParsed mFailCache observeResult reporter config logger pool initialSQL = do
    when (reductionColumnMode config /= ColumnOff && not (reductionIntraStatement config)) $
        ioError (userError "reductionColumnMode requires reductionIntraStatement")
    initialOK <- oracleAccepts (poolOracle pool) initialSQL
    if not initialOK
        then do
            logWarn logger "reducer" "Initial SQL candidate failed oracle check"
            pure (ReductionResult initialSQL Nothing)
        else do
            parse <-
                reuseLatestSQLWithSeed
                    initialParsed
                    (parseStatements (poolMetricsStore pool) (reductionDialect config))
            analyze <- reuseLatestSQL (analyzeSQL parse logger (reductionDialect config))
            tracker <-
                newEarlyRejectTrackerWithFailures
                    (if reductionEarlyReject config then mFailCache else Nothing)
            let env = IterationEnv observeResult tracker reporter config logger pool parse analyze
            loop env (1 :: Int) initialSQL Nothing False
                `finally` logEarlyRejectStats logger "reduction" tracker
    where
        loop env iteration currentSQL priorEvidence priorFullFixedPoint = do
            logInfo'
                logger
                "reducer"
                "Starting reduction iteration"
                [ ("iteration", toJSON iteration)
                , ("current_bytes", toJSON (BS.length currentSQL))
                ]
            ordinary@(nextSQL, _, _) <-
                reduceIterationWithEvidence env currentSQL priorEvidence priorFullFixedPoint
            progress <-
                if BS.length nextSQL < BS.length currentSQL
                    then pure (Just ordinary)
                    else runCanonicalEscapes env currentSQL
            case progress of
                Just (shorter, evidence, fullFixedPoint) ->
                    loop env (iteration + 1) shorter evidence fullFixedPoint
                Nothing -> do
                    logInfo'
                        logger
                        "reducer"
                        "Rewrite fixed point reached"
                        [ ("total_iterations", toJSON iteration)
                        , ("final_bytes", toJSON (BS.length currentSQL))
                        ]
                    -- The loop keeps the pre-iteration bytes on no shrink, so
                    -- evidence only survives when it attests those exact bytes.
                    let (_, evidence, _) = ordinary
                        confirmed = if sameEvidenceBytes currentSQL evidence then evidence else Nothing
                    pure (ReductionResult currentSQL confirmed)

{- | Use a bounded chain of canonicalization probes to leave a byte fixed point.
An equal-byte step only serves as a bridge to ordinary reduction. Until that
search produces a shorter script, the original accepted checkpoint is kept.
-}
runCanonicalEscapes ::
    IterationEnv -> ByteString -> IO (Maybe (ByteString, Maybe ReductionEvidence, Bool))
runCanonicalEscapes env initial
    | reductionIntraStatement config = explore (8 :: Int) initial Nothing
    | otherwise = pure Nothing
    where
        config = iterConfig env
        dialect = reductionDialect config
        profile = dialectProfile dialect
        explore remaining current incumbent = probe remaining current incumbent (escapeEdits dialect current)

        probe 0 _ incumbent _ = pure incumbent
        probe _ _ incumbent [] = pure incumbent
        probe remaining current incumbent ((unit, edit) : rest) = case materialize current unit edit of
            Nothing -> probe remaining current incumbent rest
            Just candidate -> do
                accepted <- oracleAccepts (poolOracle (iterPool env)) candidate
                if accepted
                    then do
                        logInfo'
                            (iterLogger env)
                            "reducer"
                            "Accepted canonicalization probe"
                            [("rewrite_kind", toJSON (parserEditLabel edit)), ("bytes_after", toJSON (BS.length candidate))]
                        if BS.length candidate < BS.length current
                            then explore (remaining - 1) candidate (Just (candidate, Nothing, False))
                            else do
                                next@(shorter, _, _) <- reduceIterationWithEvidence env candidate Nothing False
                                if BS.length shorter < BS.length current
                                    then explore (remaining - 1) shorter (Just next)
                                    else explore (remaining - 1) candidate incumbent
                    else probe (remaining - 1) current incumbent rest

        materialize current unit@(ByteSpan unitStart unitEnd) edit = do
            let start = parserEditStart edit
                end = parserEditEnd edit
                replacement = parserEditReplacement edit
                original = unsafeSliceSpan (ByteSpan start end) current
            guard ((BS.length replacement, replacement) < (end - start, original))
            let changed = replaceSpan (start - unitStart) (end - unitStart) replacement (unsafeSliceSpan unit current)
            Right (ParsedScript [_]) <- pure (parseScript profile changed)
            pure (replaceSpan unitStart unitEnd changed current)

reduceIterationWithEvidence ::
    IterationEnv ->
    ByteString ->
    Maybe ReductionEvidence ->
    Bool ->
    IO (ByteString, Maybe ReductionEvidence, Bool)
reduceIterationWithEvidence env initialSQL priorEvidence priorFullFixedPoint = do
    (sliced, reusableAnalysis) <- runSlicingAndGroupsPhase env initialSQL priorEvidence
    if priorFullFixedPoint && sameEvidenceBytes sliced priorEvidence
        then pure (sliced, priorEvidence, True)
        else do
            let config = iterConfig env
                unrestrictedClosure = reductionClosure config && reductionUnrestricted config
            searchAnalysis <-
                if unrestrictedClosure
                    then Just <$> maybe (iterAnalyze env sliced) pure reusableAnalysis
                    else pure reusableAnalysis
            let useEarlyUnrestricted =
                    unrestrictedClosure
                        && maybe False (graphHasGlobalBarrier . analyzedGraph) searchAnalysis
            effectiveStatementPolicy <-
                resolveEffectiveStatementPolicy env initialSQL sliced searchAnalysis priorEvidence
            searchInput <-
                if useEarlyUnrestricted
                    then runUnrestrictedSearch env effectiveStatementPolicy sliced
                    else pure sliced
            searched <-
                runPrimaryStatementSearch env effectiveStatementPolicy sliced searchInput searchAnalysis
            -- An edgeless closure projects each seed to itself. If the pass
            -- did not shrink the input, restarting unrestricted would replay
            -- the same schedule against exactly the same statement extents.
            let equivalentSearch =
                    searched == searchInput
                        && maybe False ((== 0) . graphEdgeCount . analyzedGraph) searchAnalysis
            fallback <-
                if unrestrictedClosure
                    && (not useEarlyUnrestricted || searched /= searchInput)
                    && not equivalentSearch
                    then runUnrestrictedSearch env effectiveStatementPolicy searched
                    else pure searched
            (out, ev) <- runInterleaveStages env priorEvidence fallback
            pure (out, ev, out == sliced)

runSlicingAndGroupsPhase ::
    IterationEnv -> ByteString -> Maybe ReductionEvidence -> IO (ByteString, Maybe SQLAnalysis)
runSlicingAndGroupsPhase env initialSQL priorEvidence
    | reductionSlicing config =
        timedReductionStage (iterReporter env) (iterLogger env) StageSlicing initialSQL do
            analysis <- iterAnalyze env initialSQL
            observed <- iterObserveResult env initialSQL
            let observedStmt = fmap evidenceResultStatement observed
                observedTrace = observed >>= evidenceResultTrace
            sliceCert <-
                buildCertifierTracked
                    (reductionEarlyReject config)
                    (iterTracker env)
                    initialSQL
                    (analyzedUnits analysis)
                    observedTrace
            (afterSlice, sliceAnalysis, sliceRetained) <-
                sliceWithAnalysis
                    (iterTracker env)
                    sliceCert
                    (iterLogger env)
                    (iterPool env)
                    analysis
                    observedStmt
                    initialSQL
            if reductionGroupProposals config && not (sameEvidenceBytes afterSlice priorEvidence)
                then
                    runGroupProposalsAfterSlice
                        env
                        analysis
                        observed
                        sliceCert
                        initialSQL
                        afterSlice
                        sliceAnalysis
                        sliceRetained
                else pure (afterSlice, sliceAnalysis)
    | reductionGroupProposals config
    , reductionClosure config
    , not (sameEvidenceBytes initialSQL priorEvidence) = do
        analysis <- iterAnalyze env initialSQL
        observed <- iterObserveResult env initialSQL
        groupCert <-
            buildCertifierTracked
                (reductionEarlyReject config)
                (iterTracker env)
                initialSQL
                (analyzedUnits analysis)
                (observed >>= evidenceResultTrace)
        afterGroups <-
            proposeGroupDeletionsWithAnalysis
                (iterTracker env)
                groupCert
                (iterLogger env)
                (iterPool env)
                analysis
                (fmap evidenceResultStatement observed)
                []
                initialSQL
        pure (afterGroups, if afterGroups == initialSQL then Just analysis else Nothing)
    | otherwise = pure (initialSQL, Nothing)
    where
        config = iterConfig env

runGroupProposalsAfterSlice ::
    IterationEnv ->
    SQLAnalysis ->
    Maybe ObservedResultEvidence ->
    EarlyRejectCertifier ->
    ByteString ->
    ByteString ->
    Maybe SQLAnalysis ->
    Maybe [Statement] ->
    IO (ByteString, Maybe SQLAnalysis)
runGroupProposalsAfterSlice env analysis observed sliceCert initialSQL afterSlice sliceAnalysis sliceRetained = do
    groupAnalysis <- maybe (iterAnalyze env afterSlice) pure sliceAnalysis
    let observedStmt = fmap evidenceResultStatement observed
        extraTxBlocks = case sliceRetained of
            Just retained
                | afterSlice /= initialSQL ->
                    projectTransactionBlocks
                        (analyzedStatements analysis)
                        (analyzedGraph analysis)
                        observedStmt
                        retained
                        (analyzedStatements groupAnalysis)
            _ -> []
    groupObserved <-
        if afterSlice == initialSQL
            then pure observed
            else iterObserveResult env afterSlice
    groupCert <-
        if afterSlice == initialSQL
            then pure sliceCert
            else
                buildCertifierTracked
                    (reductionEarlyReject (iterConfig env))
                    (iterTracker env)
                    afterSlice
                    (analyzedUnits groupAnalysis)
                    (groupObserved >>= evidenceResultTrace)
    afterGroups <-
        proposeGroupDeletionsWithAnalysis
            (iterTracker env)
            groupCert
            (iterLogger env)
            (iterPool env)
            groupAnalysis
            (fmap evidenceResultStatement groupObserved)
            extraTxBlocks
            afterSlice
    pure (afterGroups, if afterGroups == afterSlice then Just groupAnalysis else Nothing)

resolveEffectiveStatementPolicy ::
    IterationEnv ->
    ByteString ->
    ByteString ->
    Maybe SQLAnalysis ->
    Maybe ReductionEvidence ->
    IO StatementSearchPolicy
resolveEffectiveStatementPolicy env initialSQL sliced searchAnalysis priorEvidence =
    case reductionStatementSearch config of
        StatementRankedFallback -> do
            remainingStmts <-
                maybe
                    (length . snd <$> iterParse env sliced)
                    (pure . length . analyzedStatements)
                    searchAnalysis
            let alreadyConfirmed = sameEvidenceBytes sliced priorEvidence
                activated =
                    not alreadyConfirmed
                        && shouldActivateRankedFallback
                            (reductionSlicing config)
                            (BS.length initialSQL)
                            (BS.length sliced)
                            remainingStmts
                hasGlobalBarrier = maybe False (graphHasGlobalBarrier . analyzedGraph) searchAnalysis
            logInfo'
                (iterLogger env)
                "reducer"
                (if activated then "Ranked statement fallback activated" else "Ranked statement fallback skipped")
                [ ("activated", toJSON activated)
                , ("already_confirmed", toJSON alreadyConfirmed)
                , ("slicing_enabled", toJSON (reductionSlicing config))
                , ("global_barrier", toJSON hasGlobalBarrier)
                , ("bytes_before", toJSON (BS.length initialSQL))
                , ("bytes_after", toJSON (BS.length sliced))
                , ("statements_after", toJSON remainingStmts)
                ]
            pure (if activated then StatementRanked else StatementByteWeighted)
        other -> pure other
    where
        config = iterConfig env

runPrimaryStatementSearch ::
    IterationEnv ->
    StatementSearchPolicy ->
    ByteString ->
    ByteString ->
    Maybe SQLAnalysis ->
    IO ByteString
runPrimaryStatementSearch env policy sliced searchInput searchAnalysis
    | reductionClosure config =
        fst <$> timedReductionStage (iterReporter env) (iterLogger env) StageClosureSearch searchInput do
            analysis <- case searchAnalysis of
                Just cached | searchInput == sliced -> pure cached
                _ -> iterAnalyze env searchInput
            mTrace <- lookupIterTraceForCert env searchInput
            cert <-
                buildCertifierTracked
                    (reductionEarlyReject config)
                    (iterTracker env)
                    searchInput
                    (analyzedUnits analysis)
                    mTrace
            out <-
                closureSearchWithAnalysis
                    (iterTracker env)
                    cert
                    policy
                    (iterLogger env)
                    (iterPool env)
                    searchInput
                    analysis
            pure (out, ())
    | otherwise =
        fst <$> timedReductionStage (iterReporter env) (iterLogger env) StageGraphFreeSearch searchInput do
            mTrace <- lookupIterTraceForCert env searchInput
            out <-
                statementDdminWithCert
                    (reductionEarlyReject config)
                    (iterTracker env)
                    mTrace
                    policy
                    (iterParse env)
                    (iterPool env)
                    searchInput
            pure (out, ())
    where
        config = iterConfig env

lookupIterTraceForCert :: IterationEnv -> ByteString -> IO (Maybe ResultTrace)
lookupIterTraceForCert env sql
    | reductionEarlyReject (iterConfig env) = (>>= evidenceResultTrace) <$> iterObserveResult env sql
    | otherwise = pure Nothing

runUnrestrictedSearch :: IterationEnv -> StatementSearchPolicy -> ByteString -> IO ByteString
runUnrestrictedSearch env statementPolicy sql =
    fst <$> timedReductionStage (iterReporter env) (iterLogger env) StageUnrestrictedFallback sql do
        mTrace <- lookupIterTraceForCert env sql
        out <-
            statementDdminWithCert
                (reductionEarlyReject (iterConfig env))
                (iterTracker env)
                mTrace
                statementPolicy
                (iterParse env)
                (iterPool env)
                sql
        pure (out, ())

runInterleaveStages ::
    IterationEnv -> Maybe ReductionEvidence -> ByteString -> IO (ByteString, Maybe ReductionEvidence)
runInterleaveStages env priorEvidence base
    | sameEvidenceBytes base priorEvidence =
        -- Prior evidence already confirms fixed point on these bytes.
        pure (base, priorEvidence)
    | otherwise = case (reductionUnrestricted config, reductionIntraStatement config) of
        (True, True) -> do
            (out, minimal) <- runInterleaveFixedPoint env 1 IntSet.empty base
            pure (out, Just (ReductionEvidence out minimal))
        (True, False) -> do
            (result, stats) <- runIterAuditStage env IntSet.empty base
            pure (result, Just (ReductionEvidence result (auditMinimalityConfirmed stats)))
        (False, True) -> do
            out <- runIterSyntaxStage env base
            pure (out, Just (ReductionEvidence out False))
        (False, False) -> pure (base, Just (ReductionEvidence base False))
    where
        config = iterConfig env

runInterleaveFixedPoint :: IterationEnv -> Int -> IntSet -> ByteString -> IO (ByteString, Bool)
runInterleaveFixedPoint env iter dirty current = do
    (afterAudit, auditStats) <- runIterAuditStage env dirty current
    afterSyntax <- runIterSyntaxStage env afterAudit
    if BS.length afterSyntax < BS.length current
        then do
            logInfo'
                (iterLogger env)
                "reducer"
                "Interleaved reduction step accepted"
                [ ("interleave_iteration", toJSON iter)
                , ("bytes_before", toJSON (BS.length current))
                , ("bytes_after", toJSON (BS.length afterSyntax))
                ]
            nextDirty <-
                if afterSyntax == afterAudit
                    then pure IntSet.empty
                    else do
                        (_, units) <- iterParse env afterAudit
                        dirtyScopeFor env units afterSyntax
            runInterleaveFixedPoint env (iter + 1) nextDirty afterSyntax
        else do
            logInfo'
                (iterLogger env)
                "reducer"
                "Interleaved audit and syntax global fixed point reached"
                [ ("total_interleave_iterations", toJSON iter)
                , ("final_bytes", toJSON (BS.length current))
                ]
            pure (afterSyntax, auditMinimalityConfirmed auditStats)

runIterAuditStage :: IterationEnv -> IntSet -> ByteString -> IO (ByteString, AuditStats)
runIterAuditStage env dirty current =
    timedReductionStage (iterReporter env) (iterLogger env) StageStatementAudit current do
        mTrace <- lookupIterTraceForCert env current
        statementAuditWithPriority
            dirty
            (reductionEarlyReject (iterConfig env))
            (iterTracker env)
            mTrace
            (iterLogger env)
            (iterParse env)
            (iterPool env)
            current

dirtyScopeFor :: IterationEnv -> [StatementUnit] -> ByteString -> IO IntSet
dirtyScopeFor env units@(_ : _ : _) sql = dirtyStatementIds units <$> iterAnalyze env sql
dirtyScopeFor _ _ _ = pure IntSet.empty

runIterSyntaxStage :: IterationEnv -> ByteString -> IO ByteString
runIterSyntaxStage env current =
    fst <$> timedReductionStage (iterReporter env) (iterLogger env) StageIntraStatementRewrites current do
        out <-
            reduceSyntaxWithDialect
                config
                (iterTracker env)
                (lookupIterTraceForCert env)
                (dirtyScopeFor env)
                (iterLogger env)
                (columnParseOptions (reductionColumnMode config) (reductionDialect config))
                (iterPool env)
                (const True)
                current
        pure (out, ())
    where
        config = iterConfig env
