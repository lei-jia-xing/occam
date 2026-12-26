{-# LANGUAGE OverloadedRecordDot #-}

-- | Budgeted reduction session orchestration, preflight checking, and validation phases.
module Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationObserver,
    EvaluationPoint (..),
    EvaluationProgress (..),
    EvaluationRequest (..),
    EvaluationResult (..),
    EvaluationStatus (..),
    MinimalityClaim (..),
    ReductionActionResult (..),
    Stats (..),
    StatementDeletionBounds (..),
    evaluationStatusName,
    metricPolicyForReduction,
    minimalityClaimName,
    parseSQLDialect,
    runEvaluatedReduction,
    runEvaluatedReductionWithProgress,
    runEvaluationRequest,
    runEvaluationRequestWithObserver,
    runEvaluationRequestWithNativeObserver,
    runEvaluationRequestWithNativeValidation,
    runEvaluationRequestWithTrace,
    tracePreflightFailure,
    sqlDialectName,
) where

import Control.Exception (SomeException, throwIO)
import Control.Exception.Safe (displayException, fromException, toException)
import Control.Monad (guard, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Occam.AtomicFile (writeAtomicBytes)
import Occam.Cache (
    CacheStats (cacheHits, cacheJoins, cacheMisses),
    nativeCandidateKey,
 )
import Occam.Evaluation.Execution (
    EvalEnv (..),
    EvalState (..),
    evalStageReporter,
    initialEvalState,
    modifyEvalState,
    recordReductionObservation,
    retireCandidate,
    runReductionPhase,
    runValidationPhase,
 )
import Occam.Evaluation.Types (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationObserver,
    EvaluationPoint (..),
    EvaluationProgress (..),
    EvaluationRequest (..),
    EvaluationResult (..),
    EvaluationStatus (..),
    MinimalityClaim (..),
    ReductionAction,
    ReductionActionResult (..),
    StatementDeletionBounds (..),
    Stats (..),
    evaluationStatusName,
    metricPolicyForReduction,
    minimalityClaimName,
    parseSQLDialect,
    seconds,
    sqlDialectName,
    ticks,
 )
import Occam.Logger (Logger)
import Occam.Metrics (MetricPolicy, newMetricsStore, snapshotMetrics)
import Occam.Oracle (
    OracleConfig (..),
    OracleObservation,
    OracleReapFailed (..),
    observeExternalOracleDetailedWithContext,
    resolveOracleContext,
 )
import Occam.Parser (SQLDialect, countStatements, nativeOracleCacheKey)
import Occam.Pool (
    ExecutionBudgetReached (..),
    PoolConfig (..),
    closeOraclePool,
    newOraclePoolWithCacheKey,
    poolAttempts,
    poolCacheStats,
    poolCancelled,
    withCandidateCountCleanup,
    withPoolTrace,
 )
import Occam.Reducer.Config (ConfigError (..), ExactDomain (..), ReductionEvidence (..))
import Occam.Trace (
    TraceEvent (..),
    TraceRun (runInitialStatements),
    TraceRunResult (..),
    TraceSink (..),
    nullTraceSink,
 )
import Occam.Trace.Runtime (emitTrace, newTraceRuntime, recordIncumbentIfChanged)

-- | Execute an evaluated reduction workflow.
runEvaluatedReduction ::
    Maybe MetricPolicy ->
    EvaluationConfig ->
    SQLDialect ->
    OracleConfig ->
    Maybe OracleObservation ->
    Logger ->
    ByteString ->
    FilePath ->
    ReductionAction ->
    IO EvaluationResult
runEvaluatedReduction = runEvaluatedReductionWithProgress (\_ -> pure ())

-- | Execute an evaluated reduction session while streaming 'EvaluationProgress' callbacks.
runEvaluatedReductionWithProgress ::
    (EvaluationProgress -> IO ()) ->
    Maybe MetricPolicy ->
    EvaluationConfig ->
    SQLDialect ->
    OracleConfig ->
    Maybe OracleObservation ->
    Logger ->
    ByteString ->
    FilePath ->
    ReductionAction ->
    IO EvaluationResult
runEvaluatedReductionWithProgress onProgress metricsPolicy config dialect oracleCfg preflightObservation logger initialSQL checkpoint action =
    runEvaluationRequest
        EvaluationRequest
            { onProgress = onProgress
            , metricsPolicy = metricsPolicy
            , config = config
            , dialect = dialect
            , oracleConfig = oracleCfg
            , preflightObservation = preflightObservation
            , logger = logger
            , initialSQL = initialSQL
            , checkpoint = checkpoint
            , action = action
            , collectCurve = True
            }

-- | Run an 'EvaluationRequest' against an external subprocess oracle configuration.
runEvaluationRequest :: EvaluationRequest OracleConfig -> IO EvaluationResult
runEvaluationRequest request = do
    let config = request.oracleConfig
    context <- resolveOracleContext config
    let observe started = observeExternalOracleDetailedWithContext started config context
    runEvaluationRequestWithObserver (oracleTimeoutMicros config) observe request

-- | Run an 'EvaluationRequest' with a caller-supplied 'EvaluationObserver'.
runEvaluationRequestWithObserver ::
    Int -> EvaluationObserver -> EvaluationRequest oracle -> IO EvaluationResult
runEvaluationRequestWithObserver micros observe =
    runEvaluationRequestWithKey nullTraceSink Nothing pure micros observe observe

-- | Run an 'EvaluationRequest' using an in-process native observer and native cache-key canonicalization.
runEvaluationRequestWithNativeObserver ::
    Int -> EvaluationObserver -> EvaluationRequest oracle -> IO EvaluationResult
runEvaluationRequestWithNativeObserver micros observe =
    runEvaluationRequestWithNativeValidation micros observe observe

-- | Like 'runEvaluationRequestWithNativeObserver', supplying a separate clean observer for final validation.
runEvaluationRequestWithNativeValidation ::
    Int -> EvaluationObserver -> EvaluationObserver -> EvaluationRequest oracle -> IO EvaluationResult
runEvaluationRequestWithNativeValidation micros observe validate request =
    runEvaluationRequestWithKey
        nullTraceSink
        Nothing
        (nativeCandidateKey (nativeOracleCacheKey request.dialect))
        micros
        observe
        validate
        request

{- | Trace a request using the same evaluation path as the CLI. A clean observer
selects native cache canonicalization and is used for final validation.
-}
runEvaluationRequestWithTrace ::
    TraceSink ->
    TraceRun ->
    Int ->
    EvaluationObserver ->
    Maybe EvaluationObserver ->
    EvaluationRequest oracle ->
    IO EvaluationResult
runEvaluationRequestWithTrace TraceDisabled _ micros observe nativeValidate =
    case nativeValidate of
        Nothing -> runEvaluationRequestWithObserver micros observe
        Just validate -> runEvaluationRequestWithNativeValidation micros observe validate
runEvaluationRequestWithTrace sink run micros observe nativeValidate = \request ->
    let key = case nativeValidate of
            Nothing -> pure
            Just _ -> nativeCandidateKey (nativeOracleCacheKey request.dialect)
     in runEvaluationRequestWithKey
            sink
            (Just run)
            key
            micros
            observe
            (fromMaybe observe nativeValidate)
            request

-- | Close the trace for a CLI preflight that failed before the pool was started.
tracePreflightFailure :: TraceSink -> TraceRun -> SQLDialect -> ByteString -> IO ()
tracePreflightFailure sink run dialect sql = do
    runtime <- newTraceRuntime sink run dialect sql
    emitTrace runtime $
        TraceRunFinished
            ( TraceRunResult
                "preflight-failed"
                (minimalityClaimName MinimalityNotEstablished)
                False
                (BS.length sql)
                (runInitialStatements run)
                0
                0
                0
                0
            )

runEvaluationRequestWithKey ::
    TraceSink ->
    Maybe TraceRun ->
    (ByteString -> IO ByteString) ->
    Int ->
    EvaluationObserver ->
    EvaluationObserver ->
    EvaluationRequest oracle ->
    IO EvaluationResult
runEvaluationRequestWithKey sink run candidateKey timeoutMicros observe validate request = do
    let onProgress = request.onProgress
        metricsPolicy = request.metricsPolicy
        config = request.config
        dialect = request.dialect
        preflightObservation = request.preflightObservation
        parentLogger = request.logger
        initialSQL = request.initialSQL
        checkpoint = request.checkpoint
        action = request.action
        collectCurve = request.collectCurve
    when (config.jobs <= 0) $
        throwIO
            (ConfigNumericBounds (T.pack ("Evaluation jobs must be positive, got " ++ show config.jobs)))
    startedAt <- ticks
    let preflightMicros = max 0 (toInteger config.preflightMicros)
        totalStart = startedAt - preflightMicros * 1000
    seedCounts <- seedStatementCounts dialect config.initialStatements initialSQL
    state <- newIORef (initialEvalState initialSQL seedCounts)
    unless (null checkpoint) $ writeAtomicBytes checkpoint initialSQL
    let oracleTimeout = max 1 (toInteger timeoutMicros)
        validationSlack = max 1000 (min 10000 (oracleTimeout `div` 100))
        perValidationReserve = oracleTimeout + validationSlack
        remainingCalls =
            (\limit -> max 0 (limit - max 0 config.preflightAttempts))
                <$> config.maxOracleExecutions
        callsToReserve = maybe 2 (min 2 . max 0 . subtract 1) remainingCalls
        timeToReserve = fromInteger $ case config.totalTimeoutMicros of
            Nothing -> 2
            Just limit ->
                let remaining = toInteger limit - preflightMicros
                 in min 2 (max 0 (remaining - oracleTimeout) `div` perValidationReserve)
        validationCallReserve = min callsToReserve timeToReserve
        validationReserve = case config.totalTimeoutMicros of
            Nothing -> 0
            Just _ -> toInteger validationCallReserve * perValidationReserve
        totalDeadline =
            (\limit -> totalStart + max 0 (toInteger limit) * 1000)
                <$> config.totalTimeoutMicros
        reductionCallLimit = subtract validationCallReserve <$> remainingCalls
        precomputedObservations =
            maybe Map.empty (Map.singleton initialSQL) preflightObservation
    runtime <- maybe (pure Nothing) (\summary -> newTraceRuntime sink summary dialect initialSQL) run
    reductionStart <- ticks
    metricsStore <- traverse newMetricsStore metricsPolicy
    rawPool <-
        newOraclePoolWithCacheKey
            candidateKey
            PoolConfig
                { poolJobs = config.jobs
                , poolCacheEnabled = config.cacheEnabled
                , poolPermits = reductionCallLimit
                , poolPrecomputed = precomputedObservations
                , poolMetrics = metricsStore
                , poolExecute =
                    observe (modifyEvalState state (\s -> s {evalDatabase = evalDatabase s + 1}))
                , poolBill = recordReductionObservation state
                , poolRetire = retireCandidate onProgress reductionStart checkpoint state collectCurve runtime
                , poolReportCount =
                    Just
                        (\bytes count -> modifyEvalState state (\s -> s {evalCounts = Map.insert bytes count (evalCounts s)}))
                }
    let pool =
            withCandidateCountCleanup
                (modifyEvalState state (\s -> s {evalCounts = seedCounts}))
                (withPoolTrace runtime rawPool)
        env =
            EvalEnv
                { envDialect = dialect
                , envValidate = validate
                , envLogger = parentLogger
                , envCheckpoint = checkpoint
                , envReductionStart = reductionStart
                , envTotalDeadline = totalDeadline
                , envValidationReserve = validationReserve
                }
        reporter = evalStageReporter onProgress checkpoint state runtime
    (reductionOutcome, reductionSeconds, costAttribution) <-
        if remainingCalls == Just 0
            then do
                closeOraclePool pool
                costs <- if collectCurve then traverse snapshotMetrics metricsStore else pure Nothing
                pure (Left (toException (ExecutionBudgetReached ())), 0, costs)
            else runReductionPhase env state pool metricsStore collectCurve reporter action
    let (status, failure, skipValidation) = classifyReductionOutcome reductionOutcome
    preValidation <- readIORef state
    let acceptedFinal = evalAccepted preValidation
        auditResult = evalAuditResult preValidation
        finalSQL = fromMaybe acceptedFinal auditResult
        auditResultIsFinal =
            case auditResult of
                Just result -> result == finalSQL
                Nothing -> False
        exactClaim = case reductionOutcome of
            Right
                (Just ReductionActionResult {evidence = Just (ExactReductionEvidence bytes _ domain)})
                    | bytes == finalSQL -> Just $ case domain of
                        OriginalStatementDomain -> OriginalStatementDeletionOptimal
                        RewriteDomain -> ReachableRewriteOptimal
            _ -> Nothing
    attempts <- poolAttempts pool
    let validationCallLimit = maybe 2 (min 2 . max 0 . subtract attempts) remainingCalls
    emitTrace runtime (TraceStageStarted "validation")
    validationPassed <- runValidationPhase env state finalSQL skipValidation validationCallLimit
    cacheStats <- poolCacheStats pool
    cancelled <- poolCancelled pool
    st <- readIORef state
    let curve = reverse (evalCurve st)
        stages = reverse (evalStages st)
        database = evalDatabase st
        completed = evalCompleted st
        acceptedCount = evalAcceptedCount st
        rejectedCount = evalRejectedCount st
        timedOut = evalTimedOut st
        resetFailures = evalResetFailures st
        errors = evalErrors st
        outcomes = evalOutcomes st
        validationObservations = evalValidationObs st
        validationDatabase = evalValidationDatabase st
        validationErrors = evalValidationErrors st
        validationRejected = evalValidationRejected st
        validationOutcomes = evalValidationOutcomes st
        oracleSeconds = evalOracleSeconds st
        resetSeconds = evalResetSeconds st
        validationOracleSeconds = evalValidationOracleSeconds st
        validationResetSeconds = evalValidationResetSeconds st
        validationSeconds = evalValidationSeconds st
        auditSeconds = evalAuditSeconds st
        auditChecks = evalAuditChecks st
        auditCompleted = evalAuditCompleted st
        auditSkipped = evalAuditSkipped st
        anonymizeCompleted = evalAnonymizeCompleted st
    totalEnd <- ticks
    let finalStatus =
            finalEvaluationStatus status validationPassed validationRejected validationObservations
        finalFailure =
            finalEvaluationFailure failure validationRejected validationPassed validationObservations
        claim
            | validationPassed, Just exact <- exactClaim = exact
            | validationPassed && auditCompleted && auditResultIsFinal = StatementDeletionOneMinimal
            | otherwise = MinimalityNotEstablished
        bounds = do
            lower <- evalStatementDeletionLowerBound st
            let upper = BS.length finalSQL
            guard (not validationRejected && lower <= upper)
            pure (StatementDeletionBounds lower upper)
        metrics =
            EvaluationMetrics
                { runStatus = finalStatus
                , failure = finalFailure
                , cacheUsed = config.cacheEnabled
                , budget = config
                , totalSeconds = seconds totalStart totalEnd
                , reductionSeconds = reductionSeconds
                , oracleSeconds = oracleSeconds
                , resetSeconds = resetSeconds
                , preflightResetSeconds =
                    fmap ((/ 1000000) . fromIntegral) config.preflightResetMicros
                , preflightOracleSeconds =
                    fmap ((/ 1000000) . fromIntegral) config.preflightOracleMicros
                , oracleAttempts = attempts
                , databaseObservations = database
                , completedOracleProcesses = completed
                , acceptedObservations = acceptedCount
                , rejectedObservations = rejectedCount
                , timedOutObservations = timedOut
                , resetFailures = resetFailures
                , oracleErrors = errors
                , cancelledObservations = cancelled
                , oracleOutcomes = outcomes
                , cacheHits = cacheStats.cacheHits
                , cacheMisses = cacheStats.cacheMisses
                , cacheJoins = cacheStats.cacheJoins
                , validationSeconds = validationSeconds
                , validationOracleSeconds = validationOracleSeconds
                , validationResetSeconds = validationResetSeconds
                , validationObservations = validationObservations
                , validationDatabaseObservations = validationDatabase
                , validationErrors = validationErrors
                , validationOutcomes = validationOutcomes
                , validationPassed = validationPassed
                , auditSeconds = auditSeconds
                , auditChecks = auditChecks
                , auditCompleted = auditCompleted
                , auditSkipped = auditSkipped
                , anonymizeCompleted = anonymizeCompleted
                , minimalityClaim = claim
                , statementDeletionBounds = bounds
                , curve = if collectCurve then curve else []
                , stages = stages
                , costAttribution = costAttribution
                }
    case runtime of
        Nothing -> pure ()
        Just _ -> do
            let size = BS.length finalSQL
            recordIncumbentIfChanged runtime finalSQL
            emitTrace runtime (TraceStageFinished "validation" (round (validationSeconds * 1000000)) size size)
            count <- case evalAcceptedStatements st of
                Just value | finalSQL == acceptedFinal -> pure value
                _ -> fromRight 0 <$> countStatements dialect finalSQL
            emitTrace runtime $
                TraceRunFinished
                    ( TraceRunResult
                        (evaluationStatusName finalStatus)
                        (minimalityClaimName claim)
                        validationPassed
                        size
                        count
                        attempts
                        cacheStats.cacheHits
                        cacheStats.cacheJoins
                        cancelled
                    )
    pure
        EvaluationResult
            { sql = finalSQL
            , statements =
                if finalSQL == evalAccepted st
                    then evalAcceptedStatements st
                    else Nothing
            , metrics = metrics
            }
seedStatementCounts :: SQLDialect -> Maybe Int -> ByteString -> IO (Map.Map ByteString Int)
seedStatementCounts dialect maybeCount initialSQL = case maybeCount of
    Just count -> pure (Map.singleton initialSQL count)
    Nothing -> do
        counted <- countStatements dialect initialSQL
        pure $ case counted of
            Left _ -> Map.empty
            Right count -> Map.singleton initialSQL count

classifyReductionOutcome ::
    Either SomeException (Maybe result) ->
    (EvaluationStatus, Maybe Text, Bool)
classifyReductionOutcome outcome = case outcome of
    Right (Just _) -> (EvaluationCompleted, Nothing, False)
    Right Nothing -> (EvaluationTimeout, Just "Shared wall-clock budget expired during reduction", False)
    Left err
        | Just (ExecutionBudgetReached _) <- fromException err ->
            (EvaluationExecutionBudget, Nothing, False)
        | Just OracleReapFailed <- fromException err ->
            ( EvaluationError
            , Just "Oracle process group could not be reaped; refusing further oracle executions"
            , True
            )
        | otherwise -> (EvaluationError, Just (T.pack (displayException err)), False)

finalEvaluationStatus :: EvaluationStatus -> Bool -> Bool -> Int -> EvaluationStatus
finalEvaluationStatus status validationPassed validationRejected validationObservations
    | status /= EvaluationCompleted = status
    | not validationPassed && validationRejected = EvaluationValidationFailed
    | not validationPassed && validationObservations < 2 = EvaluationValidationIncomplete
    | not validationPassed = EvaluationValidationFailed
    | otherwise = EvaluationCompleted

finalEvaluationFailure :: Maybe Text -> Bool -> Bool -> Int -> Maybe Text
finalEvaluationFailure failure validationRejected validationPassed validationObservations =
    case failure of
        Just err -> Just err
        Nothing
            | validationRejected ->
                Just "Final candidate failed target validation"
        Nothing
            | not validationPassed && validationObservations < 2 ->
                Just "Repeated final validation did not complete within the shared limits"
        Nothing
            | not validationPassed ->
                Just "Final candidate failed repeated target validation"
        Nothing -> Nothing
