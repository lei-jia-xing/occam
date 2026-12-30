{-# LANGUAGE OverloadedRecordDot #-}

-- | CLI reduction orchestration connecting oracle preparation, reduction strategies, and outputs.
module Runner (
    runOccam,
) where

import Control.Exception (onException)
import Control.Monad (forM_, when)
import Data.Aeson (toJSON)
import Data.ByteString qualified as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, UTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Anonymize (AnonymizeStats (..), anonymizeSQLWithCommit)
import Occam.Certificate (FailingPrefixCache, newFailingPrefixCacheFor)
import Occam.Core (ResultTrace, SessionInit)
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationObserver,
    EvaluationRequest (..),
    EvaluationResult (..),
    EvaluationStatus (..),
    ReductionActionResult (..),
    Stats (..),
    metricPolicyForReduction,
    runEvaluationRequestWithTrace,
    sqlDialectName,
    tracePreflightFailure,
 )
import Occam.Logger (
    LogConfig (..),
    LogFormat (..),
    LogLevel (..),
    Logger (loggerConfig),
    logError,
    logError',
    logInfo',
    logWarn,
    logWarn',
    withLogger,
 )
import Occam.Metrics (MetricPolicy (..))
import Occam.Oracle (
    OracleObservationDetails (..),
    observeExternalOracleDetailedWithContext,
    prepareOracleWithContext,
    resolveOracleContext,
    shellOracleConfig,
    withCandidateWorkdir,
 )
import Occam.Oracle.Inline (newResultTraceTracker, prepareResultOracleWithValidation)
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (..),
    StatementUnit,
    defaultParseOptions,
    parseSQL,
    spanOnlyOptions,
 )
import Occam.Pool (OraclePool, poolMetricsStore)
import Occam.Reducer (
    AuditStats (..),
    ColumnMode (..),
    ConfigError (..),
    ReductionConfig (..),
    ReductionEvidence (..),
    ReductionResult (..),
    ReductionStage (..),
    StageEvent (..),
    StageReporter,
    StatementSearchPolicy,
    columnModeName,
    configErrorMessage,
    defaultReductionConfigFor,
    parseStatementsFast,
    reduceSQLWithResultTraceFull,
    reductionSearchPolicy,
    reuseLatestSQLWithSeed,
    statementAuditWithParser,
    statementDdminWithParser,
    validateReductionConfig,
 )
import Occam.Reducer.Exact (
    reduceExactRewriteDomain,
    reduceExactStatementDomain,
 )
import Occam.StaticAnalysis (
    StallDiagnostics (..),
    StallDiagnosticsInput (..),
    StallStatus (..),
    buildStallDiagnostics,
    collectGlobalBarriers,
 )
import Occam.Trace (TraceRun (..))
import Occam.UI (
    FinishNote (..),
    FinishNoteKind (..),
    FinishSummary (..),
    UI (..),
    UIConfig (..),
    newUI,
 )
import Options (
    DependencyReport (..),
    DumpDepsMode (..),
    ReductionStrategy (..),
    Specified (..),
    ValidatedOptions (..),
    getSpecified,
    resolveColor,
    strategyName,
 )
import Output (
    OutputPlan,
    computeSessionStats,
    countStatementsForCLI,
    dumpDependencyGraph,
    dumpStatementFacts,
    exitCliError,
    exitTimeout,
    explainSliceRetention,
    impactStaticSQL,
    lintStaticSQL,
    readInputBytes,
    reportCliError,
    resolveOutputTargets,
    sliceStaticSQL,
    statsDestination,
    withTraceOutput,
    writeReductionOutputs,
 )
import System.Exit (exitFailure, exitSuccess)
import System.IO (hIsTerminalDevice, hPutStrLn, stderr)
import System.IO.Error (catchIOError, ioeGetErrorString, ioeGetFileName)
import System.Timeout (timeout)

-- | Initialized oracle callbacks, preflight timing, budget config, and optional result trace lookup.
data PreparedOracle = PreparedOracle
    { poInitialStart :: !UTCTime
    , poInitialEnd :: !UTCTime
    , poPreflightDetails :: !OracleObservationDetails
    , poObserver :: !EvaluationObserver
    , poValidate :: !EvaluationObserver
    , poBudgetConfig :: !EvaluationConfig
    , poFailPrefixCache :: !(Maybe FailingPrefixCache)
    , poLookupTrace :: !(BS.ByteString -> IO (Maybe ResultTrace))
    }

resolveLogLevel :: ValidatedOptions -> LogLevel
resolveLogLevel ValidatedOptions {..}
    | valQuiet = LevelError
    | valVerbose || getSpecified valLogLevel == LevelDebug = LevelDebug
    | otherwise = case valLogLevel of
        Explicit lvl -> lvl
        Default defLvl
            | valLogFormat == FormatJSON -> LevelInfo
            | otherwise -> defLvl

-- | Run the full CLI reduction pipeline from validated options.
runOccam :: ValidatedOptions -> IO ()
runOccam opts@ValidatedOptions {..} = do
    isStderrTTY <- hIsTerminalDevice stderr
    useColor <- resolveColor valColor isStderrTTY
    let logCfg =
            LogConfig
                { logMinLevel = resolveLogLevel opts
                , logFormat = valLogFormat
                , logUseColor = useColor
                }
    withLogger logCfg $ \logger ->
        runOccamWithLogger logger useColor opts `catchIOError` \err -> do
            let target = maybe "I/O error" (\path -> "cannot access '" <> T.pack path <> "'") (ioeGetFileName err)
            reportCliError logger "cli" (target <> ": " <> T.pack (ioeGetErrorString err))
            exitFailure

runOccamWithLogger :: Logger -> Bool -> ValidatedOptions -> IO ()
runOccamWithLogger logger useColor opts@ValidatedOptions {..} = do
    forM_ valDependencyReport \report -> do
        case report of
            ExplainSlice request -> explainSliceRetention logger valDialect valInputFile request valOut
            DumpDependencies root mode -> dumpDependencyGraph logger valDialect valInputFile root (mode == DumpFull) valOut
            StaticSlice direction lineRefs objects explainAt ->
                sliceStaticSQL
                    logger
                    valDialect
                    (valInputFile : valExtraInputFiles)
                    direction
                    lineRefs
                    objects
                    explainAt
                    valOut
            LintSQL fmt onlyFiles warningsAsErrors ->
                lintStaticSQL
                    logger
                    valDialect
                    (valInputFile : valExtraInputFiles)
                    onlyFiles
                    warningsAsErrors
                    fmt
                    valOut
            ImpactSQL fmt onlyFiles ->
                impactStaticSQL
                    logger
                    valDialect
                    (valInputFile : valExtraInputFiles)
                    onlyFiles
                    fmt
                    valOut
        exitSuccess
    when valDumpFacts do
        dumpStatementFacts logger valDialect valDumpFactsFkOn valInputFile
        exitSuccess

    oracleCmd <-
        if valResultOracle then pure Nothing else Just <$> requireOracleCommand logger valOracleCmd
    outputs <- resolveOutputTargets logger opts
    let spanOnly =
            valStrategy /= StrategyFull
                && (valStrategy /= StrategyExact || valIntraStatement || isJust oracleCmd)
    (initialSQL, initialStmts, initialBytes, initialParsed) <-
        loadInitialInput logger valDialect True spanOnly valInputFile

    ui <-
        newUI
            UIConfig
                { uiTargetFile = valInputFile
                , uiInitialBytes = initialBytes
                , uiInitialStmts = initialStmts
                , uiDialect = sqlDialectName valDialect
                , uiQuiet = isQuietOutput opts
                , uiVerbose = isVerboseOutput opts
                , uiUseColor = useColor
                }

    let timeoutMicros = round (valTimeoutSecs * 1000000)
        configuredBudget = buildBudgetConfig valCache valJobs valBudgetSecs valMaxOracleExecutions initialStmts
    reductionConfig <-
        either
            (\err -> logError logger "cli" (configErrorMessage err) >> exitCliError)
            pure
            (buildReductionConfigFromOptions opts)

    logInfo'
        logger
        "cli"
        "Starting reduction session"
        [ ("input_file", toJSON valInputFile)
        , ("initial_bytes", toJSON initialBytes)
        , ("initial_statements", toJSON initialStmts)
        , ("oracle_cmd", toJSON oracleCmd)
        , ("jobs", toJSON valJobs)
        , ("strategy", toJSON (strategyName valStrategy))
        ]

    let searchPolicy = case valStrategy of
            StrategyExact
                | valIntraStatement -> "exact-reachable-rewrites"
                | otherwise -> "exact-statement-deletions"
            StrategyAuditOnly -> "singleton-audit"
            _ -> reductionSearchPolicy reductionConfig
        traceRun =
            TraceRun
                (sqlDialectName valDialect)
                (strategyName valStrategy)
                searchPolicy
                valJobs
                initialBytes
                initialStmts
    withTraceOutput logger outputs $ \sink -> do
        prepared <-
            prepareSessionOracle logger opts oracleCmd timeoutMicros reductionConfig configuredBudget initialSQL
                `onException` tracePreflightFailure sink traceRun valDialect initialSQL

        logInfo'
            logger
            "oracle"
            "Initial predicate check passed"
            [ ("initial_statements", toJSON initialStmts)
            , ("initial_bytes", toJSON initialBytes)
            ]

        when (valJobs > 1 && isNothing valResetCmd && not valResultOracle) do
            logWarn
                logger
                "cli"
                "running with --jobs > 1 without --reset may lead to shared database state contamination"

        metricsPolicy <-
            resolveMetricsPolicy logger (statsDestination outputs) valStrategy reductionConfig valJobs
        warning <- newIORef []
        let onAnonymize stats = reportAnonymization logger opts stats >>= writeIORef warning
            reductionAction =
                buildReductionAction
                    valStrategy
                    (if valAnonymize then Just onAnonymize else Nothing)
                    initialParsed
                    (poFailPrefixCache prepared)
                    (poLookupTrace prepared)
                    reductionConfig
                    initialSQL

        result <-
            withCandidateWorkdir $ \_ -> do
                runEvaluationRequestWithTrace
                    sink
                    traceRun
                    timeoutMicros
                    (poObserver prepared)
                    (if isNothing oracleCmd then Just (poValidate prepared) else Nothing)
                    EvaluationRequest
                        { onProgress = uiOnProgress ui
                        , metricsPolicy = metricsPolicy
                        , config = poBudgetConfig prepared
                        , dialect = valDialect
                        , oracleConfig = ()
                        , preflightObservation = Just (detailedObservation (poPreflightDetails prepared))
                        , logger = logger
                        , initialSQL = initialSQL
                        , checkpoint = ""
                        , action = reductionAction
                        , collectCurve = isJust (statsDestination outputs)
                        }

        warnings <- readIORef warning
        finalizeReductionSession
            logger
            ui
            opts
            prepared
            reductionConfig
            initialSQL
            (if spanOnly then Nothing else initialParsed)
            initialBytes
            initialStmts
            outputs
            warnings
            result

finalizeReductionSession ::
    Logger ->
    UI ->
    ValidatedOptions ->
    PreparedOracle ->
    ReductionConfig ->
    BS.ByteString ->
    Maybe (BS.ByteString, (SessionInit, [StatementUnit])) ->
    Int ->
    Int ->
    OutputPlan ->
    [FinishNote] ->
    EvaluationResult ->
    IO ()
finalizeReductionSession logger ui opts@ValidatedOptions {..} prepared reductionConfig initialSQL initialFullParsed initialBytes initialStmts outputs warnings result = do
    let reducedSQL = result.sql
        evaluation = result.metrics
    reducedStmts <-
        case result.statements of
            Just count -> pure count
            Nothing
                | reducedSQL == initialSQL -> pure initialStmts
                | otherwise -> countStatementsForCLI logger valDialect reducedSQL

    let stats =
            computeSessionStats
                initialBytes
                initialStmts
                reducedSQL
                reducedStmts
                (poInitialStart prepared)
                (poInitialEnd prepared)
                valCache
                valAnonymize
                reductionConfig
                valStrategy
                (poBudgetConfig prepared)
                evaluation

    output <- writeReductionOutputs logger outputs initialSQL reducedSQL stats

    logInfo'
        logger
        "cli"
        "Reduction session finished"
        ( [ ("status", toJSON evaluation.runStatus)
          , ("initial_statements", toJSON initialStmts)
          , ("reduced_statements", toJSON reducedStmts)
          , ("initial_bytes", toJSON initialBytes)
          , ("reduced_bytes", toJSON stats.reduced_bytes)
          , ("database_observations", toJSON stats.oracle_executions)
          , ("cache_hits", toJSON stats.cache_hits)
          , ("cache_misses", toJSON stats.cache_misses)
          , ("elapsed_seconds", toJSON evaluation.totalSeconds)
          ]
            ++ [("anonymize_completed", toJSON evaluation.anonymizeCompleted) | valAnonymize]
        )

    notes <- collectFinishNotes opts reductionConfig initialSQL initialFullParsed reducedSQL stats
    uiFinish
        ui
        FinishSummary
            { finishStats = stats
            , finishChanged = reducedSQL /= initialSQL
            , finishAnonymizeRequested = valAnonymize
            , finishMinimalPath = either (const Nothing) Just output
            , finishStatsPath = fromMaybe "" (statsDestination outputs)
            , finishNotes = warnings ++ notes
            }
    case output of
        Left reason -> reportCliError logger "cli" reason
        Right _ -> pure ()
    exitEvaluationStatus evaluation

isQuietOutput :: ValidatedOptions -> Bool
isQuietOutput ValidatedOptions {..} = valQuiet || valLogFormat == FormatJSON

isVerboseOutput :: ValidatedOptions -> Bool
isVerboseOutput ValidatedOptions {..} = valVerbose || getSpecified valLogLevel == LevelDebug

collectFinishNotes ::
    ValidatedOptions ->
    ReductionConfig ->
    BS.ByteString ->
    Maybe (BS.ByteString, (SessionInit, [StatementUnit])) ->
    BS.ByteString ->
    Stats ->
    IO [FinishNote]
collectFinishNotes opts@ValidatedOptions {..} reductionConfig initialSQL initialFullParsed reducedSQL stats
    | isQuietOutput opts || isVerboseOutput opts =
        pure []
    | otherwise = case stallStatus of
        Nothing -> pure []
        Just status -> do
            globalBarriers <- findGlobalBarriers status
            let StallDiagnostics {..} =
                    buildStallDiagnostics
                        StallDiagnosticsInput
                            { sdiStatus = status
                            , sdiReducedBytes = stats.reduced_bytes
                            , sdiReducedStatements = stats.reduced_statements
                            , sdiReductionRatio = stats.reduction_ratio
                            , sdiDialect = sqlDialectName valDialect
                            , sdiIntraStatement = reductionIntraStatement reductionConfig
                            , sdiSupportsSyntaxScope =
                                valStrategy == StrategyFull || valStrategy == StrategyExact
                            , sdiSupportsUnrestricted = valStrategy == StrategyFull
                            , sdiUnrestricted = reductionUnrestricted reductionConfig
                            , sdiJobs = valJobs
                            , sdiGlobalBarriers = globalBarriers
                            }
            pure
                ( [FinishNote NoteBarrier txt | Just txt <- [sdBarrierNote]]
                    ++ [FinishNote NoteHint txt | Just txt <- [sdHintNote]]
                )
    where
        stallStatus = case (stats.status, stats.evaluation_metrics.validationPassed) of
            (EvaluationCompleted, True) -> Just StallCompleted
            (EvaluationTimeout, _) -> Just StallTimeout
            (EvaluationExecutionBudget, _) -> Just StallExecutionBudget
            _ -> Nothing

        maxDiagnosticParseBytes = 4 * 1024 * 1024

        findGlobalBarriers status
            | BS.null reducedSQL || BS.length reducedSQL > maxDiagnosticParseBytes = pure []
            | status == StallCompleted && stats.reduction_ratio >= 25.0 && stats.reduced_statements < 3 =
                pure []
            | reducedSQL == initialSQL
            , Just (_, (initSession, units)) <- initialFullParsed =
                pure (collectGlobalBarriers reducedSQL initSession units)
            | otherwise =
                parseSQL (defaultParseOptions valDialect) reducedSQL >>= \case
                    Left _ -> pure []
                    Right parsed ->
                        pure
                            ( collectGlobalBarriers
                                reducedSQL
                                (parsedInitialSession parsed)
                                (parsedUnits parsed)
                            )

prepareSessionOracle ::
    Logger ->
    ValidatedOptions ->
    Maybe String ->
    Int ->
    ReductionConfig ->
    EvaluationConfig ->
    BS.ByteString ->
    IO PreparedOracle
prepareSessionOracle logger ValidatedOptions {..} oracleCmd timeoutMicros reductionConfig configuredBudget initialSQL = do
    let needTraces = case valStrategy of
            StrategyFull -> valSlicing || reductionEarlyReject reductionConfig
            StrategyExact ->
                isNothing oracleCmd
                    && not valIntraStatement
                    && reductionEarlyReject reductionConfig
            _ -> False
    (rememberTrace, lookupTrace) <- newResultTraceTracker needTraces
    failPrefixCache <-
        if isNothing oracleCmd
            && valStrategy `elem` [StrategyFull, StrategyExact]
            && reductionEarlyReject reductionConfig
            then Just <$> newFailingPrefixCacheFor valDialect
            else pure Nothing
    let totalBudgetMicros = round . (* 1000000) <$> valBudgetSecs :: Maybe Integer
    (initialStart, initialEnd, preflightDetails, observer, validate, preflightMicros) <-
        runPreflight logger totalBudgetMicros $ case oracleCmd of
            Nothing ->
                prepareResultOracleWithValidation
                    needTraces
                    failPrefixCache
                    rememberTrace
                    valDialect
                    timeoutMicros
                    initialSQL
            Just command -> do
                let config = shellOracleConfig command timeoutMicros valResetCmd
                context <- resolveOracleContext config
                prepared <- prepareOracleWithContext config context initialSQL
                let observe started = observeExternalOracleDetailedWithContext started config context
                pure ((,observe,observe) <$> prepared)
    let budgetConfig =
            configuredBudget
                { preflightMicros = preflightMicros
                , preflightAttempts = 1
                , preflightResetMicros = Just (resetElapsedMicros preflightDetails)
                , preflightOracleMicros = oracleElapsedMicros preflightDetails
                }
    pure
        PreparedOracle
            { poInitialStart = initialStart
            , poInitialEnd = initialEnd
            , poPreflightDetails = preflightDetails
            , poObserver = observer
            , poValidate = validate
            , poBudgetConfig = budgetConfig
            , poFailPrefixCache = failPrefixCache
            , poLookupTrace = lookupTrace
            }

resolveMetricsPolicy ::
    Logger ->
    Maybe FilePath ->
    ReductionStrategy ->
    ReductionConfig ->
    Int ->
    IO (Maybe MetricPolicy)
resolveMetricsPolicy _ Nothing _ _ _ = pure Nothing
resolveMetricsPolicy logger (Just _) StrategyFull reductionConfig jobs =
    case metricPolicyForReduction reductionConfig jobs of
        Left err -> logError logger "cli" (configErrorMessage err) >> exitCliError
        Right pol -> pure (Just pol)
resolveMetricsPolicy _ (Just _) StrategyExact config jobs =
    pure
        (Just (MetricPolicy (strategyName StrategyExact) (columnModeName (reductionColumnMode config)) jobs))
resolveMetricsPolicy _ (Just _) strategy _ jobs =
    pure (Just (MetricPolicy (strategyName strategy) (columnModeName ColumnOff) jobs))

buildReductionAction ::
    ReductionStrategy ->
    Maybe (AnonymizeStats -> IO ()) ->
    Maybe (BS.ByteString, (SessionInit, [StatementUnit])) ->
    Maybe FailingPrefixCache ->
    (BS.ByteString -> IO (Maybe ResultTrace)) ->
    ReductionConfig ->
    BS.ByteString ->
    StageReporter ->
    Logger ->
    OraclePool ->
    IO ReductionActionResult
buildReductionAction valStrategy anonymize initialParsed failPrefixCache lookupTrace reductionConfig initialSQL reporter reducerLogger pool = do
    ReductionActionResult sql evidence <- case valStrategy of
        StrategyFull -> do
            ReductionResult out ev <-
                reduceSQLWithResultTraceFull
                    initialParsed
                    failPrefixCache
                    lookupTrace
                    reporter
                    reductionConfig
                    reducerLogger
                    pool
                    initialSQL
            pure (ReductionActionResult out ev)
        StrategyExact -> do
            let dialect = reductionDialect reductionConfig
            ReductionResult out ev <-
                if reductionIntraStatement reductionConfig
                    then reduceExactRewriteDomain failPrefixCache reporter reductionConfig reducerLogger pool initialSQL
                    else
                        reduceExactStatementDomain
                            initialParsed
                            failPrefixCache
                            lookupTrace
                            reporter
                            dialect
                            reducerLogger
                            pool
                            initialSQL
            pure (ReductionActionResult out ev)
        StrategyDdminOnly -> do
            parse <-
                reuseLatestSQLWithSeed
                    initialParsed
                    (parseStatementsFast (poolMetricsStore pool) (reductionDialect reductionConfig))
            (out, ()) <-
                timedCliStage reporter StageGraphFreeSearch initialSQL $
                    (,())
                        <$> statementDdminWithParser
                            (reductionStatementSearch reductionConfig)
                            parse
                            pool
                            initialSQL
            pure (ReductionActionResult out Nothing)
        StrategyAuditOnly -> do
            parse <-
                reuseLatestSQLWithSeed
                    initialParsed
                    (parseStatementsFast (poolMetricsStore pool) (reductionDialect reductionConfig))
            (out, stats) <-
                timedCliStage reporter StageStatementAudit initialSQL $
                    statementAuditWithParser reducerLogger parse pool initialSQL
            pure (ReductionActionResult out (Just (ReductionEvidence out (auditMinimalityConfirmed stats))))
    case anonymize of
        Nothing -> pure (ReductionActionResult sql evidence)
        Just onAnonymize -> do
            (anonSQL, anonStats) <-
                timedCliStage reporter StageAnonymize sql $
                    anonymizeSQLWithCommit
                        (reductionDialect reductionConfig)
                        pool
                        (reporter . AcceptedReplacement)
                        sql
            onAnonymize anonStats
            pure
                ( ReductionActionResult
                    anonSQL
                    (if anonSQL == sql then evidence else Just (VerifiedReplacement anonSQL))
                )

-- Keep text warnings clear of the live progress bar. Structured logs retain the counts.
reportAnonymization :: Logger -> ValidatedOptions -> AnonymizeStats -> IO [FinishNote]
reportAnonymization logger opts AnonymizeStats {..}
    | incomplete && not (isQuietOutput opts || isVerboseOutput opts) =
        pure [FinishNote NoteWarning message | logMinLevel (loggerConfig logger) <= LevelWarn]
    | otherwise = do
        let logSummary = if incomplete then logWarn' else logInfo'
        logSummary
            logger
            "anonymize"
            message
            [ ("accepted_bundles", toJSON anonBundlesAccepted)
            , ("rejected_bundles", toJSON anonBundlesRejected)
            , ("oracle_calls", toJSON anonOracleCalls)
            , ("skipped_string_literals", toJSON anonSkippedStrings)
            , ("skipped_number_literals", toJSON anonSkippedNumbers)
            , ("skipped_identifier_phases", toJSON anonSkippedIdentifierPhases)
            , ("retained_comments", toJSON anonRetainedComments)
            ]
        pure []
    where
        incomplete =
            anonBundlesRejected > 0
                || anonSkippedStrings > 0
                || anonSkippedNumbers > 0
                || anonSkippedIdentifierPhases
                || anonRetainedComments
        message
            | anonRetainedComments =
                "Anonymization may be incomplete. Review SQL and unchanged comments before sharing."
            | incomplete = "Anonymization may be incomplete. Review output before sharing."
            | otherwise = "Anonymization pass finished"

exitEvaluationStatus :: EvaluationMetrics -> IO a
exitEvaluationStatus evaluation = case evaluation.runStatus of
    EvaluationCompleted
        | evaluation.validationPassed -> exitSuccess
        | otherwise -> exitFailure
    EvaluationTimeout -> exitTimeout
    EvaluationExecutionBudget -> exitTimeout
    _ -> exitFailure

timedCliStage ::
    StageReporter ->
    ReductionStage ->
    BS.ByteString ->
    IO (BS.ByteString, a) ->
    IO (BS.ByteString, a)
timedCliStage reporter stage initialSQL action = do
    reporter (StageStarted stage)
    start <- getMonotonicTimeNSec
    result@(sql, _) <- action
    end <- getMonotonicTimeNSec
    let elapsed = fromIntegral (end - start) / 1000000000
    reporter (StageFinished stage elapsed (BS.length initialSQL) (BS.length sql))
    pure result

requireOracleCommand :: Logger -> Maybe String -> IO String
requireOracleCommand _ (Just command) = pure command
requireOracleCommand logger Nothing = do
    let message = "no action specified: choose --oracle COMMAND, --result-oracle, or a static inspection flag"
        hint = "e.g. -c './check.sh', --result-oracle (sqlite/duckdb), --slice, --lint, --impact, or --help"
    case logFormat (loggerConfig logger) of
        FormatJSON -> logError' logger "cli" message [("hint", toJSON (hint :: T.Text))]
        FormatText -> do
            reportCliError logger "cli" message
            hPutStrLn stderr (" note: " ++ T.unpack hint)
    exitCliError

loadInitialInput ::
    Logger ->
    SQLDialect ->
    Bool ->
    Bool ->
    FilePath ->
    IO (BS.ByteString, Int, Int, Maybe (BS.ByteString, (SessionInit, [StatementUnit])))
loadInitialInput logger dialect reuseInitialParse spanOnly inputFile = do
    sql <- readInputBytes logger inputFile
    if not reuseInitialParse
        then do
            statements <- countStatementsForCLI logger dialect sql
            pure (sql, statements, BS.length sql, Nothing)
        else do
            let options = if spanOnly then spanOnlyOptions dialect else defaultParseOptions dialect
            parsed <- parseSQL options sql
            case parsed of
                Left err -> do
                    let message = "SQL parser failed while counting statements: " <> T.pack (show err)
                    reportCliError logger "parser" message
                    exitFailure
                Right p ->
                    pure
                        ( sql
                        , length (parsedUnits p)
                        , BS.length sql
                        , Just (sql, (parsedInitialSession p, parsedUnits p))
                        )

buildReductionConfigFromOptions :: ValidatedOptions -> Either ConfigError ReductionConfig
buildReductionConfigFromOptions ValidatedOptions {..} =
    buildReductionConfig
        valSlicing
        valClosure
        valStatementOrder
        valIntraStatement
        valAstBatching
        valColumnMode
        valUnrestricted
        valDialect

buildReductionConfig ::
    Bool ->
    Bool ->
    StatementSearchPolicy ->
    Bool ->
    Bool ->
    ColumnMode ->
    Bool ->
    SQLDialect ->
    Either ConfigError ReductionConfig
buildReductionConfig slicing closure statementOrder intra astBatching columnMode unrestricted dialect = do
    let config =
            (defaultReductionConfigFor dialect)
                { reductionSlicing = slicing
                , reductionClosure = closure
                , reductionStatementSearch = statementOrder
                , reductionIntraStatement = intra
                , reductionAstBatching = astBatching
                , reductionColumnMode = columnMode
                , reductionUnrestricted = unrestricted
                }
    validateReductionConfig config
    pure config

buildBudgetConfig ::
    Bool -> Int -> Maybe Double -> Maybe Int -> Int -> EvaluationConfig
buildBudgetConfig cacheEnabled jobs budgetSecs maxExecutions initialStmts =
    EvaluationConfig
        { cacheEnabled = cacheEnabled
        , jobs = jobs
        , totalTimeoutMicros = round . (* 1000000) <$> budgetSecs
        , maxOracleExecutions = maxExecutions
        , preflightMicros = 0
        , preflightAttempts = 0
        , preflightResetMicros = Nothing
        , preflightOracleMicros = Nothing
        , initialStatements = Just initialStmts
        }

runPreflight ::
    Logger ->
    Maybe Integer ->
    IO (Either T.Text (OracleObservationDetails, EvaluationObserver, EvaluationObserver)) ->
    IO (UTCTime, UTCTime, OracleObservationDetails, EvaluationObserver, EvaluationObserver, Int)
runPreflight logger totalBudgetMicros prepare = do
    initialStart <- getCurrentTime
    preflightStart <- toInteger <$> getMonotonicTimeNSec
    prepared <- runWithinBudget preflightStart totalBudgetMicros prepare
    (details, observer, validate) <- case prepared of
        Nothing -> do
            let limit =
                    maybe
                        ""
                        (\us -> " of " <> T.pack (show (fromInteger us / 1000000 :: NominalDiffTime)))
                        totalBudgetMicros
            reportCliError logger "oracle" ("initial predicate check exceeded the total budget" <> limit)
            exitTimeout
        Just (Left err) -> do
            reportCliError logger "oracle" ("initial predicate check failed: " <> err)
            exitFailure
        Just (Right checked) -> pure checked
    preflightEnd <- toInteger <$> getMonotonicTimeNSec
    initialEnd <- getCurrentTime
    let micros =
            fromInteger
                (min (toInteger (maxBound :: Int)) (max 0 ((preflightEnd - preflightStart) `div` 1000)))
    pure (initialStart, initialEnd, details, observer, validate, micros)

runWithinBudget :: Integer -> Maybe Integer -> IO a -> IO (Maybe a)
runWithinBudget _ Nothing act = Just <$> act
runWithinBudget started (Just totalMicros) act = do
    now <- toInteger <$> getMonotonicTimeNSec
    let remaining = max 0 (totalMicros - (now - started) `div` 1000)
        timeoutMicros = fromInteger (min remaining (toInteger (maxBound :: Int)))
    timeout timeoutMicros act
