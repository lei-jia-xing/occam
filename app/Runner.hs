{-# LANGUAGE OverloadedRecordDot #-}

-- | CLI reduction orchestration connecting oracle preparation, reduction strategies, and outputs.
module Runner (
    runOccam,
) where

import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (forM_, when)
import Data.Aeson (toJSON)
import Data.ByteString qualified as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (UTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Certificate (FailingPrefixCache, newFailingPrefixCacheFor)
import Occam.Core (ResultTrace, SessionInit, Span (..), Statement (..), StatementId (..))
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
    runEvaluationRequestWithNativeValidation,
    runEvaluationRequestWithObserver,
    sqlDialectName,
 )
import Occam.Logger (
    LogConfig (..),
    LogFormat (..),
    LogLevel (..),
    Logger,
    logError,
    logInfo',
    logWarn,
    withLogger,
 )
import Occam.Metrics (MetricPolicy (..))
import Occam.Oracle (
    OracleObservation (..),
    OracleObservationDetails (..),
    OracleReapFailed (..),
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
    StatementUnit (unitStatement),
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
    reuseLatestSQLWithSeed,
    statementAuditWithParser,
    statementDdminWithParser,
    validateReductionConfig,
 )
import Occam.Reducer.Exact (
    reduceExactRewriteDomain,
    reduceExactStatementDomain,
 )
import Occam.UI (
    FinishSummary (..),
    UI (..),
    UIConfig (..),
    newUI,
 )
import Options (
    DependencyReport (..),
    ReductionStrategy (..),
    Specified (..),
    ValidatedOptions (..),
    getSpecified,
    resolveColor,
    strategyName,
 )
import Output (
    computeSessionStats,
    countStatementsForCLI,
    displayText,
    dumpDependencyGraph,
    dumpStatementFacts,
    exitCliError,
    exitTimeout,
    explainSliceRetention,
    readInputBytes,
    resolveOutputTargets,
    statementLabel,
    writeReductionOutputs,
 )
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.IO (hIsTerminalDevice, hPutStrLn, stderr)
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
    withLogger logCfg (\logger -> runOccamWithLogger logger useColor opts)

runOccamWithLogger :: Logger -> Bool -> ValidatedOptions -> IO ()
runOccamWithLogger logger useColor opts@ValidatedOptions {..} = do
    forM_ valDependencyReport \report -> do
        case report of
            ExplainSlice request -> explainSliceRetention valDialect valInputFile request
            DumpDependencies root -> dumpDependencyGraph valDialect valInputFile root
        exitSuccess
    when valDumpFacts do
        dumpStatementFacts valDialect valDumpFactsFkOn valInputFile
        exitSuccess

    oracleCmd <- if valResultOracle then pure Nothing else Just <$> requireOracleCommand valOracleCmd
    forM_ valProbeDelete (runProbeDelete logger opts oracleCmd)
    (writeToStdout, targetMinimalPath, statsPath) <-
        resolveOutputTargets valInputFile valOut valInPlace valStatsFile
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
                , uiQuiet = valQuiet
                , uiVerbose = valVerbose || getSpecified valLogLevel == LevelDebug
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

    prepared <-
        prepareSessionOracle
            opts
            oracleCmd
            timeoutMicros
            reductionConfig
            configuredBudget
            initialSQL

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

    metricsPolicy <- resolveMetricsPolicy logger valStatsFile valStrategy reductionConfig valJobs
    let reductionAction =
            buildReductionAction
                valStrategy
                initialParsed
                (poFailPrefixCache prepared)
                (poLookupTrace prepared)
                reductionConfig
                initialSQL

    result <-
        withCandidateWorkdir $ \_ -> do
            let runEvaluation
                    | isNothing oracleCmd =
                        runEvaluationRequestWithNativeValidation
                            timeoutMicros
                            (poObserver prepared)
                            (poValidate prepared)
                    | otherwise =
                        runEvaluationRequestWithObserver timeoutMicros (poObserver prepared)
            runEvaluation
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
                    , collectCurve = isJust valStatsFile
                    }

    finalizeReductionSession
        logger
        ui
        opts
        prepared
        reductionConfig
        initialSQL
        initialBytes
        initialStmts
        writeToStdout
        targetMinimalPath
        statsPath
        result

finalizeReductionSession ::
    Logger ->
    UI ->
    ValidatedOptions ->
    PreparedOracle ->
    ReductionConfig ->
    BS.ByteString ->
    Int ->
    Int ->
    Bool ->
    FilePath ->
    FilePath ->
    EvaluationResult ->
    IO ()
finalizeReductionSession logger ui ValidatedOptions {..} prepared reductionConfig initialSQL initialBytes initialStmts writeToStdout targetMinimalPath statsPath result = do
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
                reductionConfig
                valStrategy
                (poBudgetConfig prepared)
                evaluation

    writeReductionOutputs
        logger
        valInputFile
        valInPlace
        writeToStdout
        targetMinimalPath
        statsPath
        initialSQL
        reducedSQL
        stats
        evaluation

    let reducedBytes = BS.length reducedSQL
    logInfo'
        logger
        "cli"
        "Reduction session finished"
        [ ("status", toJSON evaluation.runStatus)
        , ("initial_statements", toJSON initialStmts)
        , ("reduced_statements", toJSON reducedStmts)
        , ("initial_bytes", toJSON initialBytes)
        , ("reduced_bytes", toJSON reducedBytes)
        , ("database_observations", toJSON stats.oracle_executions)
        , ("cache_hits", toJSON stats.cache_hits)
        , ("cache_misses", toJSON stats.cache_misses)
        , ("elapsed_seconds", toJSON evaluation.totalSeconds)
        ]

    uiFinish
        ui
        FinishSummary
            { finishMetrics = evaluation
            , finishInitialBytes = initialBytes
            , finishReducedBytes = reducedBytes
            , finishInitialStmts = initialStmts
            , finishReducedStmts = reducedStmts
            , finishMinimalPath = targetMinimalPath
            , finishStatsPath = statsPath
            }
    exitEvaluationStatus evaluation

prepareSessionOracle ::
    ValidatedOptions ->
    Maybe String ->
    Int ->
    ReductionConfig ->
    EvaluationConfig ->
    BS.ByteString ->
    IO PreparedOracle
prepareSessionOracle ValidatedOptions {..} oracleCmd timeoutMicros reductionConfig configuredBudget initialSQL = do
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
        runPreflight totalBudgetMicros $
            prepareOracleObservers
                valDialect
                oracleCmd
                valResetCmd
                timeoutMicros
                needTraces
                failPrefixCache
                rememberTrace
                initialSQL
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

-- | The common baseline check, search observer and fresh validation observer.
prepareOracleObservers ::
    SQLDialect ->
    Maybe String ->
    Maybe String ->
    Int ->
    Bool ->
    Maybe FailingPrefixCache ->
    (BS.ByteString -> ResultTrace -> IO ()) ->
    BS.ByteString ->
    IO (Either T.Text (OracleObservationDetails, EvaluationObserver, EvaluationObserver))
prepareOracleObservers dialect oracleCmd reset micros needTraces failPrefixCache rememberTrace initialSQL =
    case oracleCmd of
        Nothing ->
            prepareResultOracleWithValidation needTraces failPrefixCache rememberTrace dialect micros initialSQL
        Just command -> do
            let config = shellOracleConfig command micros reset
            context <- resolveOracleContext config
            prepared <- prepareOracleWithContext config context initialSQL
            let observe started = observeExternalOracleDetailedWithContext started config context
            pure ((,observe,observe) <$> prepared)

-- | Compare the baseline with exactly one deletion, without proposing or applying an edit in a reducer.
runProbeDelete :: Logger -> ValidatedOptions -> Maybe String -> Int -> IO a
runProbeDelete logger ValidatedOptions {..} oracleCmd sid = do
    sql <- readInputBytes (Just logger) valInputFile
    parsed <- parseSQL (spanOnlyOptions valDialect) sql
    units <- case parsed of
        Left err -> hPutStrLn stderr ("error: failed to parse input: " ++ show err) >> exitCliError
        Right p -> pure (parsedUnits p)
    stmt <- case find ((== StatementId sid) . stmtId) (map unitStatement units) of
        Just found -> pure found
        Nothing -> do
            hPutStrLn
                stderr
                ( "error: statement #"
                    ++ show sid
                    ++ " does not exist (input has "
                    ++ show (length units)
                    ++ " statements)"
                )
            exitCliError
    let Span start end = stmtSpan stmt
        -- Client directives live between statement spans. Unlike a reduction
        -- cut, an isolated counterfactual must not delete them or the separators.
        candidate = BS.take start sql <> BS.drop end sql
        perRunMicros = round (valTimeoutSecs * 1000000)
        totalMicros = round . (* 1000000) <$> valBudgetSecs
        finish code status detail = do
            BS.putStr $
                TE.encodeUtf8 $
                    "Delete "
                        <> statementLabel stmt
                        <> " (UTF-8 bytes)\n"
                        <> "Candidate: "
                        <> status
                        <> " ("
                        <> displayText (T.unwords (T.words detail))
                        <> ")\n"
            exitWith code
        notTested = finish (ExitFailure 3) "not tested"
    started <- toInteger <$> getMonotonicTimeNSec
    baseline <-
        runWithinBudget started totalMicros $
            probeIO $
                prepareOracleObservers
                    valDialect
                    oracleCmd
                    valResetCmd
                    perRunMicros
                    False
                    Nothing
                    (\_ _ -> pure ())
                    sql
    case baseline of
        Nothing -> finish (ExitFailure 124) "not tested" "total time budget expired during baseline"
        Just (Left reason) -> notTested ("baseline error: " <> reason)
        Just (Right (Left reason)) -> notTested ("baseline did not pass: " <> reason)
        Just (Right (Right (_, _, validate)))
            | valMaxOracleExecutions == Just 1 ->
                finish (ExitFailure 124) "not tested" "baseline accepted; execution cap leaves no candidate check"
            | otherwise -> do
                entered <- newIORef False
                observation <-
                    runWithinBudget started totalMicros $
                        probeIO $
                            validate (writeIORef entered True) candidate
                candidateStarted <- readIORef entered
                let stage = if candidateStarted then "candidate oracle started" else "candidate oracle not started"
                    verdict code status detail = finish code status ("baseline accepted; " <> stage <> "; " <> detail)
                case observation of
                    Nothing -> verdict (ExitFailure 124) "timed out" "total time budget expired"
                    Just (Left reason) -> verdict (ExitFailure 3) "error" reason
                    Just (Right details) -> case detailedObservation details of
                        OracleFinished ExitSuccess -> finish ExitSuccess "accepted" "baseline accepted; one candidate check"
                        OracleFinished (ExitFailure code)
                            | code < 0 ->
                                verdict (ExitFailure 3) "error" ("oracle terminated by signal " <> T.pack (show (negate code)))
                            | otherwise -> finish (ExitFailure 1) "rejected" "baseline accepted; one candidate check"
                        OracleTimedOut -> verdict (ExitFailure 124) "timed out" "per-check timeout"
                        OracleResetFailed -> verdict (ExitFailure 3) "error" "reset failed"
                        OracleIOFailed reason -> verdict (ExitFailure 3) "error" reason

probeIO :: IO a -> IO (Either T.Text a)
probeIO action =
    (Right <$> action)
        `catches` [ Handler (\err -> pure (Left (T.pack (show (err :: IOException)))))
                  , Handler (\OracleReapFailed -> pure (Left "failed to stop the oracle process group"))
                  ]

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
    Maybe (BS.ByteString, (SessionInit, [StatementUnit])) ->
    Maybe FailingPrefixCache ->
    (BS.ByteString -> IO (Maybe ResultTrace)) ->
    ReductionConfig ->
    BS.ByteString ->
    StageReporter ->
    Logger ->
    OraclePool ->
    IO ReductionActionResult
buildReductionAction valStrategy initialParsed failPrefixCache lookupTrace reductionConfig initialSQL reporter reducerLogger pool =
    case valStrategy of
        StrategyFull -> do
            ReductionResult sql evidence <-
                reduceSQLWithResultTraceFull
                    initialParsed
                    failPrefixCache
                    lookupTrace
                    reporter
                    reductionConfig
                    reducerLogger
                    pool
                    initialSQL
            pure (ReductionActionResult sql evidence)
        StrategyExact -> do
            let dialect = reductionDialect reductionConfig
            ReductionResult sql evidence <-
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
            pure (ReductionActionResult sql evidence)
        StrategyDdminOnly -> do
            parse <-
                reuseLatestSQLWithSeed
                    initialParsed
                    (parseStatementsFast (poolMetricsStore pool) (reductionDialect reductionConfig))
            sql <-
                statementDdminWithParser
                    (reductionStatementSearch reductionConfig)
                    parse
                    pool
                    initialSQL
            pure (ReductionActionResult sql Nothing)
        StrategyAuditOnly -> do
            parse <-
                reuseLatestSQLWithSeed
                    initialParsed
                    (parseStatementsFast (poolMetricsStore pool) (reductionDialect reductionConfig))
            auditStart <- toInteger <$> getMonotonicTimeNSec
            reporter (StageStarted StageStatementAudit)
            (sql, stats) <- statementAuditWithParser reducerLogger parse pool initialSQL
            auditEnd <- toInteger <$> getMonotonicTimeNSec
            let elapsed = fromIntegral (auditEnd - auditStart) / 1000000000 :: Double
            reporter (StageFinished StageStatementAudit elapsed (BS.length initialSQL) (BS.length sql))
            pure (ReductionActionResult sql (Just (ReductionEvidence sql (auditMinimalityConfirmed stats))))

exitEvaluationStatus :: EvaluationMetrics -> IO a
exitEvaluationStatus evaluation = case evaluation.runStatus of
    EvaluationCompleted
        | evaluation.validationPassed -> exitSuccess
        | otherwise -> exitFailure
    EvaluationTimeout -> exitTimeout
    EvaluationExecutionBudget -> exitTimeout
    _ -> exitFailure

requireOracleCommand :: Maybe String -> IO String
requireOracleCommand (Just command) = pure command
requireOracleCommand Nothing = do
    hPutStrLn stderr "error: specify --oracle COMMAND or --result-oracle"
    hPutStrLn stderr " note: specify predicate with -c or --oracle (e.g. -c './check.sh')"
    exitCliError

loadInitialInput ::
    Logger ->
    SQLDialect ->
    Bool ->
    Bool ->
    FilePath ->
    IO (BS.ByteString, Int, Int, Maybe (BS.ByteString, (SessionInit, [StatementUnit])))
loadInitialInput logger dialect reuseInitialParse spanOnly inputFile = do
    sql <- readInputBytes (Just logger) inputFile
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
                    logError logger "parser" message
                    hPutStrLn stderr ("error: " ++ T.unpack message)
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
    Maybe Integer ->
    IO (Either T.Text (OracleObservationDetails, EvaluationObserver, EvaluationObserver)) ->
    IO (UTCTime, UTCTime, OracleObservationDetails, EvaluationObserver, EvaluationObserver, Int)
runPreflight totalBudgetMicros prepare = do
    initialStart <- getCurrentTime
    preflightStart <- toInteger <$> getMonotonicTimeNSec
    prepared <- runWithinBudget preflightStart totalBudgetMicros prepare
    (details, observer, validate) <- case prepared of
        Nothing -> do
            hPutStrLn stderr "error: initial predicate check exceeded the total budget"
            exitTimeout
        Just (Left err) -> do
            hPutStrLn stderr ("error: initial predicate check failed: " ++ T.unpack err)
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
