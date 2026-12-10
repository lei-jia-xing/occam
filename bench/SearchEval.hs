{-# LANGUAGE OverloadedRecordDot #-}

{- | Empirical single-worker external-oracle search benchmark covering synthetic
  64-statement shapes, coupled noncontiguous groups, nonmonotone constraints,
  all six SQL dialects, and native SQLite contracts used purely as black-box
  predicates.
-}
module SearchEval (
    runExternalSearchEval,
    runBarrierProposalEval,
) where

import Control.Monad (forM, unless)
import Data.Aeson (ToJSON (..), Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)
import Occam.Certificate (missingDefinitionCertificate)
import Occam.Core (
    OracleOutcome (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    Statement (..),
    StatementId (..),
 )
import Occam.Dependency (DependencyGraph (..), analyzeStatements, buildGraph)
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationPoint (..),
    EvaluationProgress (..),
    EvaluationRequest (..),
    EvaluationResult (..),
    ReductionActionResult (..),
    minimalityClaimName,
    runEvaluationRequestWithObserver,
 )
import Occam.Harness.Corpus (CorpusCase (..), loadRealFuzzCorpus)
import Occam.Logger (nullLogger)
import Occam.Metrics (MetricPolicy (..))
import Occam.Oracle (
    OracleObservation (..),
    OracleObservationDetails (..),
 )
import Occam.Oracle.Sqlite (
    generateSqliteContract,
    generateSqliteContractTimeout,
    sqliteContractOracle,
 )
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (..),
    StatementUnit (..),
    defaultParseOptions,
    dialectName,
    parseSQL,
 )
import Occam.Pool (poolMetricsStore, poolOracle, reportCandidateCount)
import Occam.Proposals (buildRelaxedGraph)
import Occam.Reducer (
    ReductionConfig (..),
    ReductionResult (..),
    StatementSearchPolicy (..),
    cutRemovedStatementIds,
    cutRemovedStatementInts,
    defaultReductionConfigFor,
    parseStatementsFast,
    reduceSQLWithEvidence,
    reductionSearchPolicy,
 )
import Occam.Reducer.Exact (
    ExactSearchResult (..),
    ExactSearchStatus (ExactOptimal),
    RejectionCertificate (..),
    exactStatementAuditEvidence,
    searchExactAcceptedStatements,
 )
import Occam.Slicer (backwardSliceFast)
import System.Exit (ExitCode (..), die)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Text.Printf (printf)

data SearchArm
    = Pipeline !ReductionConfig
    | AuditOnly
    | MonotoneQuickXplain
    | ExactSearch !(IntSet -> Maybe RejectionCertificate)

data SearchWorkload = SearchWorkload
    { wlName :: !String
    , wlCategory :: !String
    , wlDialect :: !SQLDialect
    , wlInput :: !ByteString
    , wlOracle :: !(ByteString -> IO OracleOutcome)
    , wlUpwardClosed :: !Bool
    , wlExactArms :: ![(String, SearchArm)]
    }

data RunMetrics = RunMetrics
    { rmArm :: !String
    , rmWorkload :: !String
    , rmCategory :: !String
    , rmDialect :: !String
    , rmStatus :: !String
    , rmInitialBytes :: !Int
    , rmInitialStmts :: !Int
    , rmFinalBytes :: !Int
    , rmFinalStmts :: !Int
    , rmPhysicalCalls :: !Int
    , rmSearchCalls :: !Int
    , rmCallsByStage :: !(Map T.Text Int)
    , rmCallsToFirstShrink :: !(Maybe Int)
    , rmBest16 :: !Int
    , rmBest32 :: !Int
    , rmBest64 :: !Int
    , rmBest128 :: !Int
    , rmAuditCompleted :: !Bool
    , rmValidationPassed :: !Bool
    , rmOneMinimalVerified :: !Bool
    , rmMinimalityClaim :: !String
    , rmTotalSeconds :: !Double
    , rmCurve :: ![EvaluationPoint]
    , rmExactSearch :: !(Maybe Value)
    }

instance ToJSON RunMetrics where
    toJSON rm =
        object
            [ "arm" .= rmArm rm
            , "workload" .= rmWorkload rm
            , "category" .= rmCategory rm
            , "dialect" .= rmDialect rm
            , "status" .= rmStatus rm
            , "initial_bytes" .= rmInitialBytes rm
            , "initial_statements" .= rmInitialStmts rm
            , "final_bytes" .= rmFinalBytes rm
            , "final_statements" .= rmFinalStmts rm
            , "physical_calls" .= rmPhysicalCalls rm
            , "search_calls" .= rmSearchCalls rm
            , "search_calls_by_stage" .= rmCallsByStage rm
            , "calls_to_first_shrink" .= rmCallsToFirstShrink rm
            , "best_bytes_at_16" .= rmBest16 rm
            , "best_bytes_at_32" .= rmBest32 rm
            , "best_bytes_at_64" .= rmBest64 rm
            , "best_bytes_at_128" .= rmBest128 rm
            , "audit_completed" .= rmAuditCompleted rm
            , "validation_passed" .= rmValidationPassed rm
            , "one_minimal_verified" .= rmOneMinimalVerified rm
            , "minimality_claim" .= rmMinimalityClaim rm
            , "total_seconds" .= rmTotalSeconds rm
            , "curve" .= rmCurve rm
            , "exact_search" .= rmExactSearch rm
            ]

runExternalSearchEval :: Maybe Int -> FilePath -> IO ()
runExternalSearchEval mBudget outPath = do
    workloads <- buildWorkloads
    putStrLn $
        "=== External Oracle Search Evaluation (jobs=1, workloads="
            ++ show (length workloads)
            ++ ", call_budget="
            ++ maybe "unlimited" show mBudget
            ++ ") ==="
    withSystemTempDirectory "occam-search-eval" $ \tmpDir -> do
        allResults <- forM workloads $ \wl -> do
            armRuns <- forM (buildArms wl) $ runWorkloadArm tmpDir mBudget wl
            pure (wl, armRuns)
        printSummaryTable allResults
        let reportJson :: Value
            reportJson =
                object
                    [ "call_budget" .= mBudget
                    , "jobs" .= (1 :: Int)
                    , "exact_node_budget" .= exactNodeBudget
                    , "curve_call_index" .= ("physical_executions_including_preflight" :: T.Text)
                    , "runs" .= concatMap snd allResults
                    ]
        LBS.writeFile outPath (encode reportJson)
        putStrLn $ "\nSaved detailed report to " ++ outPath

-- Compare slices at the same trailing anchor. The larger corpus supplies
-- candidate coverage; deterministic predicates supply fresh verdicts.
runBarrierProposalEval :: FilePath -> IO ()
runBarrierProposalEval output = do
    corpus <- loadRealFuzzCorpus "benchmarks/real_fuzz_corpus" >>= either die pure
    workloads <- buildWorkloads
    static <- forM corpus \item ->
        barrierProposalReport item.corpusId item.corpusDialect item.corpusSql Nothing
    validated <- forM workloads \wl ->
        barrierProposalReport (T.pack wl.wlName) wl.wlDialect wl.wlInput (Just wl.wlOracle)
    LBS.writeFile output (encode (object ["corpus" .= static, "oracle_workloads" .= validated]))

barrierProposalReport ::
    T.Text -> SQLDialect -> ByteString -> Maybe (ByteString -> IO OracleOutcome) -> IO Value
barrierProposalReport name dialect sql oracle = do
    parsed <- parseSQL (defaultParseOptions dialect) sql >>= either (die . show) pure
    let units = parsedUnits parsed
        statements = map unitStatement units
        session = parsedInitialSession parsed
        baseline = analyzeStatements session units
        globalRelaxed = buildRelaxedGraph session statements baseline
        factsById = Map.toAscList (graphFacts baseline)
        render graph = case listToMaybe (reverse statements) of
            Nothing -> sql
            Just anchor -> cutRemovedStatementInts sql statements (backwardSliceFast (unStatementId (stmtId anchor)) graph)
        conservativeBytes = render baseline
        globalBytes = render globalRelaxed
        dropBarrier sid ordinal (key, facts)
            | key == sid =
                let (before, rest) = splitAt ordinal (factBarriers facts)
                 in (key, facts {factBarriers = before ++ drop 1 rest})
            | otherwise = (key, facts)
        variants =
            [ (sid, barrier, render (buildGraph session (map (dropBarrier sid ordinal) factsById)))
            | (sid, facts) <- factsById
            , (ordinal, barrier) <- zip [0 ..] (factBarriers facts)
            ]
        smaller = filter ((< BS.length sql) . BS.length)
        candidates =
            Set.toAscList
                (Set.fromList (smaller (conservativeBytes : globalBytes : [bytes | (_, _, bytes) <- variants])))
    observed <- case oracle of
        Nothing -> pure Map.empty
        Just test -> do
            initial <- test sql
            unless
                (initial == OracleAccepted)
                (die ("Barrier experiment preflight failed for " ++ T.unpack name))
            Map.fromList <$> forM candidates (\bytes -> (bytes,) . show <$> test bytes)
    let summary bytes = object ["bytes" .= BS.length bytes, "verdict" .= Map.lookup bytes observed]
    pure $
        object
            [ "name" .= name
            , "dialect" .= dialectName dialect
            , "initial_bytes" .= BS.length sql
            , "statements" .= length statements
            , "global_fence" .= graphHasGlobalBarrier baseline
            , "conservative" .= summary conservativeBytes
            , "without_global" .= summary globalBytes
            , "unique_shrinking_candidates" .= length candidates
            , "physical_proposal_calls" .= Map.size observed
            , "individual_barriers"
                .= [ object
                        [ "statement" .= unStatementId sid
                        , "scope" .= show (barrierScope barrier)
                        , "reason" .= show (barrierReason barrier)
                        , "candidate" .= summary bytes
                        , "differs_from_baselines" .= (bytes /= conservativeBytes && bytes /= globalBytes)
                        ]
                   | (sid, barrier, bytes) <- variants
                   ]
            ]

buildArms :: SearchWorkload -> [(String, SearchArm)]
buildArms wl =
    [ ("full-baseline", Pipeline (defaults {reductionStatementSearch = StatementRanked}))
    , ("byte-weighted", Pipeline (defaults {reductionStatementSearch = StatementByteWeighted}))
    , ("bisect", Pipeline bisect)
    , ("bisect-nogrp", Pipeline (bisect {reductionGroupProposals = False}))
    , ("audit-only", AuditOnly)
    ]
        ++ [("quickxplain", MonotoneQuickXplain) | wlUpwardClosed wl]
        ++ wlExactArms wl
    where
        -- Pin the historical balanced tier so policy arms stay comparable
        -- with the numbers recorded in benchmarks/README.md.
        defaults = (defaultReductionConfigFor (wlDialect wl)) {reductionUnrestricted = True}
        bisect = defaults {reductionStatementSearch = StatementBisect}

exactNodeBudget :: Natural
exactNodeBudget = 100000

runWorkloadArm ::
    FilePath -> Maybe Int -> SearchWorkload -> (String, SearchArm) -> IO RunMetrics
runWorkloadArm tmpDir mBudget wl (armName, arm) = do
    let oracle = wlOracle wl
        observe onStart candidate = do
            onStart
            started <- getMonotonicTimeNSec
            outcome <- oracle candidate
            ended <- getMonotonicTimeNSec
            let obs = case outcome of
                    OracleAccepted -> OracleFinished ExitSuccess
                    OracleRejected -> OracleFinished (ExitFailure 1)
                    OracleInconclusive -> OracleTimedOut
                elapsed = fromIntegral ((ended - started) `div` 1000)
            pure
                OracleObservationDetails
                    { detailedObservation = obs
                    , totalElapsedMicros = elapsed
                    , resetElapsedMicros = 0
                    , oracleElapsedMicros = Just elapsed
                    }

    preflight <- observe (pure ()) (wlInput wl)
    unless (detailedObservation preflight == OracleFinished ExitSuccess) $
        die $
            "Preflight failed on workload " ++ wlName wl

    initial <- parseUnitsFor wl (wlInput wl)
    exactRun <- newIORef Nothing
    searchStage <- newIORef "search"
    stageCalls <- newIORef Map.empty
    let initCount = length initial
        policy = case arm of
            Pipeline cfg -> reductionSearchPolicy cfg
            _ -> T.pack armName
        req =
            EvaluationRequest
                { onProgress = \case
                    ProgressStage stage -> writeIORef searchStage stage
                    ProgressCandidateTested _ False _ -> do
                        stage <- readIORef searchStage
                        modifyIORef' stageCalls (Map.insertWith (+) stage 1)
                    _ -> pure ()
                , metricsPolicy = Just (MetricPolicy policy "off" 1)
                , config =
                    EvaluationConfig
                        { cacheEnabled = True
                        , jobs = 1
                        , totalTimeoutMicros = Nothing
                        , maxOracleExecutions = mBudget
                        , preflightMicros = totalElapsedMicros preflight
                        , preflightAttempts = 1
                        , preflightResetMicros = Just 0
                        , preflightOracleMicros = oracleElapsedMicros preflight
                        , initialStatements = Just initCount
                        }
                , dialect = wlDialect wl
                , oracleConfig = ()
                , preflightObservation = Just (detailedObservation preflight)
                , logger = nullLogger
                , initialSQL = wlInput wl
                , checkpoint = tmpDir </> (wlName wl ++ "_" ++ armName ++ ".sql")
                , action = \reporter logger pool -> case arm of
                    Pipeline cfg -> do
                        ReductionResult reduced ev <-
                            reduceSQLWithEvidence reporter cfg logger pool (wlInput wl)
                        pure (ReductionActionResult reduced ev)
                    AuditOnly -> pure (ReductionActionResult (wlInput wl) Nothing)
                    MonotoneQuickXplain -> do
                        let cut = cutTo (wlInput wl) initial
                            accepts kept = do
                                let bytes = cut kept
                                reportCandidateCount pool bytes (length kept)
                                (== OracleAccepted) <$> poolOracle pool bytes
                        kept <- quickXplain accepts initial
                        pure (ReductionActionResult (cut kept) Nothing)
                    ExactSearch explain -> do
                        (reduced, exact) <-
                            searchExactAcceptedStatements (Just exactNodeBudget) pool (wlInput wl) initial explain
                        writeIORef exactRun (Just (reduced, exact))
                        evidence <-
                            if exactStatus exact == ExactOptimal
                                then do
                                    (_, reparsed) <- parseStatementsFast (poolMetricsStore pool) (wlDialect wl) reduced
                                    pure (exactStatementAuditEvidence (wlInput wl) initial reduced (map unitStatement reparsed) exact)
                                else pure Nothing
                        pure (ReductionActionResult reduced evidence)
                , collectCurve = True
                }
    res <- runEvaluationRequestWithObserver 5000000 observe req
    final <- parseUnitsFor wl res.sql
    oneMinimal <- verifyOneMinimal oracle res.sql final
    exactResult <- readIORef exactRun
    accounted <- readIORef stageCalls
    let m = res.metrics
        initBytes = BS.length (wlInput wl)
        -- With one worker each retired cache miss is one physical search execution.
        -- The curve starts with preflight and ends before final validation.
        curve = snd (mapAccumL countPhysical 1 m.curve)
        countPhysical previous point =
            let calls = if point.cacheHit then previous else previous + 1
             in (calls, point {callIndex = calls})
        bestAt cap =
            foldl'
                min
                initBytes
                [ p.candidateBytes
                | p <- curve
                , p.accepted
                , p.callIndex <= cap
                ]
        firstShrink = find (\p -> p.accepted && p.candidateBytes < initBytes) curve
        unattributed = m.databaseObservations - sum accounted
        callsByStage
            | unattributed == 0 = accounted
            | otherwise = Map.insert "unattributed" unattributed accounted
    pure
        RunMetrics
            { rmArm = armName
            , rmWorkload = wlName wl
            , rmCategory = wlCategory wl
            , rmDialect = T.unpack (dialectName (wlDialect wl))
            , rmStatus = show m.runStatus
            , rmInitialBytes = initBytes
            , rmInitialStmts = initCount
            , rmFinalBytes = BS.length res.sql
            , rmFinalStmts = length final
            , rmPhysicalCalls = 1 + m.databaseObservations + m.validationDatabaseObservations
            , rmSearchCalls = m.databaseObservations
            , rmCallsByStage = callsByStage
            , rmCallsToFirstShrink = (.callIndex) <$> firstShrink
            , rmBest16 = bestAt 16
            , rmBest32 = bestAt 32
            , rmBest64 = bestAt 64
            , rmBest128 = bestAt 128
            , rmAuditCompleted = m.auditCompleted
            , rmValidationPassed = m.validationPassed
            , rmOneMinimalVerified = oneMinimal
            , rmMinimalityClaim = T.unpack (minimalityClaimName m.minimalityClaim)
            , rmTotalSeconds = m.totalSeconds
            , rmCurve = curve
            , rmExactSearch = fmap (exactSummary res.sql m.validationPassed m.auditSkipped) exactResult
            }

exactSummary :: ByteString -> Bool -> Bool -> (ByteString, ExactSearchResult) -> Value
exactSummary final validationPassed auditReused (sql, stats) =
    object
        [ "status" .= show (exactStatus stats)
        , "fixed_domain_optimum_verified"
            .= (exactStatus stats == ExactOptimal && validationPassed && sql == final)
        , "audit_reused_optimality" .= auditReused
        , "probes" .= exactProbes stats
        , "optimizer_nodes" .= exactSolverNodes stats
        , "optimizer_seconds" .= (fromIntegral (exactSolverNanos stats) / 1.0e9 :: Double)
        , "certificate_widths" .= exactCertificateWidths stats
        , "exact_fallback_rejections" .= exactFallbackRejections stats
        ]

parseUnitsFor :: SearchWorkload -> ByteString -> IO [Statement]
parseUnitsFor wl sql =
    parseSQL (defaultParseOptions (wlDialect wl)) sql >>= \case
        Right parsed
            | all (isNothing . unitParseError) (parsedUnits parsed) ->
                pure (map unitStatement (parsedUnits parsed))
        _ -> die ("SQL parse failed on workload " ++ wlName wl)

cutTo :: ByteString -> [Statement] -> [Statement] -> ByteString
cutTo sql statements kept = cutRemovedStatementIds sql statements (Set.fromList (map stmtId kept))

verifyOneMinimal :: (ByteString -> IO OracleOutcome) -> ByteString -> [Statement] -> IO Bool
verifyOneMinimal oracle sql statements = do
    accepted <- oracle sql
    if accepted == OracleAccepted then go [] statements else pure False
    where
        go _ [] = pure True
        go before (stmt : after) = do
            outcome <- oracle (cutTo sql statements (before ++ after))
            if outcome == OracleRejected then go (stmt : before) after else pure False

-- Mirrors qxCore in Proofs/QueryBounds.lean. Each recursive call has a rejected
-- background and a known accepted union of the background and candidates.
quickXplain :: ([Statement] -> IO Bool) -> [Statement] -> IO [Statement]
quickXplain accepts initial = do
    emptyAccepted <- accepts []
    if emptyAccepted then pure [] else explain [] initial
    where
        explain _ [] = pure []
        explain _ units@[_] = pure units
        explain background units = do
            let (left, right) = splitAt (length units `div` 2) units
            leftAccepted <- accepts (background ++ left)
            if leftAccepted
                then explain background left
                else do
                    neededRight <- explain (background ++ left) right
                    rightAccepted <- accepts (background ++ neededRight)
                    if rightAccepted
                        then pure neededRight
                        else (++ neededRight) <$> explain (background ++ neededRight) left

-- ---------------------------------------------------------------------------
-- Workloads
-- ---------------------------------------------------------------------------

buildWorkloads :: IO [SearchWorkload]
buildWorkloads = do
    let s64 = select64SQL 64
    pg27 <- BS.readFile "benchmarks/real_fuzz_corpus/pg_stack_overflow_27stmts.sql"
    pgMcv <- BS.readFile "benchmarks/real_fuzz_corpus/pg_fuzzer_mcv_clauses.sql"
    mysql99 <- BS.readFile "benchmarks/real_fuzz_corpus/mysql_squirrel_bug99421.sql"
    maria27 <-
        BS.readFile "benchmarks/real_fuzz_corpus/mariadb_mdev27238_optimizer_trace_json_assert.sql"
    duckFk <- BS.readFile "benchmarks/real_fuzz_corpus/duckdb_info_schema_fk_bind_column.sql"
    chMv <- BS.readFile "benchmarks/real_fuzz_corpus/clickhouse_mv_loop_table_func_segv.sql"
    sqliteFts <- BS.readFile "benchmarks/real_fuzz_corpus/sqlite_fuzz_fts5_savepoint.sql"
    cte01 <- BS.readFile "benchmarks/corpus/01_cte_recursive_analytics.sql"
    tx02 <- BS.readFile "benchmarks/corpus/02_transaction_savepoint_churn.sql"

    cte01Ext <- nativeWorkload "sqlite-db-01-cte-padded" (padNoise SQLite cte01 24)
    tx02Ext <- nativeWorkload "sqlite-db-02-tx" tx02
    fkWrappersExt <- nativeWorkload "sqlite-db-noncontig-fk" noncontigFkSql
    nativeCorpus <-
        traverse
            ( \name -> BS.readFile ("benchmarks/corpus/" ++ name ++ ".sql") >>= nativeWorkload ("sqlite-db-" ++ name)
            )
            ["04_multitable_diamond_dag", "05_upsert_conflict", "06_views_and_aggregates"]
    nativeCertificate <- nativeCertificateWorkload

    pure $
        [ selectContract "select64-all-required" 64 [1 .. 64] []
        , selectContract "select64-sparse-4" 64 [4, 21, 39, 58] []
        , selectContract "select64-sparse4-pair" 64 [4, 21, 39, 58] [(10, 50)]
        , selectContract "select64-even-32" 64 [2, 4 .. 64] []
        , blackBox
            "select64-blocks-4x2"
            "select64"
            SQLite
            s64
            ( \bs ->
                let okReq = all ((`BS.isInfixOf` bs) . selectTok) [1, 16, 32, 64]
                    pairs = [(3, 41), (11, 49), (19, 55), (27, 61)]
                    okPairs = all (\(a, b) -> (selectTok a `BS.isInfixOf` bs) == (selectTok b `BS.isInfixOf` bs)) pairs
                 in parseCheck SQLite bs (okReq && okPairs)
            )
        , blackBox
            "select64-nonmonotone"
            "select64"
            SQLite
            s64
            ( \bs ->
                let okReq = all ((`BS.isInfixOf` bs) . selectTok) [2, 20, 40]
                    p05 = selectTok 5 `BS.isInfixOf` bs
                    p10 = selectTok 10 `BS.isInfixOf` bs
                    p30 = selectTok 30 `BS.isInfixOf` bs
                    p31 = selectTok 31 `BS.isInfixOf` bs
                    okNonmono = (not p10 || p05) && (p05 == p10) && (p30 || p31)
                 in parseCheck SQLite bs (okReq && okNonmono)
            )
        , blackBox
            "pg-stack-overflow-27"
            "dialect-ext"
            PostgreSQL
            pg27
            ( \bs ->
                let ok =
                        "CREATE TABLE t0" `BS.isInfixOf` bs
                            && "CREATE STATISTICS s5" `BS.isInfixOf` bs
                            && countSubstr "ANALYZE" bs >= 3
                 in parseCheck PostgreSQL bs ok
            )
        , blackBox
            "pg-mcv-padded"
            "dialect-ext"
            PostgreSQL
            (padNoise PostgreSQL pgMcv 20)
            (requireTokens PostgreSQL ["CREATE TABLE t0", "CREATE STATISTICS", "ANALYZE", "t0.c2"])
        , blackBox
            "mysql-99421-padded"
            "dialect-ext"
            MySQL
            (padNoise MySQL mysql99 20)
            (requireTokens MySQL ["CREATE TABLE v0", "UPDATE v0", "CREATE INDEX v2"])
        , blackBox
            "mariadb-mdev27238-padded"
            "dialect-ext"
            MariaDB
            (padNoise MariaDB maria27 20)
            (requireTokens MariaDB ["optimizer_trace=1", "CREATE TABLE t", "SELECT a FROM t"])
        , blackBox
            "duckdb-fk-padded"
            "dialect-ext"
            DuckDB
            (padNoise DuckDB duckFk 20)
            ( requireTokens
                DuckDB
                ["CREATE TABLE students", "CREATE TABLE exams", "referential_constraints", "STRING_AGG"]
            )
        , blackBox
            "clickhouse-mv-loop-padded"
            "dialect-ext"
            ClickHouse
            (padNoise ClickHouse chMv 20)
            ( requireTokens
                ClickHouse
                ["CREATE TABLE src", "CREATE TABLE dst", "mv_loop_join", "loop(currentDatabase()"]
            )
        , blackBox
            "sqlite-fts5-padded"
            "dialect-ext"
            SQLite
            (padNoise SQLite sqliteFts 20)
            (requireTokens SQLite ["fts4", "automerge=1", "DROP TABLE vt1"])
        , cte01Ext
        , tx02Ext
        , fkWrappersExt
        , withVerdictControl (selectContract "select8-sparse2-pairs" 8 [2, 6] [(1, 8), (2, 5)])
        , nativeCertificate
        ]
            ++ nativeCorpus

blackBox ::
    String -> String -> SQLDialect -> ByteString -> (ByteString -> IO OracleOutcome) -> SearchWorkload
blackBox name category dialect sql oracle = SearchWorkload name category dialect sql oracle False []

-- The domain consists only of source-order subsets of distinct literal SELECTs.
-- Each required token survives exactly when its corresponding statement is kept.
selectContract :: String -> Int -> [Int] -> [(Int, Int)] -> SearchWorkload
selectContract name count required pairs =
    SearchWorkload
        name
        ("select" ++ show count)
        SQLite
        (select64SQL count)
        oracle
        (null pairs)
        [("exact-certified", ExactSearch explain)]
    where
        oracle sql =
            let present i = selectTok i `BS.isInfixOf` sql
                requiredPresent = all present required
             in if null pairs
                    then pure (if requiredPresent then OracleAccepted else OracleRejected)
                    else parseCheck SQLite sql (requiredPresent && all (\(a, b) -> present a == present b) pairs)
        explain kept
            | Just sid <- find (`IntSet.notMember` kept) required =
                Just (RejectionCertificate IntSet.empty (IntSet.singleton sid))
            | otherwise =
                listToMaybe
                    [ RejectionCertificate (IntSet.singleton keptId) (IntSet.singleton deletedId)
                    | (a, b) <- pairs
                    , (keptId, deletedId) <- [(a, b), (b, a)]
                    , IntSet.member keptId kept
                    , IntSet.notMember deletedId kept
                    ]

withVerdictControl :: SearchWorkload -> SearchWorkload
withVerdictControl wl = wl {wlExactArms = wlExactArms wl ++ [("exact-verdicts", ExactSearch (const Nothing))]}

nativeCertificateWorkload :: IO SearchWorkload
nativeCertificateWorkload = do
    let sql =
            "CREATE TABLE t(v INT);\nINSERT INTO t VALUES (1);\nINSERT INTO t VALUES (2);\n"
                <> "SELECT sum(v) AS total FROM t;\nCREATE TABLE unused(v INT);\n"
    parsed <- parseSQL (defaultParseOptions SQLite) sql >>= either (die . show) pure
    contract <- generateSqliteContractTimeout 2000000 sql >>= either (die . T.unpack) pure
    let explain = missingDefinitionCertificate (parsedUnits parsed)
        wl = blackBox "sqlite-missing-definition" "native-ext" SQLite sql (sqliteContractOracle contract)
    pure (withVerdictControl wl {wlExactArms = [("exact-certified", ExactSearch explain)]})

nativeWorkload :: String -> ByteString -> IO SearchWorkload
nativeWorkload name sql = do
    contract <- generateSqliteContract sql >>= either (die . T.unpack) pure
    pure (blackBox name "native-ext" SQLite sql (sqliteContractOracle contract))

selectTok :: Int -> ByteString
selectTok n = BSC.pack (printf "SELECT %02d;" n)

select64SQL :: Int -> ByteString
select64SQL n = BSC.pack (unlines [printf "SELECT %02d;" i | i <- [1 .. n]])

parseCheck :: SQLDialect -> ByteString -> Bool -> IO OracleOutcome
parseCheck _ _ False = pure OracleRejected
parseCheck dialect bs True =
    parseSQL (defaultParseOptions dialect) bs >>= \case
        Right parsed
            | let units = parsedUnits parsed
            , not (null units)
            , all (isNothing . unitParseError) units ->
                pure OracleAccepted
        _ -> pure OracleRejected

requireTokens :: SQLDialect -> [ByteString] -> ByteString -> IO OracleOutcome
requireTokens dialect toks bs = parseCheck dialect bs (all (`BS.isInfixOf` bs) toks)

countSubstr :: ByteString -> ByteString -> Int
countSubstr needle = go 0
    where
        go !acc hay
            | BS.null hay = acc
            | otherwise =
                let (_, rest) = BS.breakSubstring needle hay
                 in if BS.null rest
                        then acc
                        else go (acc + 1) (BS.drop (BS.length needle) rest)

padNoise :: SQLDialect -> ByteString -> Int -> ByteString
padNoise dialect core n =
    let prefix = unlines [noiseStmt i | i <- [1 .. n `div` 2]]
        suffix = unlines [noiseStmt i | i <- [n `div` 2 + 1 .. n]]
     in BSC.pack prefix <> "\n" <> core <> "\n" <> BSC.pack suffix
    where
        noiseStmt i = case dialect of
            ClickHouse ->
                "CREATE TABLE noise_tbl_"
                    ++ show i
                    ++ " (x Int32) ENGINE = MergeTree ORDER BY x;\n"
                    ++ "INSERT INTO noise_tbl_"
                    ++ show i
                    ++ " VALUES ("
                    ++ show i
                    ++ ");"
            _ ->
                "CREATE TABLE noise_tbl_"
                    ++ show i
                    ++ " (x INT);\n"
                    ++ "INSERT INTO noise_tbl_"
                    ++ show i
                    ++ " VALUES ("
                    ++ show i
                    ++ ");"

noncontigFkSql :: ByteString
noncontigFkSql =
    BSC.pack $
        unlines $
            [ "CREATE TABLE p(id INT PRIMARY KEY);"
            , "CREATE TABLE c(pid INT REFERENCES p(id) ON DELETE CASCADE);"
            ]
                ++ concatMap
                    ( \i ->
                        [ "BEGIN;"
                        , "INSERT INTO p VALUES (" ++ show (2 * i - 1) ++ "), (" ++ show (2 * i) ++ ");"
                        , "INSERT INTO c VALUES (" ++ show (2 * i - 1) ++ "), (" ++ show (2 * i) ++ ");"
                        , "COMMIT;"
                        ]
                    )
                    [1 .. 6 :: Int]
                ++ [ "PRAGMA foreign_keys = ON;"
                   , "DELETE FROM p WHERE id = 1;"
                   , "SELECT count(*) AS answer FROM c;"
                   , "CREATE TABLE tail(x INT);"
                   ]

-- ---------------------------------------------------------------------------
-- Reporting
-- ---------------------------------------------------------------------------

printSummaryTable :: [(SearchWorkload, [RunMetrics])] -> IO ()
printSummaryTable grouped = do
    putStrLn ""
    putStrLn $
        printf
            "%-26s %-16s %6s %7s %7s %7s %7s %6s %5s %5s"
            ("workload" :: String)
            ("arm" :: String)
            ("calls" :: String)
            ("fin_B" :: String)
            ("fin_S" :: String)
            ("B@32" :: String)
            ("B@64" :: String)
            ("match" :: String)
            ("aud" :: String)
            ("1min" :: String)
    putStrLn (replicate 100 '-')
    mapM_ printGroup grouped
    where
        printGroup (_, runs) = do
            let targetBytes = case runs of
                    r : _ -> rmFinalBytes r
                    [] -> 0
            mapM_ (printRow targetBytes) runs
            putStrLn (replicate 100 '-')
        printRow targetBytes r =
            let mMatch =
                    if rmInitialBytes r <= targetBytes
                        then "1"
                        else case [p.callIndex | p <- rmCurve r, p.accepted, p.candidateBytes <= targetBytes] of
                            (c : _) -> show c
                            [] -> "-"
             in putStrLn $
                    printf
                        "%-26s %-16s %6d %7d %7d %7d %7d %6s %5s %5s"
                        (take 26 (rmWorkload r))
                        (take 16 (rmArm r))
                        (rmPhysicalCalls r)
                        (rmFinalBytes r)
                        (rmFinalStmts r)
                        (rmBest32 r)
                        (rmBest64 r)
                        mMatch
                        (if rmAuditCompleted r then "yes" else "no" :: String)
                        (if rmOneMinimalVerified r then "yes" else "no" :: String)
