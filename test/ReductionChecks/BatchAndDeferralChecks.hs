module ReductionChecks.BatchAndDeferralChecks (checks) where

import Control.Exception (try)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Occam.Anonymize (
    AnonymizeBundle (..),
    AnonymizeKind (..),
    AnonymizeStats (..),
    SpanReplacement (..),
    anonymizeSQL,
    applySpanReplacements,
    planAnonymizePhase,
 )
import Occam.Core (
    OracleInconclusiveError,
    OracleOutcome (..),
 )
import Occam.Facts (
    ParserEdit (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.Span (ByteSpan (..))
import Occam.Logger (nullLogger)
import Occam.Oracle.DuckDB (
    duckdbContractOracleTimeout,
    generateDuckDBContractWithTrace,
    isDuckDBAvailable,
 )
import Occam.Oracle.Sqlite (
    generateSqliteContract,
    sqliteContractOracle,
 )
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    defaultParseOptions,
    parseSQL,
 )
import Occam.Reducer (
    LiteralDeferralMode (..),
    ReductionConfig (..),
    ReductionResult (..),
    ReductionStage (..),
    StageEvent (..),
    defaultReductionConfigFor,
    reduceSQLWithConfig,
    reduceSQLWithResultTrace,
 )
import ReductionChecks.Support (outcomePool, syntaxOnly)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

checks :: [TestTree]
checks =
    [ testCase
        "Distributed cross-statement literal batching cuts calls and preserves output across SQLite and DuckDB"
        $ do
            let mkScript colType n =
                    BSC.pack $
                        unlines $
                            ("CREATE TABLE t (a INT, x " ++ colType ++ ");")
                                : [ "INSERT INTO t VALUES ("
                                        ++ show i
                                        ++ ", 'payload_"
                                        ++ show (1000 + i)
                                        ++ "');"
                                  | i <- [1 .. n :: Int]
                                  ]
                                ++ ["SELECT count(*) AS n FROM t;"]
                sqliteSql = mkScript "TEXT" 36
            sqliteContract <- either (assertFailure . show) pure =<< generateSqliteContract sqliteSql
            let runSqlite cfg = do
                    inSyntaxRef <- newIORef False
                    syntaxCallsRef <- newIORef (0 :: Int)
                    let report (StageStarted StageIntraStatementRewrites) = writeIORef inSyntaxRef True
                        report (StageFinished StageIntraStatementRewrites _ _ _) = writeIORef inSyntaxRef False
                        report _ = pure ()
                    pool <- outcomePool $ \cand -> do
                        inSyn <- readIORef inSyntaxRef
                        when inSyn (modifyIORef' syntaxCallsRef (+ 1))
                        sqliteContractOracle sqliteContract cand
                    ReductionResult out _ <-
                        reduceSQLWithResultTrace (const (pure Nothing)) report cfg nullLogger pool sqliteSql
                    calls <- readIORef syntaxCallsRef
                    pure (out, calls)
                baseCfg =
                    (defaultReductionConfigFor SQLite)
                        { reductionSlicing = False
                        , reductionClosure = False
                        , reductionUnrestricted = False
                        , reductionIntraStatement = True
                        , reductionDistributedLiteralBatches = False
                        , reductionDeferLiteralVariants = DeferLiteralsOff
                        }
                distCfg = baseCfg {reductionDistributedLiteralBatches = True}
            (outOff, callsOff) <- runSqlite baseCfg
            (outDist, callsDist) <- runSqlite distCfg
            (outAstBatch, callsAstBatch) <- runSqlite distCfg {reductionAstBatching = True}
            assertEqual "distributed batching matches single-edit SQLite output" outOff outDist
            assertEqual "--ast-batching matches single-edit SQLite output" outOff outAstBatch
            assertBool
                ( "distributed batching cuts SQLite syntax calls sharply ("
                    ++ show callsDist
                    ++ " vs "
                    ++ show callsOff
                    ++ ")"
                )
                (callsDist * 4 < callsOff)
            assertBool
                ( "--ast-batching keeps cross-statement speedup ("
                    ++ show callsAstBatch
                    ++ " vs "
                    ++ show callsOff
                    ++ ")"
                )
                (callsAstBatch * 4 < callsOff)
            hasDuck <- isDuckDBAvailable
            when hasDuck $ do
                let duckSql = mkScript "VARCHAR" 32
                    duckTimeoutMicros = 2000000
                (duckContract, _) <-
                    either (assertFailure . show) pure
                        =<< generateDuckDBContractWithTrace duckTimeoutMicros duckSql
                let runDuck cfg = do
                        inSyntaxRef <- newIORef False
                        syntaxCallsRef <- newIORef (0 :: Int)
                        let report (StageStarted StageIntraStatementRewrites) = writeIORef inSyntaxRef True
                            report (StageFinished StageIntraStatementRewrites _ _ _) = writeIORef inSyntaxRef False
                            report _ = pure ()
                        pool <- outcomePool $ \cand -> do
                            inSyn <- readIORef inSyntaxRef
                            when inSyn (modifyIORef' syntaxCallsRef (+ 1))
                            duckdbContractOracleTimeout duckTimeoutMicros duckContract cand
                        ReductionResult out _ <-
                            reduceSQLWithResultTrace (const (pure Nothing)) report cfg nullLogger pool duckSql
                        calls <- readIORef syntaxCallsRef
                        pure (out, calls)
                    duckBase = baseCfg {reductionDialect = DuckDB}
                    duckDist = distCfg {reductionDialect = DuckDB}
                (duckOff, duckCallsOff) <- runDuck duckBase
                (duckOn, duckCallsOn) <- runDuck duckDist
                assertEqual "distributed batching matches single-edit DuckDB output" duckOff duckOn
                assertBool
                    ( "distributed batching cuts DuckDB syntax calls sharply ("
                        ++ show duckCallsOn
                        ++ " vs "
                        ++ show duckCallsOff
                        ++ ")"
                    )
                    (duckCallsOn * 4 < duckCallsOff)
    , testCase "Distributed literals group interleaved writes and still try mixed targets after a stall" $ do
        let definitions = "CREATE TABLE a(x INT);\nCREATE TABLE b(x INT);\n"
            a1 = "INSERT INTO a VALUES (1111);\n"
            b1 = "INSERT INTO b VALUES (2222);\n"
            a2 = "INSERT INTO a VALUES (3333);\n"
            b2 = "INSERT INTO b VALUES (4444);\n"
            aZero = "INSERT INTO a VALUES (0);\n"
            bZero = "INSERT INTO b VALUES (0);\n"
            fixtures =
                [
                    ( "interleaved writes to one target shrink together"
                    , definitions <> a1 <> b1 <> a2 <> b2
                    , definitions <> aZero <> b1 <> aZero <> b2
                    )
                ,
                    ( "mixed targets remain eligible after the single edits fail"
                    , definitions <> a1 <> b1
                    , definitions <> aZero <> bZero
                    )
                ]
        forM_ fixtures $ \(label, sql, expected) -> do
            pool <- outcomePool $ \candidate ->
                pure (if candidate == sql || candidate == expected then OracleAccepted else OracleRejected)
            assertEqual label expected =<< syntaxOnly SQLite pool sql
    , testCase "Aggressive expressions run after ordinary literal edits stall" $ do
        let sql = "SELECT 12345 + 7;"
            literal = "SELECT 0 + 7;"
            aggressive = "SELECT 1;"
        seen <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' seen (candidate :)
            pure (if candidate `elem` [sql, literal, aggressive] then OracleAccepted else OracleRejected)
        assertEqual "the deferred expression remains eligible" aggressive =<< syntaxOnly SQLite pool sql
        candidates <- reverse <$> readIORef seen
        assertEqual
            "the literal advances the checkpoint before the aggressive replacement"
            [literal]
            (take 1 (filter (`elem` [literal, aggressive]) candidates))
    , testCase
        "Distributed literal batching handles typed, nonzero, head-required, and multi-column scripts"
        $ do
            let typedSql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (a INT, x);"
                                : "INSERT INTO t VALUES (0, 0);"
                                : [ "INSERT INTO t VALUES ("
                                        ++ show i
                                        ++ ", 'payload_"
                                        ++ show (1000 + i)
                                        ++ "');"
                                  | i <- [1 .. 32 :: Int]
                                  ]
                                ++ ["SELECT count(*) AS n, sum(typeof(x) = 'text') AS ok FROM t;"]
                nonzeroSql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (x INT);"
                                : "INSERT INTO t VALUES (0);"
                                : replicate 32 "INSERT INTO t VALUES (1000);"
                                ++ ["SELECT count(*) AS n, sum(CASE WHEN x > 0 THEN 1 ELSE 0 END) AS ok FROM t;"]
                first16Sql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (a INT, x TEXT);"
                                : [ "INSERT INTO t VALUES ("
                                        ++ show i
                                        ++ ", 'payload_"
                                        ++ show (1000 + i)
                                        ++ "');"
                                  | i <- [1 .. 40 :: Int]
                                  ]
                                ++ ["SELECT count(*) AS n, sum(CASE WHEN a <= 16 THEN length(x) ELSE 0 END) AS s FROM t;"]
                multiColSql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (a INT, x TEXT);"
                                : [ "INSERT INTO t VALUES ("
                                        ++ show i
                                        ++ ", 'payload_"
                                        ++ show (1000 + i)
                                        ++ "');"
                                  | i <- [1 .. 36 :: Int]
                                  ]
                                ++ ["SELECT sum(a) AS s FROM t;"]
                cases =
                    [ ("typed", typedSql)
                    , ("nonzero", nonzeroSql)
                    , ("first16", first16Sql)
                    , ("multi-col", multiColSql)
                    ]
            forM_ cases $ \(label, sql) -> do
                contract <- either (assertFailure . show) pure =<< generateSqliteContract sql
                let runDist distOn = do
                        callsRef <- newIORef (0 :: Int)
                        pool <- outcomePool $ \cand -> do
                            modifyIORef' callsRef (+ 1)
                            sqliteContractOracle contract cand
                        let cfg =
                                (defaultReductionConfigFor SQLite)
                                    { reductionSlicing = False
                                    , reductionClosure = False
                                    , reductionUnrestricted = False
                                    , reductionIntraStatement = True
                                    , reductionDistributedLiteralBatches = distOn
                                    , reductionDeferLiteralVariants = DeferLiteralsZeroOne
                                    }
                        out <- reduceSQLWithConfig cfg nullLogger pool sql
                        calls <- readIORef callsRef
                        pure (out, calls)
                (outOff, callsOff) <- runDist False
                (outOn, callsOn) <- runDist True
                if label == "first16"
                    then
                        assertEqual
                            (label ++ " distributed output matches single-edit minimum size")
                            (BS.length outOff)
                            (BS.length outOn)
                    else assertEqual (label ++ " distributed output matches singles") outOff outOn
                verdict <- sqliteContractOracle contract outOn
                assertEqual (label ++ " output preserves SQLite contract") OracleAccepted verdict
                when (label `elem` ["typed", "nonzero"]) $
                    assertBool
                        (label ++ " distributed batching cuts calls (" ++ show callsOn ++ " vs " ++ show callsOff ++ ")")
                        (callsOn < callsOff)
    , testCase
        "Incremental distributed literal batch refresh shrinks across dialects"
        $ do
            let sql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (a INT, x);"
                                : [ "INSERT INTO t VALUES ("
                                        ++ show i
                                        ++ ", 'payload_"
                                        ++ show (1000 + i)
                                        ++ "');"
                                  | i <- [1 .. 36 :: Int]
                                  ]
                                ++ ["SELECT sum(a) FROM t;"]
                keepKeys = [BSC.pack ("VALUES (" ++ show i ++ ",") | i <- [1 .. 16 :: Int]]
                accepted cand =
                    BSC.isInfixOf "CREATE TABLE t" cand
                        && BSC.isInfixOf "SELECT sum(a)" cand
                        && all (`BSC.isInfixOf` cand) keepKeys
                        && length (filter (BSC.isPrefixOf "INSERT INTO t VALUES") (BSC.lines cand)) == 36
            forM_ [SQLite, PostgreSQL, MySQL, DuckDB] $ \dialect ->
                forM_ [False, True] $ \astBatching -> do
                    let run = do
                            traceRef <- newIORef ([] :: [ByteString])
                            pool <- outcomePool $ \cand -> do
                                modifyIORef' traceRef (cand :)
                                pure (if accepted cand then OracleAccepted else OracleRejected)
                            let cfg =
                                    (defaultReductionConfigFor dialect)
                                        { reductionSlicing = False
                                        , reductionClosure = False
                                        , reductionUnrestricted = False
                                        , reductionIntraStatement = True
                                        , reductionDistributedLiteralBatches = True
                                        , reductionAstBatching = astBatching
                                        , reductionDeferLiteralVariants = DeferLiteralsZeroOne
                                        }
                            reduced <- reduceSQLWithConfig cfg nullLogger pool sql
                            trace <- reverse <$> readIORef traceRef
                            pure (reduced, trace)
                    (reduced, _) <- run
                    assertBool
                        (show dialect ++ " astBatch=" ++ show astBatching ++ " shrinks SQL")
                        (BS.length reduced < BS.length sql)
                    assertBool
                        (show dialect ++ " astBatch=" ++ show astBatching ++ " preserves the accepted endpoint")
                        (accepted reduced)
    , testCase
        "Literal boundary and deferred follow-up edits shrink across dialects"
        $ do
            let sql =
                    BSC.unlines
                        [ "SELECT'payload_tight'FROM t;"
                        , "SELECT DATE '2020-01-01', 'alpha_one', 12345, 'beta_two';"
                        ]
                accepted cand =
                    BSC.isInfixOf "FROM t;" cand
                        && BSC.isInfixOf "SELECT DATE " cand
                        && (BSC.isInfixOf "'alpha_one'" cand || BSC.isInfixOf "'0'" cand)
                        && (BSC.isInfixOf "12345" cand || BSC.isInfixOf "NULL" cand)
                        && length (BSC.lines cand) == 2
            forM_ [SQLite, PostgreSQL, MySQL, DuckDB] $ \dialect -> do
                let run = do
                        traceRef <- newIORef ([] :: [ByteString])
                        pool <- outcomePool $ \cand -> do
                            modifyIORef' traceRef (cand :)
                            pure (if accepted cand then OracleAccepted else OracleRejected)
                        let cfg =
                                (defaultReductionConfigFor dialect)
                                    { reductionSlicing = False
                                    , reductionClosure = False
                                    , reductionUnrestricted = False
                                    , reductionIntraStatement = True
                                    , reductionDeferLiteralVariants = DeferLiteralsZeroOne
                                    }
                        reduced <- reduceSQLWithConfig cfg nullLogger pool sql
                        trace <- reverse <$> readIORef traceRef
                        pure (reduced, trace)
                (reduced, _) <- run
                assertBool
                    (show dialect ++ " shrinks boundary/deferred literals")
                    (BS.length reduced < BS.length sql)
                assertBool (show dialect ++ " reaches deferred '0'") (BSC.isInfixOf "'0'" reduced)
                assertBool (show dialect ++ " reaches deferred NULL") (BSC.isInfixOf "NULL" reduced)
                assertBool (show dialect ++ " preserves the accepted endpoint") (accepted reduced)
    , testCase "Deferred literal variants test primary replacements first and preserve interacting edits" $ do
        let multiCycleSql =
                "CREATE TABLE t (a INT, b INT, tag TEXT); INSERT INTO t VALUES (100, 200, 'Acme Corp'), (300, 400, 'Beta LLC'); SELECT a, tag FROM t WHERE a >= 100 AND b > 0 ORDER BY a LIMIT 2;"
            nonzeroSql =
                "CREATE TABLE t (a INT, b INT); INSERT INTO t VALUES (100, 200), (300, 400); SELECT count(*) AS n FROM t WHERE a > 0 AND b > 0;"
            quote0Sql =
                "CREATE TABLE t (x TEXT); INSERT INTO t VALUES ('payload_alpha'), ('payload_beta'); SELECT count(*) AS n FROM t WHERE x <> '' AND typeof(x) = 'text';"
            unlockSql =
                "CREATE TABLE t (a INT, x TEXT); INSERT INTO t VALUES (100, 'payload_alpha'); SELECT count(*) AS n FROM t WHERE (x = '0' OR x = 'payload_alpha') AND a > 0;"
            runSqlite sql deferMode = do
                contract <- either (assertFailure . show) pure =<< generateSqliteContract sql
                inSyntaxRef <- newIORef False
                traceRef <- newIORef ([] :: [ByteString])
                let report (StageStarted StageIntraStatementRewrites) = writeIORef inSyntaxRef True
                    report (StageFinished StageIntraStatementRewrites _ _ _) = writeIORef inSyntaxRef False
                    report _ = pure ()
                pool <- outcomePool $ \cand -> do
                    inSyn <- readIORef inSyntaxRef
                    when inSyn (modifyIORef' traceRef (cand :))
                    sqliteContractOracle contract cand
                let cfg =
                        (defaultReductionConfigFor SQLite)
                            { reductionSlicing = False
                            , reductionClosure = False
                            , reductionUnrestricted = False
                            , reductionIntraStatement = True
                            , reductionDistributedLiteralBatches = False
                            , reductionDeferLiteralVariants = deferMode
                            }
                ReductionResult out _ <-
                    reduceSQLWithResultTrace (const (pure Nothing)) report cfg nullLogger pool sql
                trace <- reverse <$> readIORef traceRef
                verdict <- sqliteContractOracle contract out
                assertEqual "output satisfies SQLite contract" OracleAccepted verdict
                pure (out, trace)
        (mcOff, mcTraceOff) <- runSqlite multiCycleSql DeferLiteralsOff
        (mcOn, mcTraceOn) <- runSqlite multiCycleSql DeferLiteralsZeroOne
        assertEqual "multi-cycle deferred literals match byte-for-byte" mcOff mcOn
        assertBool
            ( "deferred literal variants cut multi-cycle syntax calls ("
                ++ show (length mcTraceOn)
                ++ " vs "
                ++ show (length mcTraceOff)
                ++ ")"
            )
            (length mcTraceOn < length mcTraceOff)
        let firstPrimaryIdx = elemIndex True (map (BSC.isInfixOf "(0, 200") mcTraceOn)
            firstDeferredIdx = elemIndex True (map (BSC.isInfixOf "NULL") mcTraceOn)
        case (firstPrimaryIdx, firstDeferredIdx) of
            (Just pIdx, Just dIdx) ->
                assertBool "primary replacement is tested before deferred NULL" (pIdx < dIdx)
            (Just _, Nothing) -> pure ()
            _ -> assertFailure "expected primary replacement candidate in trace"
        forM_ [("nonzero", nonzeroSql), ("quote0", quote0Sql), ("unlock", unlockSql)] $ \(label, sql) -> do
            (outOff, _) <- runSqlite sql DeferLiteralsOff
            (outOn, _) <- runSqlite sql DeferLiteralsZeroOne
            assertEqual (label ++ " interacting deferred literal matches exhaustive output") outOff outOn
        (unlockOut, _) <- runSqlite unlockSql DeferLiteralsZeroOne
        assertBool
            "deferred '0' shrinks payload_alpha and collapses OR branch"
            (not (BSC.isInfixOf "payload_alpha" unlockOut))
    , testCase
        "Distributed literal batching defers low-yield empty-string edits under DeferLiteralsZeroOne"
        $ do
            let sql =
                    BSC.pack $
                        unlines $
                            "CREATE TABLE t (a INT, x);"
                                : replicate 32 "INSERT INTO t VALUES (1000, '');"
                                ++ ["SELECT count(*) AS n, group_concat(typeof(x)) AS ok FROM t;"]
                countMatches needle = go (0 :: Int)
                    where
                        go !acc bs =
                            case BSC.breakSubstring needle bs of
                                (_, rest)
                                    | BSC.null rest -> acc
                                    | otherwise -> go (acc + 1) (BSC.drop (BS.length needle) rest)
            contract <- either (assertFailure . show) pure =<< generateSqliteContract sql
            traceRef <- newIORef ([] :: [ByteString])
            pool <- outcomePool $ \cand -> do
                modifyIORef' traceRef (cand :)
                sqliteContractOracle contract cand
            let cfg =
                    (defaultReductionConfigFor SQLite)
                        { reductionSlicing = False
                        , reductionClosure = False
                        , reductionUnrestricted = False
                        , reductionIntraStatement = True
                        , reductionDistributedLiteralBatches = True
                        , reductionDeferLiteralVariants = DeferLiteralsZeroOne
                        }
            out <- reduceSQLWithConfig cfg nullLogger pool sql
            trace <- reverse <$> readIORef traceRef
            assertBool
                "never batches multiple low-yield '' -> 0 edits ahead of deferral"
                (not (any (\c -> countMatches "VALUES (0, 0)" c >= 2) trace))
            assertBool
                "reduces primary 1000 -> 0 while preserving ''"
                (BSC.isInfixOf "(0, '')" out && not (BSC.isInfixOf "1000" out))
            verdict <- sqliteContractOracle contract out
            assertEqual "output preserves SQLite contract" OracleAccepted verdict
    , testCase
        "Recursive predicate flag roundtrips through binary FFI and scopes only to recursive members"
        $ do
            let sql =
                    BSC.unlines
                        [ "WITH RECURSIVE"
                        , "  h(emp_id, manager_id) AS ("
                        , "    SELECT emp_id, manager_id FROM emp WHERE manager_id IS NULL"
                        , "    UNION ALL"
                        , "    SELECT e.emp_id, e.manager_id FROM emp e JOIN h ON e.manager_id = h.emp_id WHERE e.active = 1"
                        , "  ),"
                        , "  dept AS (SELECT emp_id FROM h WHERE emp_id > 0)"
                        , "SELECT * FROM dept WHERE emp_id > 0;"
                        ]
                opts = (defaultParseOptions SQLite) {parseSyntaxEdits = True}
            parsed <- either (assertFailure . show) pure =<< parseSQL opts sql
            let edits = concatMap (maybe [] factEdits . unitFacts) (parsedUnits parsed)
                snippet e = BS.take (parserEditEnd e - parserEditStart e) (BS.drop (parserEditStart e) sql)
                recEdits = filter parserEditRecursivePredicate edits
                nonRecEdits = filter (not . parserEditRecursivePredicate) edits
            assertBool
                "recursive member JOIN ON predicate has recursive_predicate=True"
                (any (\e -> "e.manager_id = h.emp_id" `BSC.isInfixOf` snippet e) recEdits)
            assertBool
                "recursive member WHERE predicate has recursive_predicate=True"
                (any (\e -> "e.active = 1" `BSC.isInfixOf` snippet e) recEdits)
            assertBool
                "remove-join is not flagged as recursive_predicate"
                (all (\e -> parserEditLabel e /= "remove-join") recEdits)
            assertBool
                "base member WHERE is not flagged as recursive_predicate"
                (not (any (\e -> "manager_id IS NULL" `BSC.isInfixOf` snippet e) recEdits))
            assertBool
                "downstream non-recursive CTE and outer WHERE are not flagged as recursive_predicate"
                (not (any (\e -> "emp_id > 0" `BSC.isInfixOf` snippet e) recEdits))
            assertBool
                "non-recursive edits exist alongside recursive ones"
                (any (\e -> "emp_id > 0" `BSC.isInfixOf` snippet e) nonRecEdits)
    , testCase
        "Deferred recursive predicates retire other edits first while preserving inconclusive timeout status"
        $ do
            let sql =
                    BSC.unlines
                        [ "WITH RECURSIVE h(emp_id, manager_id) AS ("
                        , "  SELECT emp_id, manager_id FROM emp WHERE manager_id IS NULL"
                        , "  UNION ALL"
                        , "  SELECT e.emp_id, e.manager_id FROM emp e JOIN h ON e.manager_id = h.emp_id WHERE e.active = 1"
                        , ")"
                        , "SELECT emp_id, 'long_department_label', 'long_employee_name' FROM h;"
                        ]
                runWith deferRec = do
                    bestRef <- newIORef sql
                    pool <- outcomePool $ \cand ->
                        if not (BSC.isInfixOf "e.manager_id = h.emp_id" cand)
                            && BSC.isInfixOf "JOIN h ON" cand
                            then pure OracleInconclusive
                            else
                                if BSC.isInfixOf "WITH RECURSIVE h" cand
                                    && BSC.isInfixOf "WHERE manager_id IS NULL" cand
                                    && BSC.isInfixOf "JOIN h ON e.manager_id = h.emp_id WHERE e.active = 1" cand
                                    && BSC.isInfixOf "FROM h;" cand
                                    then do
                                        prev <- readIORef bestRef
                                        when (BS.length cand < BS.length prev) (writeIORef bestRef cand)
                                        pure OracleAccepted
                                    else pure OracleRejected
                    let cfg =
                            (defaultReductionConfigFor SQLite)
                                { reductionSlicing = False
                                , reductionClosure = False
                                , reductionUnrestricted = False
                                , reductionIntraStatement = True
                                , reductionDeferRecursivePredicates = deferRec
                                }
                    res <-
                        try (reduceSQLWithConfig cfg nullLogger pool sql) ::
                            IO (Either OracleInconclusiveError ByteString)
                    best <- readIORef bestRef
                    pure (res, best)
            (resOff, bestOff) <- runWith False
            (resOn, bestOn) <- runWith True
            case resOff of
                Left _ -> pure ()
                Right _ -> assertFailure "expected OracleInconclusiveError when recursive deferral is off"
            case resOn of
                Left _ -> pure ()
                Right _ -> assertFailure "deferred recursive timeout must preserve OracleInconclusiveError"
            assertBool
                "deferred mode retires non-recursive string literals before recursive timeout"
                ( not (BSC.isInfixOf "long_department_label" bestOn)
                    && not (BSC.isInfixOf "long_employee_name" bestOn)
                )
            assertBool
                ( "deferred checkpoint is strictly smaller ("
                    ++ show (BS.length bestOn)
                    ++ " vs "
                    ++ show (BS.length bestOff)
                    ++ ")"
                )
                (BS.length bestOn < BS.length bestOff)
    , testCase "Deferred recursive predicates still simplify and complete on terminating recursive CTEs" $ do
        let sqliteSql =
                "CREATE TABLE edges (u INT, v INT, note TEXT); INSERT INTO edges VALUES (1, 2, 'alpha_edge'), (2, 3, 'beta_edge'); WITH RECURSIVE reach(n) AS (SELECT 1 UNION SELECT e.v FROM edges e JOIN reach r ON e.u = r.n AND e.v > 0) SELECT sum(n) AS answer FROM reach;"
        sqliteContract <- either (assertFailure . show) pure =<< generateSqliteContract sqliteSql
        let runSqlite deferRec = do
                pool <- outcomePool (sqliteContractOracle sqliteContract)
                let cfg =
                        (defaultReductionConfigFor SQLite)
                            { reductionIntraStatement = True
                            , reductionDeferRecursivePredicates = deferRec
                            }
                reduceSQLWithConfig cfg nullLogger pool sqliteSql
        sqliteOff <- runSqlite False
        sqliteOn <- runSqlite True
        assertEqual "SQLite terminating recursive CTE matches non-deferred output" sqliteOff sqliteOn
        assertBool
            "SQLite redundant recursive JOIN conjunct is removed"
            (not (BSC.isInfixOf "e.v > 0" sqliteOn))
        sqliteVerdict <- sqliteContractOracle sqliteContract sqliteOn
        assertEqual "SQLite output satisfies contract" OracleAccepted sqliteVerdict
        hasDuck <- isDuckDBAvailable
        when hasDuck $ do
            let duckSql =
                    "CREATE TABLE edges (u INT, v INT, note VARCHAR); INSERT INTO edges VALUES (1, 2, 'alpha_edge'), (2, 3, 'beta_edge'); WITH RECURSIVE reach(n) AS (SELECT 1 UNION SELECT e.v FROM edges e JOIN reach r ON e.u = r.n AND e.v > 0) SELECT sum(n) AS answer FROM reach;"
                duckTimeoutMicros = 2000000
            (duckContract, _) <-
                either (assertFailure . show) pure
                    =<< generateDuckDBContractWithTrace duckTimeoutMicros duckSql
            let runDuck deferRec = do
                    pool <- outcomePool (duckdbContractOracleTimeout duckTimeoutMicros duckContract)
                    let cfg =
                            (defaultReductionConfigFor DuckDB)
                                { reductionIntraStatement = True
                                , reductionDeferRecursivePredicates = deferRec
                                }
                    reduceSQLWithConfig cfg nullLogger pool duckSql
            duckOff <- runDuck False
            duckOn <- runDuck True
            assertEqual "DuckDB terminating recursive CTE matches non-deferred output" duckOff duckOn
            assertBool
                "DuckDB redundant recursive JOIN conjunct is removed"
                (not (BSC.isInfixOf "e.v > 0" duckOn))
            duckVerdict <- duckdbContractOracleTimeout duckTimeoutMicros duckContract duckOn
            assertEqual "DuckDB output satisfies contract" OracleAccepted duckVerdict
    , testCase "Bulk VALUES bisection restarts chunk search per statement in O(log n) calls" $ do
        let rows =
                BSC.intercalate "," [BSC.pack ("(" ++ show i ++ ")") | i <- [1 .. 256 :: Int]]
            sql =
                "CREATE TABLE t(x INT);\n"
                    <> "INSERT INTO t VALUES "
                    <> rows
                    <> ";\n"
                    <> "SELECT x FROM t WHERE x = 173;\n"
        contract <- either (assertFailure . show) pure =<< generateSqliteContract sql
        callsRef <- newIORef (0 :: Int)
        pool <- outcomePool $ \cand -> do
            modifyIORef' callsRef (+ 1)
            sqliteContractOracle contract cand
        let cfg =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionClosure = False
                    , reductionUnrestricted = False
                    , reductionIntraStatement = True
                    }
        reduced <- reduceSQLWithConfig cfg nullLogger pool sql
        calls <- readIORef callsRef
        assertEqual
            "256-row VALUES collapses to the single surviving row"
            "CREATE TABLE t(x INT);\nINSERT INTO t VALUES (173);\nSELECT x FROM t;\n"
            reduced
        assertBool
            ("logarithmic oracle calls on 256-row VALUES (got " ++ show calls ++ ")")
            (calls < 60)
        -- Multi-statement control: earlier irreducible list is not re-probed when later VALUES bisects.
        let twoStmtSql =
                "SELECT 1, 2, 3;\nINSERT INTO t VALUES " <> rows <> ";\n"
            acceptTwo cand =
                BSC.isInfixOf "SELECT 1, 2, 3;" cand && BSC.isInfixOf "(173)" cand
        twoCallsRef <- newIORef (0 :: Int)
        twoPool <- outcomePool $ \cand -> do
            modifyIORef' twoCallsRef (+ 1)
            pure (if acceptTwo cand then OracleAccepted else OracleRejected)
        twoReduced <- reduceSQLWithConfig cfg nullLogger twoPool twoStmtSql
        twoCalls <- readIORef twoCallsRef
        assertEqual
            "later VALUES bisects while earlier list stays intact"
            "SELECT 1, 2, 3;\nINSERT INTO t VALUES (173);\n"
            twoReduced
        assertBool
            ("two-statement VALUES bisection stays logarithmic (got " ++ show twoCalls ++ ")")
            (twoCalls < 50)
    , testCase
        "Deferred literal halving shrinks large numeric bounds and midpoint-straddling strings across dialects"
        $ do
            -- Large numeric bound requiring n >= 65 shrinks logarithmically across all 6 dialects.
            let numSql = "SELECT f(1, 1000000);"
                acceptNum prefix cand =
                    case BSC.readInt (BSC.dropWhile (\c -> c < '0' || c > '9') (snd (BSC.breakSubstring ", " cand))) of
                        Just (n, _) -> BSC.isInfixOf prefix cand && n >= 65
                        Nothing -> False
            forM_ [PostgreSQL, DuckDB, ClickHouse, MySQL, MariaDB, SQLite] \dialect -> do
                callsRef <- newIORef (0 :: Int)
                pool <- outcomePool $ \cand -> do
                    modifyIORef' callsRef (+ 1)
                    pure (if acceptNum "f(1, " cand then OracleAccepted else OracleRejected)
                let cfg =
                        (defaultReductionConfigFor dialect)
                            { reductionSlicing = False
                            , reductionClosure = False
                            , reductionUnrestricted = False
                            , reductionIntraStatement = True
                            }
                reduced <- reduceSQLWithConfig cfg nullLogger pool numSql
                calls <- readIORef callsRef
                assertEqual
                    (show dialect ++ " shrinks 1000000 to 99")
                    "SELECT f(1, 99);"
                    reduced
                assertBool
                    (show dialect ++ " numeric halving stays bounded (got " ++ show calls ++ ")")
                    (calls < 50)

            -- Table-valued function numeric bound also shrinks on dialects with general TVF syntax.
            let tvfSql = "SELECT * FROM generate_series(1, 1000000);"
            forM_ [PostgreSQL, DuckDB, ClickHouse, SQLite] \dialect -> do
                tvfCallsRef <- newIORef (0 :: Int)
                pool <- outcomePool $ \cand -> do
                    modifyIORef' tvfCallsRef (+ 1)
                    pure (if acceptNum "generate_series(1, " cand then OracleAccepted else OracleRejected)
                let cfg =
                        (defaultReductionConfigFor dialect)
                            { reductionSlicing = False
                            , reductionClosure = False
                            , reductionUnrestricted = False
                            , reductionIntraStatement = True
                            }
                reduced <- reduceSQLWithConfig cfg nullLogger pool tvfSql
                tvfCalls <- readIORef tvfCallsRef
                assertEqual
                    (show dialect ++ " TVF shrinks 1000000 to 99")
                    "SELECT * FROM generate_series(1, 99);"
                    reduced
                assertBool
                    (show dialect ++ " TVF numeric halving stays bounded (got " ++ show tvfCalls ++ ")")
                    (tvfCalls < 25)

            -- 1024-byte string with trigger straddling midpoint collapses in O(log n) calls.
            let longStr = BSC.replicate 700 'a' <> "CRASH" <> BSC.replicate 319 'b'
                strSql = "SELECT '" <> longStr <> "';"
            strCallsRef <- newIORef (0 :: Int)
            strPool <- outcomePool $ \cand -> do
                modifyIORef' strCallsRef (+ 1)
                pure (if BSC.isInfixOf "CRASH" cand then OracleAccepted else OracleRejected)
            let strCfg =
                    (defaultReductionConfigFor MySQL)
                        { reductionSlicing = False
                        , reductionClosure = False
                        , reductionUnrestricted = False
                        , reductionIntraStatement = True
                        }
            strReduced <- reduceSQLWithConfig strCfg nullLogger strPool strSql
            strCalls <- readIORef strCallsRef
            assertBool
                ("string reduced below 25 bytes, got: " ++ BSC.unpack strReduced)
                (BS.length strReduced < 25)
            assertBool "trigger preserved" (BSC.isInfixOf "CRASH" strReduced)
            assertBool ("string halving stays logarithmic (got " ++ show strCalls ++ ")") (strCalls < 40)
    , testCase
        "Oracle-verified anonymization alpha-renames across all six dialects with exact spans and idempotency"
        $ do
            -- applySpanReplacements enforces bounds, non-overlap, and UTF-8 boundaries.
            assertEqual
                "rejects overlapping replacements"
                Nothing
                ( applySpanReplacements
                    "abcdef"
                    [SpanReplacement (ByteSpan 1 4) "x", SpanReplacement (ByteSpan 3 5) "y"]
                )
            assertEqual
                "rejects mid-UTF-8 boundary replacement"
                Nothing
                (applySpanReplacements "a\xC3\xA9z" [SpanReplacement (ByteSpan 1 2) "x"])

            -- All 6 dialects preserve their native quote styles during relation renaming.
            forM_
                [
                    ( PostgreSQL
                    , "CREATE TABLE \"SecretUsers\" (secret_col INT); SELECT \"SecretUsers\".secret_col FROM \"SecretUsers\";"
                    , "\"t0\""
                    )
                ,
                    ( DuckDB
                    , "CREATE TABLE \"SecretUsers\" (secret_col INT); SELECT \"SecretUsers\".secret_col FROM \"SecretUsers\";"
                    , "\"t0\""
                    )
                ,
                    ( MySQL
                    , "CREATE TABLE `SecretUsers` (secret_col INT); SELECT `SecretUsers`.secret_col FROM `SecretUsers`;"
                    , "`t0`"
                    )
                ,
                    ( MariaDB
                    , "CREATE TABLE `SecretUsers` (secret_col INT); SELECT `SecretUsers`.secret_col FROM `SecretUsers`;"
                    , "`t0`"
                    )
                ,
                    ( SQLite
                    , "CREATE TABLE [SecretUsers] (secret_col INT); SELECT [SecretUsers].secret_col FROM [SecretUsers];"
                    , "[t0]"
                    )
                ,
                    ( ClickHouse
                    , "CREATE TABLE `SecretUsers` (secret_col Int32) ENGINE=Memory; SELECT `SecretUsers`.secret_col FROM `SecretUsers`;"
                    , "`t0`"
                    )
                ]
                \(dialect, sql, expectedQuoted) -> do
                    pool <- outcomePool (const (pure OracleAccepted))
                    (anon1, stats1) <- anonymizeSQL dialect pool sql
                    assertBool
                        (show dialect ++ " preserves quoted relation style, got: " ++ BSC.unpack anon1)
                        (BSC.isInfixOf expectedQuoted anon1 && not (BSC.isInfixOf "SecretUsers" anon1))
                    assertBool
                        (show dialect ++ " renames unambiguous column to c0, got: " ++ BSC.unpack anon1)
                        (BSC.isInfixOf "c0" anon1 && not (BSC.isInfixOf "secret_col" anon1))
                    assertBool (show dialect ++ " accepted bundles > 0") (anonBundlesAccepted stats1 > 0)
                    -- Idempotency: second run makes zero oracle calls and leaves SQL unchanged.
                    (anon2, stats2) <- anonymizeSQL dialect pool anon1
                    assertEqual (show dialect ++ " anonymization is idempotent") anon1 anon2
                    assertEqual (show dialect ++ " second run issues zero oracle calls") 0 (anonOracleCalls stats2)

            -- PostgreSQL folding shares one bundle for unquoted Orders/orders and keeps "Orders" distinct.
            let pgFoldSql =
                    "CREATE TABLE Orders (id INT); CREATE TABLE \"Orders\" (id INT); SELECT * FROM orders JOIN \"Orders\" ON 1=1;"
                pgRelBundles = planAnonymizePhase PostgreSQL AnonRelation pgFoldSql
            assertEqual
                "PostgreSQL creates 2 distinct relation bundles for folded vs quoted Orders"
                ["t0", "t1"]
                (map abTarget pgRelBundles)

            -- ClickHouse case sensitivity keeps unquoted Orders and orders as distinct bundles.
            let chFoldSql =
                    "CREATE TABLE Orders (id Int32) ENGINE=Memory; CREATE TABLE orders (id Int32) ENGINE=Memory; SELECT * FROM Orders JOIN orders ON 1=1;"
                chRelBundles = planAnonymizePhase ClickHouse AnonRelation chFoldSql
            assertEqual
                "ClickHouse keeps Orders and orders distinct"
                ["t0", "t1"]
                (map abTarget chRelBundles)

            -- System catalogs are never renamed.
            let sysSql =
                    "SELECT * FROM pg_catalog.pg_class; SELECT * FROM information_schema.tables; SELECT * FROM sqlite_master;"
            assertEqual
                "PostgreSQL system catalogs untouched"
                []
                (planAnonymizePhase PostgreSQL AnonRelation sysSql)
            assertEqual "SQLite system catalog untouched" [] (planAnonymizePhase SQLite AnonRelation sysSql)

            -- Opaque trigger/routine bodies suppress identifier renaming conservatively.
            let opaqueSql =
                    "CREATE TABLE secret_t (x INT); CREATE TRIGGER tr AFTER INSERT ON secret_t BEGIN UPDATE secret_t SET x = 1; END;"
            assertEqual
                "SQLite raw trigger body skips relation renaming"
                []
                (planAnonymizePhase SQLite AnonRelation opaqueSql)

            -- Oracle fallback keeps rejected trigger table/string while anonymizing everything else.
            let fallbackSql =
                    "CREATE TABLE keep_tbl (id INT, pii TEXT); CREATE TABLE drop_tbl (val INT); "
                        <> "INSERT INTO keep_tbl (id, pii) VALUES (99999, 'KEEP_ME'), (88888, 'alice@acme.com'); "
                        <> "SELECT k.id, k.pii FROM keep_tbl AS k WHERE k.pii = 'KEEP_ME' GROUP BY k.id, k.pii ORDER BY k.id;"
                keepTrigger cand =
                    BSC.isInfixOf "keep_tbl" cand && BSC.isInfixOf "'KEEP_ME'" cand
            fbPool <- outcomePool (\cand -> pure (if keepTrigger cand then OracleAccepted else OracleRejected))
            (fbAnon, fbStats) <- anonymizeSQL SQLite fbPool fallbackSql
            assertBool "trigger table preserved" (BSC.isInfixOf "keep_tbl" fbAnon)
            assertBool "trigger string preserved" (BSC.isInfixOf "'KEEP_ME'" fbAnon)
            assertBool
                "other table anonymized"
                (not (BSC.isInfixOf "drop_tbl" fbAnon) && BSC.isInfixOf "t1" fbAnon)
            assertBool
                "alias anonymized across SELECT/WHERE/GROUP BY/ORDER BY"
                (not (BSC.isInfixOf "k." fbAnon) && BSC.isInfixOf "a0." fbAnon)
            assertBool
                "non-trigger string anonymized"
                (not (BSC.isInfixOf "alice@acme.com" fbAnon) && BSC.isInfixOf "'s1'" fbAnon)
            assertBool
                "multi-digit numbers anonymized"
                (not (BSC.isInfixOf "99999" fbAnon) && not (BSC.isInfixOf "88888" fbAnon))
            assertBool "rejected bundles recorded" (anonBundlesRejected fbStats >= 2)
    , testCase
        "Anonymize avoids string/schema/position collisions and stays idempotent on CTEs and aliases"
        $ do
            -- Existing 's0' must never collide with newly allocated string canonical names.
            let strCollSql = "SELECT 's0' = 'foo';"
                strBundles = planAnonymizePhase SQLite AnonString strCollSql
            assertEqual
                "existing 's0' forces 'foo' to 's1'"
                (Just "SELECT 's0' = 's1';")
                (applySpanReplacements strCollSql (concatMap abReplacements strBundles))

            -- Positional ORDER BY / GROUP BY / LIMIT integers are never rewritten.
            let posSql = "SELECT 1,2,3,4,5,6,7,8,9,10,11,12 GROUP BY 12 ORDER BY 12 LIMIT 10;"
                posBundles = planAnonymizePhase SQLite AnonNumber posSql
                posOut = fromMaybe posSql (applySpanReplacements posSql (concatMap abReplacements posBundles))
            assertBool
                "positional GROUP BY/ORDER BY/LIMIT preserved"
                ( BSC.isInfixOf "GROUP BY 12" posOut
                    && BSC.isInfixOf "ORDER BY 12" posOut
                    && BSC.isInfixOf "LIMIT 10" posOut
                )

            -- CTE and alias canonical names stay idempotent across re-runs.
            assertEqual
                "canonical CTE idempotent"
                []
                (planAnonymizePhase SQLite AnonCTE "WITH q0 AS (SELECT 1 AS x) SELECT q0.x FROM q0;")
            assertEqual
                "canonical alias idempotent"
                []
                (planAnonymizePhase SQLite AnonAlias "SELECT a0.x FROM t0 AS a0;")

            -- Non-recursive chained CTEs and qualified CTE references stay consistent.
            let chainSql =
                    "WITH first_cte AS (SELECT 1 AS x), second_cte AS (SELECT first_cte.x FROM first_cte) SELECT second_cte.x FROM second_cte;"
                chainBundles = planAnonymizePhase SQLite AnonCTE chainSql
            assertEqual
                "chained CTEs and qualified refs renamed consistently"
                (Just "WITH q0 AS (SELECT 1 AS x), q1 AS (SELECT q0.x FROM q0) SELECT q1.x FROM q1;")
                (applySpanReplacements chainSql (concatMap abReplacements chainBundles))

            -- Cross-schema same-named tables get distinct canonical names.
            let xSchemaSql =
                    "CREATE TABLE s1.users (a INT); CREATE TABLE s2.users (b INT); SELECT s1.users.a, s2.users.b FROM s1.users JOIN s2.users ON 1=1;"
                xSchemaBundles = planAnonymizePhase PostgreSQL AnonRelation xSchemaSql
            assertEqual
                "cross-schema same-named tables stay distinct"
                ( Just
                    "CREATE TABLE s1.t0 (a INT); CREATE TABLE s2.t1 (b INT); SELECT s1.t0.a, s2.t1.b FROM s1.t0 JOIN s2.t1 ON 1=1;"
                )
                (applySpanReplacements xSchemaSql (concatMap abReplacements xSchemaBundles))

            -- SQLite user default schema `main` is not mistakenly skipped as a system schema.
            let sqliteMainSql = "CREATE TABLE main.secret (x INT); SELECT main.secret.x FROM main.secret;"
                sqliteMainBundles = planAnonymizePhase SQLite AnonRelation sqliteMainSql
            assertEqual
                "SQLite main.secret anonymized cleanly"
                (Just "CREATE TABLE main.t0 (x INT); SELECT main.t0.x FROM main.t0;")
                (applySpanReplacements sqliteMainSql (concatMap abReplacements sqliteMainBundles))
    , testCase "Anonymize shares fixed PIVOT keys with input literals" $ do
        let cases =
                [
                    ( "SELECT count(*) FROM (SELECT * FROM (VALUES (1,'private_cat')) t(v,k) PIVOT(sum(v) FOR k IN ('private_cat' AS pvt))) p WHERE pvt IS NOT NULL;"
                    , "VALUES (1,'s0')"
                    , "IN ('s0' AS pvt)"
                    )
                ,
                    ( "SELECT count(*) FROM (SELECT * FROM (VALUES (1,123456)) t(v,k) PIVOT(sum(v) FOR k IN (123456 AS pvt))) p WHERE pvt IS NOT NULL;"
                    , "VALUES (1,10)"
                    , "IN (10 AS pvt)"
                    )
                ]
        pool <- outcomePool (const (pure OracleAccepted))
        hasDuck <- isDuckDBAvailable
        forM_ cases $ \(sql, input, pivot) -> do
            let checkAnon (anon, stats) = do
                    assertBool
                        "input and PIVOT key renamed together"
                        (BSC.isInfixOf input anon && BSC.isInfixOf pivot anon)
                    assertEqual "no skipped strings" 0 (anonSkippedStrings stats)
                    assertEqual "no skipped numbers" 0 (anonSkippedNumbers stats)
            checkAnon =<< anonymizeSQL DuckDB pool sql
            when hasDuck $ do
                let timeoutMicros = 2000000
                (contract, _) <-
                    either (assertFailure . show) pure
                        =<< generateDuckDBContractWithTrace timeoutMicros sql
                nativePool <- outcomePool (duckdbContractOracleTimeout timeoutMicros contract)
                result@(anon, _) <- anonymizeSQL DuckDB nativePool sql
                checkAnon result
                assertEqual "native result contract is preserved" OracleAccepted
                    =<< duckdbContractOracleTimeout timeoutMicros contract anon
    , testCase "Anonymize retains partition intervals even when a stored expression uses the same literal" $ do
        let definition n =
                "CREATE TABLE t(d DATE, x INT DEFAULT "
                    <> n
                    <> ", y INT AS (x + "
                    <> n
                    <> "), CHECK(x <= "
                    <> n
                    <> ")) PARTITION BY RANGE COLUMNS(d) "
                    <> "INTERVAL 123 DAY (PARTITION p0 VALUES LESS THAN ('2026-12-24'));"
            sql = definition "123"
            replacements = concatMap abReplacements (planAnonymizePhase MariaDB AnonNumber sql)
        assertEqual
            "only default, generated expression and check change"
            (Just (definition "10"))
            (applySpanReplacements sql replacements)
        assertEqual "physical partition bound stays intact" [] (planAnonymizePhase MariaDB AnonString sql)
        let columns = concatMap abReplacements (planAnonymizePhase MariaDB AnonColumn sql)
        renamed <- maybe (assertFailure "overlapping column edits") pure (applySpanReplacements sql columns)
        assertBool
            "the partition key follows the declaration"
            ("c0 DATE" `BSC.isInfixOf` renamed && "COLUMNS(c0) INTERVAL 123 DAY" `BSC.isInfixOf` renamed)
    , testCase "Anonymize traverses parsed macro defaults and bodies without renaming identifiers" $ do
        let cases =
                [
                    ( "CREATE MACRO m(x) AS x = 'private_value'; SELECT m('private_value') AS ok;"
                    , ["x = 's0'", "m('s0')"]
                    )
                ,
                    ( "CREATE MACRO m(x := 123456) AS CAST(x AS DECIMAL(12,2)) = CAST(123456 AS DECIMAL(12,2)); SELECT m() AS ok;"
                    , ["x := 10", "CAST(10 AS DECIMAL(12,2))", "CAST(x AS DECIMAL(12,2))"]
                    )
                ,
                    ( "CREATE MACRO m() AS TABLE SELECT 'private_value' AS v; SELECT count(*) FROM m() WHERE v='private_value';"
                    , ["SELECT 's0' AS v", "v='s0'"]
                    )
                ]
        pool <- outcomePool (const (pure OracleAccepted))
        hasDuck <- isDuckDBAvailable
        forM_ cases $ \(sql, expected) -> do
            let checkAnon (anon, stats) = do
                    assertBool
                        "macro defaults/body and caller literals share replacements"
                        (all (`BSC.isInfixOf` anon) expected)
                    assertBool "macro name remains unchanged" (BSC.isInfixOf "CREATE MACRO m(" anon)
                    assertEqual "identifier phases remain conservative" True (anonSkippedIdentifierPhases stats)
                    assertEqual "no skipped strings" 0 (anonSkippedStrings stats)
                    assertEqual "no skipped numbers" 0 (anonSkippedNumbers stats)
            checkAnon =<< anonymizeSQL DuckDB pool sql
            when hasDuck $ do
                let timeoutMicros = 2000000
                (contract, _) <-
                    either (assertFailure . show) pure
                        =<< generateDuckDBContractWithTrace timeoutMicros sql
                nativePool <- outcomePool (duckdbContractOracleTimeout timeoutMicros contract)
                result@(anon, _) <- anonymizeSQL DuckDB nativePool sql
                checkAnon result
                assertEqual "native result contract is preserved" OracleAccepted
                    =<< duckdbContractOracleTimeout timeoutMicros contract anon
    , testCase
        "Anonymize covers named windows, UPDATE/DELETE CTEs, column ownership, fixed points, and bulk ints"
        $ do
            pool <- outcomePool (const (pure OracleAccepted))

            -- 1. Named WINDOW clauses and UPDATE/DELETE CTE literals are anonymized with zero skipped coverage.
            let winSql =
                    "SELECT row_number() OVER w AS n WINDOW w AS (PARTITION BY 'alice@example.org' ORDER BY 987654);"
            (winAnon, winStats) <- anonymizeSQL SQLite pool winSql
            assertEqual
                "named window literals anonymized"
                "SELECT row_number() OVER w AS n WINDOW w AS (PARTITION BY 's0' ORDER BY 10);"
                winAnon
            assertEqual "no skipped strings in named window" 0 (anonSkippedStrings winStats)
            assertEqual "no skipped numbers in named window" 0 (anonSkippedNumbers winStats)
            assertEqual "identifier phases ran" False (anonSkippedIdentifierPhases winStats)

            let updCteSql =
                    "WITH src AS (SELECT 'alice@example.org' AS v, 987654 AS k) UPDATE t SET a = (SELECT v FROM src), b = (SELECT k FROM src);"
            (updAnon, updStats) <- anonymizeSQL SQLite pool updCteSql
            assertBool
                ("UPDATE CTE literals anonymized, got: " ++ BSC.unpack updAnon)
                ( BSC.isInfixOf "'s0'" updAnon
                    && BSC.isInfixOf "10 AS k" updAnon
                    && not (BSC.isInfixOf "alice@example.org" updAnon)
                )
            assertEqual "UPDATE CTE has zero skipped strings" 0 (anonSkippedStrings updStats)
            assertEqual "UPDATE CTE has zero skipped numbers" 0 (anonSkippedNumbers updStats)

            let delCteSql =
                    "WITH src AS (SELECT 'bob@example.org' AS v, 123456 AS k) DELETE FROM t WHERE a = (SELECT v FROM src) AND b = (SELECT k FROM src);"
            (delAnon, delStats) <- anonymizeSQL SQLite pool delCteSql
            assertBool
                ("DELETE CTE literals anonymized, got: " ++ BSC.unpack delAnon)
                ( BSC.isInfixOf "'s0'" delAnon
                    && BSC.isInfixOf "10 AS k" delAnon
                    && not (BSC.isInfixOf "bob@example.org" delAnon)
                )
            assertEqual "DELETE CTE has zero skipped strings" 0 (anonSkippedStrings delStats)
            assertEqual "DELETE CTE has zero skipped numbers" 0 (anonSkippedNumbers delStats)

            -- Stored defaults and explicit conversion expressions are typed DDL nodes.
            let ddlSql =
                    "CREATE TABLE t (x VARCHAR); ALTER TABLE t ALTER COLUMN x SET DEFAULT 'private_default'; ALTER TABLE t ALTER COLUMN x TYPE VARCHAR(255) USING concat(x, 'private_suffix');"
            forM_ [PostgreSQL, DuckDB] \dialect -> do
                (ddlAnon, ddlStats) <- anonymizeSQL dialect pool ddlSql
                assertBool
                    (show dialect ++ " ALTER column values anonymized; type precision retained")
                    ( BSC.isInfixOf "DEFAULT 's0'" ddlAnon
                        && BSC.isInfixOf "concat(c0, 's1')" ddlAnon
                        && BSC.isInfixOf "VARCHAR(255)" ddlAnon
                    )
                assertEqual "ALTER values have no skipped strings" 0 (anonSkippedStrings ddlStats)
                assertEqual "ALTER type precision is not a skipped number" 0 (anonSkippedNumbers ddlStats)

            hasDuck <- isDuckDBAvailable
            when hasDuck $ do
                let nativeSql =
                        "CREATE TABLE t (x VARCHAR); ALTER TABLE t ALTER COLUMN x SET DEFAULT 'private_default'; INSERT INTO t DEFAULT VALUES; ALTER TABLE t ALTER COLUMN x TYPE VARCHAR(255) USING concat(x, 'private_suffix'); SELECT count(*) FROM t;"
                    duckTimeoutMicros = 2000000
                (contract, _) <-
                    either (assertFailure . show) pure
                        =<< generateDuckDBContractWithTrace duckTimeoutMicros nativeSql
                nativePool <- outcomePool (duckdbContractOracleTimeout duckTimeoutMicros contract)
                (nativeAnon, _) <- anonymizeSQL DuckDB nativePool nativeSql
                assertBool
                    "verified default and conversion literals were replaced"
                    (not (BSC.isInfixOf "private_" nativeAnon))
                assertBool
                    "conversion references follow the renamed column"
                    (BSC.isInfixOf "concat(c0, 's1')" nativeAnon)
                assertEqual "native result contract is preserved" OracleAccepted
                    =<< duckdbContractOracleTimeout duckTimeoutMicros contract nativeAnon

            let domainSql =
                    "CREATE DOMAIN d AS TEXT DEFAULT 'private_default' CHECK (VALUE <> 'private_check'); ALTER DOMAIN d SET DEFAULT 'private_new'; ALTER DOMAIN d ADD CONSTRAINT c CHECK (VALUE <> 'private_other');"
            (domainAnon, domainStats) <- anonymizeSQL PostgreSQL pool domainSql
            assertEqual "all four DOMAIN literals anonymized" 0 (anonSkippedStrings domainStats)
            assertBool
                "DOMAIN defaults and checks are actually replaced"
                (not (BSC.isInfixOf "private_" domainAnon) && BSC.isInfixOf "'s3'" domainAnon)

            -- Opaque trigger body reports skipped literal counts and skipped identifier phases without exposing values.
            let opaqueLitSql =
                    "CREATE TABLE t (x TEXT, n INT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN INSERT INTO t VALUES ('secret_pii', 987654); END;"
            (_, opaqueStats) <- anonymizeSQL SQLite pool opaqueLitSql
            assertEqual
                "opaque trigger reports skipped identifier phases"
                True
                (anonSkippedIdentifierPhases opaqueStats)
            assertEqual "opaque trigger reports 1 skipped string" 1 (anonSkippedStrings opaqueStats)
            assertEqual "opaque trigger reports 1 skipped number" 1 (anonSkippedNumbers opaqueStats)

            -- Type arguments (e.g. VARCHAR(255)) are not counted as skipped number literals.
            (_, typeArgStats) <- anonymizeSQL SQLite pool "CREATE TABLE t (x VARCHAR(255)); SELECT 123456;"
            assertEqual "type precision not reported as skipped number" 0 (anonSkippedNumbers typeArgStats)

            -- 2. Column ownership excludes system catalog qualifiers and includes three-part table.column references.
            let sysColSql =
                    "CREATE TABLE private_users(name TEXT); SELECT count(*) AS n FROM private_users, sqlite_schema WHERE sqlite_schema.name IS NOT NULL;"
                sysColBundles = planAnonymizePhase SQLite AnonColumn sysColSql
            assertEqual
                "sqlite_schema.name is untouched while private_users.name renames to c0"
                ( Just
                    "CREATE TABLE private_users(c0 TEXT); SELECT count(*) AS n FROM private_users, sqlite_schema WHERE sqlite_schema.name IS NOT NULL;"
                )
                (applySpanReplacements sysColSql (concatMap abReplacements sysColBundles))

            let threePartSql =
                    "CREATE TABLE main.people(customer_id INT); SELECT count(main.people.customer_id) AS n FROM main.people;"
                threePartBundles = planAnonymizePhase SQLite AnonColumn threePartSql
            assertEqual
                "three-part main.people.customer_id renamed consistently"
                (Just "CREATE TABLE main.people(c0 INT); SELECT count(main.people.c0) AS n FROM main.people;")
                (applySpanReplacements threePartSql (concatMap abReplacements threePartBundles))

            -- CTE column passthrough renames all sites consistently.
            let cteColSql =
                    "CREATE TABLE orders(secret_col INT); WITH q AS (SELECT o.secret_col FROM orders AS o) SELECT q.secret_col FROM q;"
                cteColBundles = planAnonymizePhase SQLite AnonColumn cteColSql
            assertEqual
                "CTE passthrough column sites renamed together"
                (Just "CREATE TABLE orders(c0 INT); WITH q AS (SELECT o.c0 FROM orders AS o) SELECT q.c0 FROM q;")
                (applySpanReplacements cteColSql (concatMap abReplacements cteColBundles))

            -- 3. Fixed-point idempotency on numbers, qualified relation names, and partial rejections.
            let numSql = "SELECT 123456 = 123456 AS ok;"
            (num1, _) <- anonymizeSQL SQLite pool numSql
            assertEqual "first pass maps 123456 to 10" "SELECT 10 = 10 AS ok;" num1
            (num2, numStats2) <- anonymizeSQL SQLite pool num1
            assertEqual "second pass on numbers is a fixed point" num1 num2
            assertEqual "second pass on numbers issues 0 oracle calls" 0 (anonOracleCalls numStats2)

            let qualSql = "CREATE TABLE main.secret(age INT); SELECT count(*) AS n FROM main.secret;"
            (qual1, _) <- anonymizeSQL SQLite pool qualSql
            assertEqual
                "first pass renames main.secret and age"
                "CREATE TABLE main.t0(c0 INT); SELECT count(*) AS n FROM main.t0;"
                qual1
            (qual2, qualStats2) <- anonymizeSQL SQLite pool qual1
            assertEqual "second pass on qualified name is a fixed point" qual1 qual2
            assertEqual "second pass on qualified name issues 0 oracle calls" 0 (anonOracleCalls qualStats2)

            -- Partial rejection of one number must not cause remaining anonymized numbers to oscillate.
            rejPool <-
                outcomePool (\cand -> pure (if BSC.isInfixOf "99999" cand then OracleAccepted else OracleRejected))
            (rej1, _) <- anonymizeSQL SQLite rejPool "SELECT 99999, 88888;"
            assertEqual "partial rejection keeps 99999 and maps 88888 to 11" "SELECT 99999, 11;" rej1
            (rej2, _) <- anonymizeSQL SQLite rejPool rej1
            assertEqual "partial rejection stays fixed without oscillating" rej1 rej2

            -- 4. Monotonic integer allocation handles bulk distinct integers cleanly and stays idempotent.
            let bulkInts =
                    "INSERT INTO t VALUES "
                        <> BSC.intercalate "," ["(" <> BSC.pack (show (1000000 + i)) <> ")" | i <- [0 .. 1023 :: Int]]
                        <> ";"
                bulkBundles = planAnonymizePhase SQLite AnonNumber bulkInts
                bulkExpected =
                    "INSERT INTO t VALUES "
                        <> BSC.intercalate "," ["(" <> BSC.pack (show (10 + i)) <> ")" | i <- [0 .. 1023 :: Int]]
                        <> ";"
            assertEqual
                "bulk 1024 distinct integers allocated monotonically"
                (Just bulkExpected)
                (applySpanReplacements bulkInts (concatMap abReplacements bulkBundles))
            assertEqual
                "bulk anonymized integers reach immediate fixed point"
                []
                (planAnonymizePhase SQLite AnonNumber bulkExpected)

            -- 5. ClickHouse scalar WITH items anonymize literals without entering the relation CTE namespace.
            let chWithSql =
                    "WITH 'alice@example.org' AS email, 987654 AS secret, q AS (SELECT email AS e) SELECT e, secret FROM q;"
            (chWithAnon, chWithStats) <- anonymizeSQL ClickHouse pool chWithSql
            assertBool
                ("ClickHouse scalar WITH literals anonymized, got: " ++ BSC.unpack chWithAnon)
                ( BSC.isInfixOf "'s0'" chWithAnon
                    && BSC.isInfixOf "10 AS secret" chWithAnon
                    && not (BSC.isInfixOf "alice@example.org" chWithAnon)
                    && not (BSC.isInfixOf "987654" chWithAnon)
                )
            assertEqual "ClickHouse scalar WITH has zero skipped strings" 0 (anonSkippedStrings chWithStats)
            assertEqual "ClickHouse scalar WITH has zero skipped numbers" 0 (anonSkippedNumbers chWithStats)
            let chWithCtes = planAnonymizePhase ClickHouse AnonCTE chWithSql
            assertEqual
                "only relation CTE q is renamed to q0, not scalar aliases email/secret"
                ( Just
                    "WITH 'alice@example.org' AS email, 987654 AS secret, q0 AS (SELECT email AS e) SELECT e, secret FROM q0;"
                )
                (applySpanReplacements chWithSql (concatMap abReplacements chWithCtes))
    ]
