module StaticAnalysisChecks (tests) where

import Control.Monad (forM_)
import Data.Aeson (withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Foldable (fold)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core (
    BarrierReason (..),
    CatalogOp (AdvanceMariaSequenceOp, ReadMariaSequencePreviousOp, ReadOp),
    Ident (..),
    Name (..),
    NameRef (nameRefName),
    ReadFact (readColumns, readSource),
    ScopedBarrier (barrierDetail, barrierReason),
    SemanticFacts (factBarriers, factExactColumnRefs, factOps),
    Statement (stmtId),
    StatementId (..),
 )
import Occam.Dependency (
    DependencyGraph (graphEdgeCount, graphEdges, graphFacts),
    DependentKind (..),
    analyzeStatements,
    analyzeStatementsForLint,
    analyzeStatementsForLintDetailed,
 )
import Occam.Facts (
    StatementFacts (factSemantics),
    StatementUnit (unitFacts, unitParseError, unitStatement),
 )
import Occam.Frontend.Pipeline (parseFrontendFiles)
import Occam.Parser (ParsedSQL (..), SQLDialect (..), defaultParseOptions, parseSQL)
import Occam.Proposals (buildRelaxedGraph)
import Occam.Slicer (backwardSlice)
import Occam.StaticAnalysis (
    CoverageGap (..),
    CoverageReason (..),
    DependentObject (..),
    FindingLocation (..),
    FindingSeverity (..),
    GlobalBarrierHit (..),
    LintReport (..),
    LintSummary (..),
    MigrationFile (..),
    MultiSliceResult (..),
    SliceDirection (..),
    SliceLineRef (..),
    StallDiagnostics (..),
    StallDiagnosticsInput (..),
    StallStatus (..),
    StaticFinding (..),
    analyzeStaticRisks,
    analyzeStaticRisksDetailed,
    analyzeStaticRisksMulti,
    buildStallDiagnostics,
    collectGlobalBarriers,
    renderLintSarif,
    renderLintText,
    selectLineStatements,
    selectLintTargets,
    selectObjectStatements,
    staticSliceMultiSQL,
    staticSliceSQL,
 )
import Occam.Version (version)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

parseOrFail :: SQLDialect -> ByteString -> IO ParsedSQL
parseOrFail dialect sql =
    parseSQL (defaultParseOptions dialect) sql >>= either (assertFailure . show) pure

tests :: TestTree
tests =
    testGroup
        "Static analysis"
        [ testCase "backward object slice pulls prerequisites and ignores SET boilerplate" $ do
            let sql =
                    "-- header comment\n"
                        <> "SET statement_timeout = 0;\n"
                        <> "SET client_encoding = 'UTF8';\n"
                        <> "SELECT pg_catalog.set_config('search_path', '', false);\n"
                        <> "CREATE SCHEMA shop;\n"
                        <> "CREATE TABLE shop.users (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE shop.orders (id INT, user_id INT REFERENCES shop.users(id));\n"
                        <> "CREATE TABLE shop.logs (msg TEXT);\n"
                        <> "CREATE VIEW shop.v_orders AS SELECT id FROM shop.orders;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                stmts = map unitStatement units
                initSess = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint initSess units
                relaxed = buildRelaxedGraph initSess stmts graph
            roots <- either (assertFailure . show) pure (selectObjectStatements PostgreSQL ["orders"] relaxed)
            let (kept, out) = staticSliceSQL sql stmts relaxed SliceBackward roots
            assertEqual
                "keeps client_encoding, set_config search_path, schema, parent, and orders; drops statement_timeout and logs"
                [2, 3, 4, 5, 6]
                (map (unStatementId . stmtId) kept)
            assertBool "preserves preamble comment" ("-- header comment" `BSC.isInfixOf` out)
            assertBool "excludes unrelated logs" (not ("logs" `BSC.isInfixOf` out))
            assertBool "excludes downstream view in backward mode" (not ("v_orders" `BSC.isInfixOf` out))
        , testCase "lint checks intrinsic errors in unconditional SQLite table declarations" $ do
            let check sql expected = do
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        session = parsedInitialSession parsed
                        (graph, _, details) = analyzeStatementsForLintDetailed session units
                        file = MigrationFile "ddl.sql" sql units
                        single = analyzeStaticRisksDetailed SQLite session sql units graph details
                        multi = analyzeStaticRisksMulti SQLite session [file True]
                        excluded = analyzeStaticRisksMulti SQLite session [file False]
                        messages report =
                            [ (findingSeverity f, findingMessage f)
                            | f <- lintFindings report
                            , findingCode f == "invalid-table-declaration"
                            ]
                    assertEqual "parsed" (replicate (length units) Nothing) (map unitParseError units)
                    assertEqual "unselected declaration" [] (messages excluded)
                    forM_ [single, multi] $ \report ->
                        assertEqual (BSC.unpack sql) (map (SeverityWarning,) expected) (messages report)
            check "CREATE TABLE t(id INT, \"ID\" TEXT);" ["SQLite table declaration repeats a column"]
            check
                "CREATE TABLE t(a INT PRIMARY KEY,b INT PRIMARY KEY);"
                ["SQLite table declaration repeats the primary key"]
            check "CREATE TABLE t(a INT) WITHOUT ROWID;" ["SQLite WITHOUT ROWID table needs a primary key"]
            check "CREATE TABLE t(a INT,UNIQUE(missing));" ["SQLite table key names a missing column"]
            check
                "CREATE TABLE t(a INT,b AS (a+1),PRIMARY KEY(b));"
                ["SQLite primary key names a generated column"]
            check "CREATE TABLE t(a AS (1));" ["SQLite table needs a physical column"]
            forM_
                [ "CREATE TABLE t(a INTEGER PRIMARY KEY) WITHOUT ROWID;"
                , "CREATE TABLE t(a INT,b AS (a+1),UNIQUE(b));"
                , "CREATE TABLE IF NOT EXISTS t(a INT) WITHOUT ROWID;"
                , "CREATE TABLE t AS SELECT 1 AS a,2 AS a;"
                , "CREATE VIRTUAL TABLE docs USING fts5(body);"
                ]
                (`check` [])
        , testCase "lint coverage reasons are attached to existing dialect facts, not guessed from SQL text" $ do
            let check dialect sql expected = do
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        session = parsedInitialSession parsed
                        (graph, _, lintDetails) = analyzeStatementsForLintDetailed session units
                        single = analyzeStaticRisksDetailed dialect session sql units graph lintDetails
                        multi = analyzeStaticRisksMulti dialect session [MigrationFile "input.sql" sql units True]
                        codes report =
                            [ (locStatement location, map coverageCode reasons)
                            | CoverageGap location reasons <- lintUnmodeledDetails report
                            ]
                    assertEqual "all controls parse" (replicate (length units) Nothing) (map unitParseError units)
                    assertEqual "single coverage" expected (codes single)
                    assertEqual "multi coverage" expected (codes multi)
            check
                SQLite
                "PRAGMA query_only=ON; SELECT seq FROM sqlite_sequence; SELECT 'sqlite_sequence';"
                [(1, ["execution-mode"]), (2, ["sequence-access"])]
            check
                MariaDB
                "BEGIN NOT ATOMIC SET @caught=1; END; SELECT 'BEGIN NOT ATOMIC';"
                [(1, ["anonymous-block"])]
            check
                MySQL
                "CREATE TABLE a(x INT) ENGINE=MyISAM; CREATE TABLE m(x INT) ENGINE=MRG_MyISAM UNION=(a) INSERT_METHOD=FIRST;"
                [(2, ["merge-table"])]
        , testCase "SQLite explicit sqlite_sequence access retains the replay chain" $ do
            let setup =
                    [ "CREATE TABLE t(id INTEGER PRIMARY KEY AUTOINCREMENT);"
                    , "INSERT INTO t DEFAULT VALUES;"
                    , "DELETE FROM t;"
                    ]
                reseed = "UPDATE main.sqlite_sequence SET seq=70 WHERE name='t';"
                queryRows = ["INSERT INTO t DEFAULT VALUES;", "SELECT id FROM t;"]
                slices =
                    [ setup ++ [reseed] ++ queryRows
                    , setup ++ ["BEGIN;", reseed, "ROLLBACK;"] ++ queryRows
                    , setup ++ ["SAVEPOINT s;", reseed, "ROLLBACK TO s;", "RELEASE s;"] ++ queryRows
                    , setup
                        ++ [ "INSERT INTO sqlite_sequence(name,seq) VALUES('future',70);"
                           , "CREATE TABLE future(id INTEGER PRIMARY KEY AUTOINCREMENT);"
                           , "INSERT INTO future DEFAULT VALUES;"
                           , "SELECT id FROM future;"
                           ]
                    , setup ++ ["SELECT seq FROM sqlite_sequence;"]
                    , setup
                        ++ [ "CREATE TABLE src(i);"
                           , "CREATE TRIGGER tr AFTER INSERT ON src BEGIN UPDATE sqlite_sequence SET seq=70 WHERE name='t'; END;"
                           , "INSERT INTO src VALUES(1);"
                           ]
                        ++ queryRows
                    ]
                sliced rows root = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL
                                sql
                                statements
                                (buildRelaxedGraph session statements graph)
                                SliceBackward
                                (IntSet.singleton root)
                    assertEqual "all statements parse" (replicate (length rows) Nothing) (map unitParseError units)
                    pure (map (unStatementId . stmtId) kept)
            forM_ slices $ \rows ->
                assertEqual (BSC.unpack (BSC.unlines rows)) [1 .. length rows] =<< sliced rows (length rows)
            let ordinary =
                    [ "CREATE TABLE noise(i);"
                    , "CREATE TABLE t(id INTEGER PRIMARY KEY);"
                    , "INSERT INTO t DEFAULT VALUES;"
                    , "SELECT id FROM t;"
                    ]
            assertEqual "ordinary rowid does not fence unrelated schema" [2, 3, 4] =<< sliced ordinary 4
            let ordinaryAuto = ["CREATE TABLE noise(i);"] ++ setup ++ queryRows
            assertBool "ordinary AUTOINCREMENT does not fence unrelated schema" . notElem 1
                =<< sliced ordinaryAuto (length ordinaryAuto)
            let cte =
                    [ "CREATE TABLE noise(i);"
                    , "WITH sqlite_sequence AS (SELECT 1 AS seq) SELECT seq FROM sqlite_sequence;"
                    ]
            assertEqual "a same-name CTE is not an internal table" [2] =<< sliced cte 2
            let before = ["CREATE TABLE noise(i);", "SELECT 1;"] ++ setup ++ [reseed]
            assertEqual "backward root precedes the explicit access" [2] =<< sliced before 2
        , testCase
            "SQLite explicit rollback uncertainty keeps an exact replay without assuming a transaction result"
            $ do
                let setup = ["CREATE TABLE t(x UNIQUE);", "INSERT INTO t VALUES(1);", "CREATE TABLE m(v);"]
                    witness = "SELECT count(*) FROM m;"
                forM_
                    [ ("BEGIN;", "INSERT OR ROLLBACK INTO t VALUES(2),(1);")
                    , ("SAVEPOINT s;", "INSERT OR ROLLBACK INTO t VALUES(2),(3);")
                    , ("BEGIN;", "UPDATE OR ROLLBACK t SET x=1;")
                    ]
                    \(open, write) -> do
                        let rows =
                                setup ++ [open, "INSERT INTO m VALUES(1);", write, "INSERT INTO m VALUES(2);", "ROLLBACK;", witness]
                            sql = BSC.unlines rows
                        parsed <- parseOrFail SQLite sql
                        let units = parsedUnits parsed
                            statements = map unitStatement units
                            session = parsedInitialSession parsed
                            (graph, barriers, _, _) = analyzeStatementsForLint session units
                            relaxed = buildRelaxedGraph session statements graph
                            (kept, _) = staticSliceSQL sql statements relaxed SliceBackward (IntSet.singleton (length rows))
                        let why =
                                [ msg
                                | b <- fold barriers
                                , Just msg <- [barrierDetail b]
                                , "possible implicit SQLite transaction rollback" `T.isPrefixOf` msg
                                ]
                        assertEqual "one visible uncertainty diagnostic" 1 (length why)
                        assertEqual "same SQL prefix" [1 .. length rows] (map (unStatementId . stmtId) kept)
        , testCase "SQLite rollback uncertainty does not fence other modes" $ do
            forM_
                [ ([], "INSERT OR ROLLBACK INTO t VALUES(1);")
                , (["BEGIN;"], "INSERT OR ABORT INTO t VALUES(1);")
                , ([], "UPDATE OR ROLLBACK t SET x=1;")
                , (["BEGIN;"], "UPDATE OR ABORT t SET x=1;")
                , (["BEGIN;"], "UPDATE OR FAIL t SET x=1;")
                , (["BEGIN;"], "INSERT INTO t VALUES(1);")
                ]
                \(opening, insert) -> do
                    let rows = ["SELECT 42;", "CREATE TABLE t(x UNIQUE);"] ++ opening ++ [insert, "SELECT count(*) FROM t;"]
                        sql = BSC.unlines rows
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, barriers, _, _) = analyzeStatementsForLint session units
                        relaxed = buildRelaxedGraph session statements graph
                        (kept, _) = staticSliceSQL sql statements relaxed SliceBackward (IntSet.singleton (length rows))
                    assertBool
                        "no rollback diagnostic"
                        ( not
                            ( any
                                (maybe False (T.isPrefixOf "possible implicit SQLite transaction rollback") . barrierDetail)
                                (fold barriers)
                            )
                        )
                    assertBool "still removes unrelated first statement" (StatementId 1 `notElem` map stmtId kept)
        , testCase "PostgreSQL literal sequence defaults retain the sequence at table definition" $ do
            let source = "CREATE SEQUENCE s START WITH 17;"
                declaration = "CREATE TABLE t(i int DEFAULT nextval('s'));"
                sql = BSC.unlines [source, declaration, "INSERT INTO t DEFAULT VALUES;", "SELECT sum(i) FROM t;"]
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                stmts = map unitStatement units
                session = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint session units
                sliced root =
                    map
                        (unStatementId . stmtId)
                        ( fst
                            ( staticSliceSQL
                                sql
                                stmts
                                (buildRelaxedGraph session stmts graph)
                                SliceBackward
                                (IntSet.singleton root)
                            )
                        )
            assertEqual "CREATE retains the prerequisite" [1, 2] (sliced 2)
            assertEqual "reading the row retains the input sequence" [1 .. 4] (sliced 4)
        , testCase
            "a PostgreSQL sequence rename keeps the original nontransactional allocation across rollback"
            $ do
                let rows =
                        [ "CREATE SEQUENCE public.s START 11;"
                        , "BEGIN;"
                        , "ALTER SEQUENCE public.s RENAME TO x;"
                        , "SELECT pg_catalog.nextval('public.x');"
                        , "DROP SEQUENCE public.x;"
                        , "CREATE SEQUENCE public.s START 101;"
                        , "SELECT pg_catalog.nextval('public.s');"
                        , "ROLLBACK;"
                        , "SELECT pg_catalog.nextval('public.s');"
                        ]
                    sql = BSC.unlines rows
                parsed <- parseOrFail PostgreSQL sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 9)
                assertEqual "typed ALTER SEQUENCE RENAME" (replicate 9 Nothing) (map unitParseError units)
                assertBool
                    "the old generation's allocation survived both rename and DROP"
                    (StatementId 4 `elem` map stmtId kept)
        , testCase "PostgreSQL sequence default changes distinguish a rejected SET from a successful DROP" $ do
            let check change expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE SEQUENCE public.s START 17;"
                                , "CREATE TABLE public.t(i bigint DEFAULT pg_catalog.nextval('public.s'::pg_catalog.regclass));"
                                , change
                                , "INSERT INTO public.t DEFAULT VALUES;"
                                , "SELECT pg_catalog.currval('public.s');"
                                ]
                    parsed <- parseOrFail PostgreSQL sql
                    let units = parsedUnits parsed
                        stmts = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 5)
                    assertEqual (BSC.unpack change) expected (StatementId 4 `elem` map stmtId kept)
            check "ALTER TABLE public.t ALTER i SET DEFAULT missing_column;" True
            check "ALTER TABLE public.t ALTER i DROP DEFAULT;" False
        , testCase "relaxing declared fences preserves opaque changes for catalog readers only" $ do
            forM_
                [ (PostgreSQL, "pg_catalog.pg_class")
                , (SQLite, "sqlite_schema")
                , (DuckDB, "information_schema.tables")
                , (MySQL, "information_schema.tables")
                , (MariaDB, "information_schema.tables")
                , (ClickHouse, "system.tables")
                ]
                $ \(dialect, catalog) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE SCHEMA moved_schema;"
                                , "CREATE TABLE t(id INT);"
                                , "ALTER TABLE t SET SCHEMA moved_schema;"
                                , "SELECT * FROM " <> catalog <> ";"
                                , "SELECT 17;"
                                ]
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        stmts = map unitStatement units
                        session = parsedInitialSession parsed
                        strict = analyzeStatements session units
                        (lintGraph, _, _, _) = analyzeStatementsForLint session units
                        relaxed = buildRelaxedGraph session stmts strict
                        kept graph root =
                            map (unStatementId . stmtId) . fst $
                                staticSliceSQL sql stmts graph SliceBackward (IntSet.singleton root)
                    assertEqual "lint uses the strict graph" strict lintGraph
                    assertEqual "declared facts survive replay" (graphFacts strict) (graphFacts relaxed)
                    assertBool "strict fence" (3 `elem` kept strict 5)
                    assertBool (show dialect <> " catalog history") (3 `elem` kept relaxed 4)
                    assertEqual "unrelated constant is independent" [5] (kept relaxed 5)
        , testCase "PostgreSQL literal regclass lookups keep catalog history in the relaxed slice" $ do
            let table = "CREATE TABLE t(i int);"
                shadow =
                    "CREATE FUNCTION public.to_regclass(text) RETURNS regclass LANGUAGE SQL AS $$SELECT NULL::pg_catalog.regclass$$;"
                cases =
                    [ ([table, "SELECT to_regclass('t') IS NOT NULL;"], [1, 2])
                    , ([table, "SELECT 't'::pg_catalog.regclass::text;"], [1, 2])
                    ,
                        ( ["SET search_path TO public, pg_catalog;", shadow, table, "SELECT to_regclass('t') IS NULL;"]
                        , [1, 2, 3, 4]
                        )
                    ,
                        (
                            [ table
                            , "CREATE TABLE keep AS SELECT count(*) AS n FROM t;"
                            , "DROP TABLE t;"
                            , "SELECT pg_catalog.to_regclass('t') IS NULL AND n=0 FROM keep;"
                            ]
                        , [1, 2, 3, 4]
                        )
                    , ([table, "SELECT 5;"], [2])
                    ]
            forM_ cases $ \(statements, expected) -> do
                let sql = BSC.unlines statements
                parsed <- parseOrFail PostgreSQL sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    relaxed = buildRelaxedGraph session stmts graph
                    (kept, _) = staticSliceSQL sql stmts relaxed SliceBackward (IntSet.singleton (length stmts))
                assertEqual (BSC.unpack sql) expected (map (unStatementId . stmtId) kept)
        , testCase "DuckDB prepared session definitions and rebound source generations survive slicing" $ do
            let check statements required excluded = do
                    let sql = BSC.unlines statements
                    parsed <- parseOrFail DuckDB sql
                    let units = parsedUnits parsed
                        stmts = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL
                                sql
                                stmts
                                (buildRelaxedGraph session stmts graph)
                                SliceBackward
                                (IntSet.singleton (length statements))
                        ids = map (unStatementId . stmtId) kept
                    assertBool (show ids) (all (`elem` ids) required && all (`notElem` ids) excluded)
            check
                [ "CREATE TABLE src AS SELECT 11 i;"
                , "CREATE TABLE noise(j INT);"
                , "PREPARE unused AS SELECT 101;"
                , "PREPARE p AS SELECT i FROM src;"
                , "SELECT 100;"
                , "DROP TABLE src;"
                , "CREATE TABLE src AS SELECT 37 i;"
                , "EXECUTE p;"
                ]
                [1, 4, 6, 7, 8]
                [2, 3, 5]
            check
                ["CREATE MACRO answer() AS 41;", "PREPARE p AS SELECT ?;", "EXECUTE p(answer());"]
                [1, 2, 3]
                []
            check ["PREPARE p AS SELECT 41;", "PREPARE p AS SELECT missing_col;", "EXECUTE p;"] [1, 2, 3] []
            check ["PREPARE p AS SELECT 41;", "BEGIN;", "DEALLOCATE p;", "ROLLBACK;", "EXECUTE p;"] [1, 3, 5] []
            check
                [ "CREATE TABLE dst(i INT);"
                , "PREPARE p AS INSERT INTO dst VALUES(?);"
                , "EXECUTE p(41);"
                , "SELECT sum(i) FROM dst;"
                ]
                [1 .. 4]
                []
            let sq = "CREATE SEQUENCE s START 41;"
                tick = "CREATE MACRO tick() AS nextval('s');"
                prep = "PREPARE p AS SELECT tick();"
                curr = "SELECT currval('s');"
            check [sq, tick, prep, "EXECUTE p;", curr] [1 .. 5] []
            check [sq, tick, prep, curr] [1, 4] [2, 3]
        , testCase "DuckDB repeated prepared replacements do not create quadratic direct edges" $ do
            let n = 256
                sql =
                    BSC.unlines
                        (concat [["PREPARE p AS SELECT " <> BSC.pack (show i) <> ";", "EXECUTE p;"] | i <- [1 .. n]])
            parsed <- parseOrFail DuckDB sql
            let units = parsedUnits parsed
                stmts = map unitStatement units
                session = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint session units
                relaxed = buildRelaxedGraph session stmts graph
                count = graphEdgeCount relaxed
                (kept, _) = staticSliceSQL sql stmts relaxed SliceBackward (IntSet.singleton (2 * n))
            assertBool ("direct edges: " ++ show count) (count < 4 * n)
            assertBool
                "definition chain still reaches first and latest events"
                (all (\i -> StatementId i `elem` map stmtId kept) [1, 2 * n - 1, 2 * n])
        , testCase "MariaDB examination budgets keep physical histories through views" $ do
            let setup =
                    [ "CREATE TABLE noise(i INT);"
                    , "CREATE TABLE t(id INT PRIMARY KEY,i INT) ENGINE=InnoDB;"
                    , "INSERT INTO t VALUES (1,11),(2,22),(3,33);"
                    , "CREATE VIEW v AS SELECT i FROM t;"
                    ]
                update = "UPDATE t SET id=9 WHERE id=1;"
                check rows want = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail MariaDB sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        relaxed = buildRelaxedGraph session statements graph
                        (kept, _) = staticSliceSQL sql statements relaxed SliceBackward (IntSet.singleton (length rows))
                    assertEqual "all statements parsed" (replicate (length rows) Nothing) (map unitParseError units)
                    assertEqual (show rows) want (map (unStatementId . stmtId) kept)
            check (setup ++ [update, "SELECT i FROM v LIMIT ROWS EXAMINED 1;"]) [2 .. 6]
            check
                (setup ++ ["CREATE VIEW w AS SELECT i FROM v;", update, "SELECT i FROM w LIMIT ROWS EXAMINED 2;"])
                [2 .. 7]
            check (setup ++ [update, "SELECT i FROM v ORDER BY i;"]) [2, 3, 4, 6]
        , testCase "MariaDB sequence spellings do not acquire MariaDB effects in other dialects" $ do
            let mariaEffect = \case
                    AdvanceMariaSequenceOp {} -> True
                    ReadMariaSequencePreviousOp {} -> True
                    _ -> False
            forM_ [MariaDB, MySQL, PostgreSQL, DuckDB, SQLite, ClickHouse] \dialect ->
                forM_ ["NEXT VALUE FOR s", "PREVIOUS VALUE FOR s", "NEXTVAL(s)", "LASTVAL(s)"] \expr -> do
                    parsed <- parseOrFail dialect ("SELECT " <> expr <> ";")
                    let ops = concatMap (maybe [] (factOps . factSemantics) . unitFacts) (parsedUnits parsed)
                    assertEqual (show dialect <> ": " <> BSC.unpack expr) (dialect == MariaDB) (any mariaEffect ops)
        , testCase "MySQL MERGE storage routes preserve live reads and member writes, not ordinary engines" $ do
            let a = "CREATE TABLE a(x INT) ENGINE=MyISAM;"
                ordinary = "CREATE TABLE m(x INT) ENGINE=MyISAM;"
                route = "CREATE TABLE m(x INT) ENGINE=MRG_MyISAM UNION=(a) INSERT_METHOD=FIRST;"
                insertM = "INSERT INTO m VALUES(7);"
                countA = "SELECT COUNT(*) FROM a;"
                check dialect rows root want = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        relaxed = buildRelaxedGraph session statements graph
                        (kept, _) = staticSliceSQL sql statements relaxed SliceBackward (IntSet.singleton root)
                    assertBool "all statements modeled by the parser" (not (any (isJust . unitParseError) units))
                    assertEqual (show rows) want (map (unStatementId . stmtId) kept)
            forM_ [MySQL, MariaDB] \d -> do
                check d [a, route, insertM, countA] 4 [1 .. 4]
                check d [a, route, "INSERT INTO a VALUES(7);", "SELECT * FROM m;"] 4 [1 .. 4]
                check
                    d
                    [a, ordinary, "ALTER TABLE m ENGINE=MERGE UNION=(a) INSERT_METHOD LAST;", insertM, countA]
                    5
                    [1 .. 5]
                let implicit = "CREATE TABLE m(x INT) UNION=(a) INSERT_METHOD=LAST;"
                check d [a, "SET SESSION default_storage_engine=MERGE;", implicit, insertM, countA] 5 [1 .. 5]
                check d [a, countA, route, insertM] 2 [1, 2]
                forM_
                    [ordinary, "CREATE TABLE m(x INT) ENGINE=InnoDB;", "CREATE TABLE m(x INT) ENGINE=MyISAM UNION=(a);"]
                    \table ->
                        check d [a, table, insertM, countA] 4 [1, 4]
                let unknown = "CREATE TABLE m(x INT) ENGINE=nosuchengine UNION=(a) INSERT_METHOD=LAST;"
                check
                    d
                    [ a
                    , "SET SESSION default_storage_engine=MERGE;"
                    , "SET SESSION sql_mode='';"
                    , unknown
                    , insertM
                    , countA
                    ]
                    6
                    [1 .. 6]
        , testCase "MySQL-family ON UPDATE columns retain possible implicit writes" $ do
            let table = "CREATE TABLE t(x INT, c TIMESTAMP DEFAULT '2000-01-01' ON UPDATE CURRENT_TIMESTAMP);"
                ordinary = "CREATE TABLE t(x INT, c TIMESTAMP DEFAULT '2000-01-01');"
                insertT = "INSERT INTO t(x) VALUES(1);"
                updateT = "UPDATE t SET x=2;"
                readC = "SELECT c FROM t;"
                check dialect rows want = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        relaxed = buildRelaxedGraph session statements graph
                        (kept, _) = staticSliceSQL sql statements relaxed SliceBackward (IntSet.singleton (length rows))
                    assertBool "all statements modeled by the parser" (not (any (isJust . unitParseError) units))
                    assertEqual (show rows) want (map (unStatementId . stmtId) kept)
            forM_ [MySQL, MariaDB] \d -> do
                check d [table, insertT, updateT, readC] [1 .. 4]
                check d [table, insertT, updateT, updateT, readC] [1 .. 5]
                check d [ordinary, insertT, updateT, readC] [1, 2, 4]
        , testCase "MariaDB previous sequence value follows NEXT and executed defaults only" $ do
            let def = "CREATE SEQUENCE s START WITH 70 CACHE 1;"
                unrelated = "CREATE TABLE noise(i INT);"
                advance = "SELECT NEXT VALUE FOR s;"
                lastValue = "SELECT LASTVAL(s);"
                table = "CREATE TABLE t(i BIGINT DEFAULT NEXT VALUE FOR s);"
                insertDefault = "INSERT INTO t VALUES ();"
                slice statements = do
                    let sql = BSC.unlines statements
                    parsed <- parseOrFail MariaDB sql
                    let units = parsedUnits parsed
                        stmts = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL
                                sql
                                stmts
                                (buildRelaxedGraph session stmts graph)
                                SliceBackward
                                (IntSet.singleton (length stmts))
                    assertEqual
                        "frontend parses every statement"
                        (replicate (length statements) Nothing)
                        (map unitParseError units)
                    pure (map (unStatementId . stmtId) kept)
                check statements expected = assertEqual (BSC.unpack (BSC.unlines statements)) expected =<< slice statements
            check [def, unrelated, advance, "SELECT SETVAL(s,99);", lastValue] [1, 3, 5]
            check [def, unrelated, table, insertDefault, lastValue] [1, 3, 4, 5]
            check [def, unrelated, table, "INSERT INTO t VALUES (17);", lastValue] [1, 5]
            let copy = "CREATE TABLE u LIKE t;"
                copiedInsert = "INSERT INTO u VALUES ();"
            check [def, unrelated, table, copy, copiedInsert, lastValue] [1, 3, 4, 5, 6]
            check [def, table, copy, "INSERT INTO u VALUES (17);", lastValue] [1, 5]
            check [def, table, copy, "CREATE TABLE v LIKE u;", "INSERT INTO v VALUES ();", lastValue] [1 .. 6]
            check [def, table, "INSERT INTO t VALUES (17);", "UPDATE t SET i=DEFAULT;", lastValue] [1 .. 5]
            check
                [def, table, copy, "INSERT INTO u VALUES (17);", "UPDATE u SET i=DEFAULT;", lastValue]
                [1 .. 6]
            check [def, "CREATE VIEW v AS SELECT NEXT VALUE FOR s AS i;", lastValue] [1, 3]
            let failedAlter = "ALTER TABLE t ALTER i SET DEFAULT NEXT VALUE FOR missing;"
            stillUsesOld <- slice [def, table, failedAlter, insertDefault, lastValue]
            assertBool "a failing ALTER may leave the previous default active" (4 `elem` stillUsesOld)
            let afterDefault expr = slice [def, table, "ALTER TABLE t ALTER i SET DEFAULT " <> expr <> ";", insertDefault, lastValue]
            missingColumn <- afterDefault "missing_column"
            assertBool "a rejected default column leaves the old NEXT active" (4 `elem` missingColumn)
            forM_ ["(i+1)", "(LAST_INSERT_ID())", "9999999999999999999999999999999999999999999", "'invalid'"] \invalid -> do
                retained <- afterDefault invalid
                assertBool "a failed expression or conversion leaves the old default possible" (4 `elem` retained)
            explicit <-
                slice [def, table, "ALTER TABLE t ALTER i SET DEFAULT 17;", "INSERT INTO t VALUES (17);", lastValue]
            assertBool "an explicit value cannot invoke the old default" (4 `notElem` explicit)
        , testCase "DuckDB qualified owners retain only their alias's attachment history" $ do
            let attach = "ATTACH ':memory:' AS aux;"
                create = "CREATE TABLE aux.main.t AS SELECT 71 AS i;"
                observation = "SELECT i FROM aux.main.t;"
                check statements expected = do
                    let sql = BSC.unlines statements
                    parsed <- parseOrFail DuckDB sql
                    let units = parsedUnits parsed
                        stmts = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL
                                sql
                                stmts
                                (buildRelaxedGraph session stmts graph)
                                SliceBackward
                                (IntSet.singleton (length statements))
                    assertEqual "exact alias events" expected (map (unStatementId . stmtId) kept)
            check ["ATTACH ':memory:' AS ignored;", attach, create, observation] [2, 3, 4]
            check [attach, "BEGIN;", "DETACH aux;", "ROLLBACK;", attach, create, observation] [1 .. 7]
            check [attach, "CREATE TABLE aux.t AS SELECT 71 AS i;", "SELECT i FROM aux.t;"] [1 .. 3]
            forM_
                [ ("CREATE SEQUENCE aux.main.s START 41;", "SELECT nextval('aux.main.s');")
                , ("CREATE TYPE aux.main.colour AS ENUM ('blue','green');", "SELECT 'green'::aux.main.colour;")
                ]
                $ \(define, observe) ->
                    check ["ATTACH ':memory:' AS ignored;", attach, define, observe] [2, 3, 4]
            check [attach, "BEGIN;", attach, "COMMIT;", create, observation] [1 .. 6]
            check [attach, "USE aux;", "DETACH aux;", create, observation] [1 .. 5]
            forM_ ["SET schema='aux.main';", "SET search_path='aux.main';"] $ \setter ->
                check [attach, setter, "DETACH aux;", create, observation] [1 .. 5]
            check
                [ attach
                , "SET search_path='aux.main';"
                , "SET schema='missing.main';"
                , "DETACH aux;"
                , create
                , observation
                ]
                [1 .. 6]
            check ["ATTACH '/missing/db' AS aux (READ_ONLY);", attach, create, observation] [1 .. 4]
            check
                [ "ATTACH 'd.db' AS old;"
                , "CREATE TABLE old.t AS SELECT 41 k;"
                , "CREATE TABLE unrelated(k INT);"
                , "DETACH old;"
                , "ATTACH './d.db' AS fresh;"
                , "SELECT k FROM fresh.t;"
                ]
                [1, 2, 4, 5, 6]
            check
                [ "ATTACH 'd.db' AS old;"
                , "CREATE TYPE old.main.colour AS ENUM ('green');"
                , "DETACH old;"
                , "ATTACH './d.db';"
                , "SELECT 'green'::d.main.colour;"
                ]
                [1 .. 5]
            check
                [ "ATTACH 'd.db' AS old;"
                , "CREATE TABLE old.t AS SELECT 41 k;"
                , "DETACH old;"
                , "BEGIN;"
                , "ATTACH './d.db';"
                , "ROLLBACK;"
                , "SELECT k FROM d.main.t;"
                ]
                [1 .. 7]

            check
                ["CREATE SCHEMA aux;", "CREATE TABLE aux.t AS SELECT 41 AS i;", "SELECT i FROM aux.t;"]
                [1 .. 3]
        , testCase "PostgreSQL rewrite rules retain firing statements and bound action inputs" $ do
            let tab = "CREATE TABLE t(i int);"
                hist = "CREATE TABLE hist(i int);"
                rule = "CREATE RULE r AS ON INSERT TO t DO ALSO INSERT INTO hist VALUES(NEW.i);"
                ins = "INSERT INTO t VALUES(41);"
                obs = "SELECT sum(i) FROM hist;"
                remove = "DROP RULE r ON t;"
                routed body =
                    let rows = ["CREATE TABLE unrelated(i int);", tab, hist] ++ body ++ [obs]
                     in (rows, [2 .. length rows])
                onInsert action = "CREATE RULE r AS ON INSERT TO t " <> action <> ";"
                lookupRule = onInsert "DO INSTEAD INSERT INTO hist SELECT NEW.i+x.i FROM lookup x"
                cases =
                    [ ([tab, hist, rule, ins, obs], [1 .. 5])
                    ,
                        (
                            [ tab
                            , "CREATE TABLE hist(i oid);"
                            , "CREATE RULE r AS ON DELETE TO t DO ALSO INSERT INTO hist VALUES (OLD.tableoid);"
                            , ins
                            , "DELETE FROM t;"
                            , "SELECT count(*) FROM hist;"
                            ]
                        , [1 .. 6]
                        )
                    , ([tab, hist, ins, obs], [2, 4])
                    , ([tab, hist, rule, ins, remove, "INSERT INTO t VALUES(7);", obs], [1, 2, 3, 4, 7])
                    , ([tab, hist, rule, "BEGIN;", remove, "ROLLBACK;", ins, obs], [1 .. 8])
                    ,
                        ( [tab, hist, rule, "ALTER TABLE hist RENAME TO audit;", hist, ins, "SELECT sum(i) FROM audit;"]
                        , [1, 2, 3, 4, 6, 7]
                        )
                    ,
                        (
                            [ tab
                            , hist
                            , rule
                            , "CREATE OR REPLACE RULE r AS ON INSERT TO t DO ALSO INSERT INTO missing VALUES(NEW.i);"
                            , ins
                            , obs
                            ]
                        , [1 .. 6]
                        )
                    ,
                        (
                            [ tab
                            , hist
                            , rule
                            , "CREATE OR REPLACE RULE r AS ON INSERT TO t DO ALSO INSERT INTO hist VALUES(NEW.nope);"
                            , ins
                            , obs
                            ]
                        , [1 .. 6]
                        )
                    ,
                        (
                            [ tab
                            , hist
                            , rule
                            , "CREATE OR REPLACE RULE r AS ON INSERT TO t DO ALSO INSERT INTO hist(nope) VALUES(NEW.i);"
                            , ins
                            , obs
                            ]
                        , [1 .. 6]
                        )
                    ]
                insertActions =
                    [ routed [onInsert action, ins]
                    | action <-
                        [ "DO INSTEAD INSERT INTO hist VALUES(NEW.i)"
                        , "WHERE NEW.i > 0 DO ALSO INSERT INTO hist VALUES(NEW.i)"
                        , "WHERE NEW.i < 0 DO ALSO INSERT INTO hist VALUES(NEW.i)"
                        , "DO INSTEAD INSERT INTO hist VALUES(NEW.i+1)"
                        ]
                    ]
                mutations =
                    [ routed ["INSERT INTO hist VALUES(0);", onInsert action, ins]
                    | action <-
                        [ "DO INSTEAD UPDATE hist SET i=NEW.i"
                        , "WHERE NEW.i > 0 DO ALSO DELETE FROM hist WHERE i=0"
                        , "WHERE NEW.i < 0 DO ALSO DELETE FROM hist"
                        ]
                    ]
                routes =
                    [ routed ["CREATE TABLE lookup(i int);", lookupRule, "INSERT INTO lookup VALUES(1);", ins]
                    , routed
                        [ "CREATE TABLE lookup(i int);"
                        , "CREATE TABLE second(i int);"
                        , lookupRule
                        , "CREATE RULE other AS ON INSERT TO t DO ALSO INSERT INTO hist SELECT NEW.i+x.i FROM second x;"
                        , "INSERT INTO lookup VALUES(1);"
                        , "INSERT INTO second VALUES(2);"
                        , ins
                        ]
                    , routed
                        [ "CREATE TABLE lookup(i int);"
                        , lookupRule
                        , "ALTER TABLE lookup RENAME TO moved;"
                        , "INSERT INTO moved VALUES(1);"
                        , ins
                        ]
                    , routed
                        [ "CREATE VIEW v AS SELECT * FROM t;"
                        , "CREATE RULE r AS ON INSERT TO v DO INSTEAD INSERT INTO hist VALUES(NEW.i);"
                        , "INSERT INTO v VALUES(41);"
                        ]
                    , routed
                        [ "CREATE TABLE mid(i int);"
                        , onInsert "DO INSTEAD INSERT INTO mid VALUES(NEW.i)"
                        , "CREATE RULE r AS ON INSERT TO mid DO INSTEAD INSERT INTO hist VALUES(NEW.i);"
                        , ins
                        ]
                    ]
                -- Firing replays the action's default evaluation and the
                -- history sensitivity of its bound reads.
                effects =
                    [ routedTo
                        "SELECT c FROM hist;"
                        [ "CREATE TABLE hist(c text);"
                        , "CREATE TABLE lookup(i int);"
                        , "INSERT INTO lookup VALUES(1);"
                        , onInsert "DO ALSO INSERT INTO hist SELECT x.ctid::text FROM lookup x"
                        , "BEGIN;"
                        , "UPDATE lookup SET i=2;"
                        , "ROLLBACK;"
                        , "UPDATE lookup SET i=3;"
                        , ins
                        ]
                    , routedTo
                        "SELECT last_value FROM s;"
                        [ "CREATE SEQUENCE s;"
                        , "CREATE TABLE hist(i bigint DEFAULT pg_catalog.nextval('s'::regclass));"
                        , onInsert "DO ALSO INSERT INTO hist DEFAULT VALUES"
                        , ins
                        ]
                    ]
                routedTo final body =
                    let rows = ["CREATE TABLE unrelated(i int);", tab] ++ body ++ [final]
                     in (rows, [2 .. length rows])
            forM_ (effects ++ cases ++ insertActions ++ mutations ++ routes) $ \(statements, expected) -> do
                let sql = BSC.unlines statements
                parsed <- parseOrFail PostgreSQL sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    relaxed = buildRelaxedGraph session stmts graph
                    (kept, _) = staticSliceSQL sql stmts relaxed SliceBackward (IntSet.singleton (length stmts))
                assertEqual (BSC.unpack sql) (replicate (length statements) Nothing) (map unitParseError units)
                assertEqual (BSC.unpack sql) expected (map (unStatementId . stmtId) kept)
        , testCase "other dialects reject the PostgreSQL named portal command grammar" $ do
            forM_ [MySQL, MariaDB, DuckDB, SQLite, ClickHouse] $ \dialect ->
                forM_ ["DECLARE c CURSOR FOR SELECT 1;", "FETCH FROM c;", "MOVE NEXT FROM c;", "CLOSE c;"] $ \sql -> do
                    parsed <- parseOrFail dialect sql
                    assertEqual
                        (show dialect ++ ": " ++ BSC.unpack sql)
                        [True]
                        (map (isJust . unitParseError) (parsedUnits parsed))
        , testCase "PostgreSQL SCROLL cursor retains MOVE across savepoint rollback" $ do
            let sql =
                    BSC.unlines
                        [ "BEGIN;"
                        , "DECLARE c SCROLL CURSOR FOR SELECT i FROM generate_series(1,3)i;"
                        , "FETCH NEXT FROM c;"
                        , "SAVEPOINT s;"
                        , "MOVE NEXT FROM c;"
                        , "ROLLBACK TO s;"
                        , "FETCH NEXT FROM c;"
                        ]
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                statements = map unitStatement units
                session = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint session units
                (kept, _) =
                    staticSliceSQL
                        sql
                        statements
                        (buildRelaxedGraph session statements graph)
                        SliceBackward
                        (IntSet.singleton 7)
            assertEqual "recognized grammar" (replicate 7 Nothing) (map unitParseError units)
            assertEqual "position survives rollback" [1 .. 7] (map (unStatementId . stmtId) kept)
        , testCase "PostgreSQL cursor histories preserve held snapshots, savepoint positions and CLOSE" $ do
            let cases =
                    [
                        [ "BEGIN;"
                        , "DECLARE c CURSOR FOR SELECT 1;"
                        , "SAVEPOINT s;"
                        , "MOVE FORWARD 2 FROM c;"
                        , "ROLLBACK TO s;"
                        , "FETCH FROM c;"
                        ]
                    ,
                        [ "BEGIN;"
                        , "DECLARE c CURSOR WITH HOLD FOR SELECT 1;"
                        , "COMMIT;"
                        , "BEGIN;"
                        , "SAVEPOINT s;"
                        , "CLOSE c;"
                        , "ROLLBACK TO s;"
                        , "FETCH FROM c;"
                        ]
                    , ["BEGIN;", "SAVEPOINT s;", "DECLARE c CURSOR FOR SELECT 1;", "ROLLBACK TO s;", "FETCH FROM c;"]
                    ,
                        [ "CREATE TABLE t(i int);"
                        , "INSERT INTO t VALUES(1);"
                        , "BEGIN;"
                        , "DECLARE c CURSOR WITH HOLD FOR SELECT i FROM t;"
                        , "INSERT INTO t VALUES(2);"
                        , "COMMIT;"
                        , "FETCH ALL FROM c;"
                        ]
                    ]
            forM_ cases $ \statements -> do
                let sql = BSC.unlines ("SELECT 42;" : statements)
                parsed <- parseOrFail PostgreSQL sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    relaxed = buildRelaxedGraph session stmts graph
                    (kept, _) = staticSliceSQL sql stmts relaxed SliceBackward (IntSet.singleton (length stmts))
                assertEqual (BSC.unpack sql) [2 .. length stmts] (map (unStatementId . stmtId) kept)
        , testCase "FETCH, MOVE and WITH HOLD commit may evaluate a deferred cursor sequence" $ do
            forM_ ["FETCH FROM c;", "MOVE FORWARD 1 FROM c;", "COMMIT;"] $ \action -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SEQUENCE s;"
                            , "BEGIN;"
                            , "DECLARE c CURSOR WITH HOLD FOR SELECT nextval('s') FROM generate_series(1,3);"
                            , action
                            , "SELECT currval('s');"
                            ]
                parsed <- parseOrFail PostgreSQL sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    sess = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint sess units
                    (kept, _) = staticSliceSQL sql stmts (buildRelaxedGraph sess stmts graph) SliceBackward (IntSet.singleton 5)
                assertEqual (BSC.unpack sql) [1 .. 5] (map (unStatementId . stmtId) kept)
        , testCase "a deferred cursor view can consume a sequence without naming it at DECLARE" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SEQUENCE s;"
                        , "CREATE VIEW v AS SELECT nextval('s') AS n;"
                        , "BEGIN;"
                        , "DECLARE c CURSOR FOR SELECT n FROM v;"
                        , "FETCH NEXT FROM c;"
                        , "SELECT currval('s');"
                        ]
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                stmts = map unitStatement units
                sess = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint sess units
                (kept, _) = staticSliceSQL sql stmts (buildRelaxedGraph sess stmts graph) SliceBackward (IntSet.singleton 6)
            assertEqual
                "includes declaring and fetching from the stored view"
                [1 .. 6]
                (map (unStatementId . stmtId) kept)
        , testCase "DuckDB possible default consumption remains visible after a failed single-name switch" $ do
            forM_ ["USE absent;", "SET schema=absent;", "SET search_path='absent';"] $ \switch -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA ns;"
                            , "CREATE SEQUENCE ns.s START 5;"
                            , "CREATE TABLE ns.t(i INT DEFAULT nextval('ns.s'));"
                            , "ATTACH ':memory:' AS aux;"
                            , "CREATE TABLE aux.main.t(i INT DEFAULT 99);"
                            , "USE ns;"
                            , switch
                            , "INSERT INTO t DEFAULT VALUES;"
                            , "SELECT nextval('memory.ns.s');"
                            ]
                parsed <- parseOrFail DuckDB sql
                let units = parsedUnits parsed
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL
                            sql
                            (map unitStatement units)
                            (buildRelaxedGraph session (map unitStatement units) graph)
                            SliceBackward
                            (IntSet.singleton 9)
                assertBool
                    "sequence may be advanced by the original insertion"
                    (8 `elem` map (unStatementId . stmtId) kept)
        , testCase "DuckDB schema definitions are keyed by the active database" $ do
            let sql =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS aux;"
                        , "USE aux.main;"
                        , "CREATE SCHEMA ns;"
                        , "USE memory.main;"
                        , "CREATE SCHEMA ns;"
                        , "USE memory.ns;"
                        ]
            parsed <- parseOrFail DuckDB sql
            let (graph, barriers, _, _) = analyzeStatementsForLint (parsedInitialSession parsed) (parsedUnits parsed)
                deps = Map.findWithDefault Set.empty (StatementId 6) (graphEdges graph)
            assertBool
                "USE binds memory.ns, not aux.ns"
                (Set.member (StatementId 5) deps && Set.notMember (StatementId 3) deps)
            assertBool
                "CREATE in a different database does not collide"
                (null (Map.findWithDefault [] (StatementId 5) barriers))
        , testCase "DuckDB possible schema creation remains visible to qualified selectors" $ do
            forM_ [("USE memory;", "USE memory.fresh;"), ("USE beta;", "USE beta.fresh;")] $ \(change, select) -> do
                let sql =
                        BSC.unlines
                            [ "ATTACH ':memory:' AS aux;"
                            , "ATTACH ':memory:' AS beta;"
                            , "USE aux.main;"
                            , change
                            , "CREATE SCHEMA fresh;"
                            , select
                            ]
                parsed <- parseOrFail DuckDB sql
                let (graph, _, _, _) = analyzeStatementsForLint (parsedInitialSession parsed) (parsedUnits parsed)
                assertBool "schema owner has to include the possible new database" $
                    Set.member (StatementId 5) (Map.findWithDefault Set.empty (StatementId 6) (graphEdges graph))
        , testCase "DuckDB rejected selector retains the previous explicit catalog owner" $ do
            forM_ ["USE missing;", "SET schema=missing;", "SET search_path='missing';"] $ \selector -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE main.t(i INT);"
                            , "ATTACH ':memory:' AS aux;"
                            , "CREATE TABLE aux.main.t(i INT);"
                            , "USE aux.main;"
                            , selector
                            , "INSERT INTO t VALUES(7);"
                            , "SELECT i FROM aux.main.t;"
                            ]
                parsed <- parseOrFail DuckDB sql
                let units = parsedUnits parsed
                    session = parsedInitialSession parsed
                    stmts = map unitStatement units
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 7)
                assertBool
                    "possible writer sticks to previously explicit owner"
                    (6 `elem` map (unStatementId . stmtId) kept)
        , testCase "DuckDB qualified observations retain a producer created after an uncertain switch" $ do
            forM_ [("USE absent;", "SELECT i FROM ns.x;"), ("USE aux;", "SELECT i FROM aux.main.x;")] $ \(selector, root) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA ns;"
                            , "ATTACH ':memory:' AS aux;"
                            , "USE ns;"
                            , selector
                            , "CREATE TABLE x AS SELECT 41 AS i;"
                            , root
                            ]
                parsed <- parseOrFail DuckDB sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 6)
                assertBool
                    "qualified read keeps the provisional creation"
                    (5 `elem` map (unStatementId . stmtId) kept)
        , testCase "DuckDB a sole known candidate survives mutation against a missing alternate owner" $ do
            forM_ ["DELETE FROM t;", "DROP TABLE IF EXISTS t;"] $ \mutation -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA ns;"
                            , "CREATE TABLE ns.t(i INT);"
                            , "INSERT INTO ns.t VALUES(41);"
                            , "ATTACH ':memory:' AS aux;"
                            , "USE ns;"
                            , "USE aux;"
                            , mutation
                            , "SELECT i FROM memory.ns.t;"
                            ]
                parsed <- parseOrFail DuckDB sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 8)
                assertBool
                    "keep prior row and possible mutation"
                    (all (\k -> k `elem` map (unStatementId . stmtId) kept) [2, 3, 7, 8])
        , testCase "DuckDB writes through an uncertain switch retain both possible table histories" $ do
            forM_ [("USE absent;", "SELECT i FROM ns.t;"), ("USE aux;", "SELECT i FROM aux.main.t;")] $ \(selector, root) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA ns;"
                            , "CREATE TABLE ns.t(i INT);"
                            , "ATTACH ':memory:' AS aux;"
                            , "CREATE TABLE aux.main.t(i INT);"
                            , "USE ns;"
                            , selector
                            , "INSERT INTO t VALUES (41);"
                            , root
                            ]
                parsed <- parseOrFail DuckDB sql
                let units = parsedUnits parsed
                    stmts = map unitStatement units
                    session = parsedInitialSession parsed
                    (graph, _, _, _) = analyzeStatementsForLint session units
                    (kept, _) =
                        staticSliceSQL sql stmts (buildRelaxedGraph session stmts graph) SliceBackward (IntSet.singleton 8)
                assertBool
                    "possible writer is not discarded as an ambiguous mutation"
                    (7 `elem` map (unStatementId . stmtId) kept)
        , testCase "forward object slice finds downstream views and queries" $ do
            let sql =
                    "CREATE TABLE users (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE orders (id INT, user_id INT REFERENCES users(id));\n"
                        <> "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                        <> "SELECT * FROM v_orders;\n"
                        <> "CREATE TABLE unrelated (x INT);\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                stmts = map unitStatement units
                initSess = parsedInitialSession parsed
                (graph, _, _, _) = analyzeStatementsForLint initSess units
                relaxed = buildRelaxedGraph initSess stmts graph
            roots <- either (assertFailure . show) pure (selectObjectStatements PostgreSQL ["orders"] relaxed)
            let (kept, _) = staticSliceSQL sql stmts relaxed SliceForward roots
            assertEqual "keeps orders, view, and query" [2, 3, 4] (map (unStatementId . stmtId) kept)
        , testCase "line selection matches multi-line statements and rejects blank or out-of-range lines" $ do
            let sql =
                    "-- leading comment\n"
                        <> "CREATE TABLE a (\n"
                        <> "  id INT\n"
                        <> ");\n"
                        <> "\n"
                        <> "SELECT id\n"
                        <> "FROM a;\n"
            parsed <- parseOrFail PostgreSQL sql
            let stmts = map unitStatement (parsedUnits parsed)
            assertEqual
                "line 3 selects CREATE TABLE a"
                (Right (IntSet.singleton 1))
                (selectLineStatements sql [3] stmts)
            assertEqual
                "line 7 selects SELECT"
                (Right (IntSet.singleton 2))
                (selectLineStatements sql [7] stmts)
            assertEqual "blank line 5 fails" (Left [5]) (selectLineStatements sql [5] stmts)
            assertEqual "comment line 1 fails" (Left [1]) (selectLineStatements sql [1] stmts)
            assertEqual "out-of-range line 99 fails" (Left [99]) (selectLineStatements sql [99] stmts)
        , testCase "object matching respects dialect case folding, schema qualification, and backticks" $ do
            let pgSQL =
                    "CREATE SCHEMA s1; CREATE SCHEMA s2;\n"
                        <> "CREATE TABLE s1.Orders (id INT);\n"
                        <> "CREATE TABLE s2.orders (id INT);\n"
            pgParsed <- parseOrFail PostgreSQL pgSQL
            let (pgGraph, _, _, _) = analyzeStatementsForLint (parsedInitialSession pgParsed) (parsedUnits pgParsed)
            assertEqual
                "PG folds unquoted Orders to orders and matches schema-qualified target"
                (Right (IntSet.singleton 3))
                (selectObjectStatements PostgreSQL ["S1.ORDERS"] pgGraph)
            assertEqual
                "unmatched schema fails explicitly"
                (Left ["s3.orders"])
                (selectObjectStatements PostgreSQL ["s3.orders"] pgGraph)

            let mySQL = "CREATE TABLE `orders` (`id` INT);\n"
            myParsed <- parseOrFail MySQL mySQL
            let (myGraph, _, _, _) = analyzeStatementsForLint (parsedInitialSession myParsed) (parsedUnits myParsed)
            assertEqual
                "MySQL accepts backtick-quoted object names"
                (Right (IntSet.singleton 1))
                (selectObjectStatements MySQL ["`orders`"] myGraph)

            let chSQL =
                    "CREATE TABLE Events (id Int64) ENGINE = MergeTree ORDER BY id;\n"
                        <> "CREATE TABLE events (id Int64) ENGINE = MergeTree ORDER BY id;\n"
            chParsed <- parseOrFail ClickHouse chSQL
            let (chGraph, _, _, _) = analyzeStatementsForLint (parsedInitialSession chParsed) (parsedUnits chParsed)
            assertEqual
                "ClickHouse preserves identifier case"
                (Right (IntSet.singleton 1))
                (selectObjectStatements ClickHouse ["Events"] chGraph)
        , testCase "qualified object selectors follow the live namespace and exclude readers" $ do
            let check dialect sql cases = do
                    parsed <- parseOrFail dialect sql
                    let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                    forM_ cases \(selector, ids) ->
                        assertEqual
                            (BSC.unpack sql ++ " --object " ++ T.unpack selector)
                            (if null ids then Left [selector] else Right (IntSet.fromList ids))
                            (selectObjectStatements dialect [selector] graph)
            check
                PostgreSQL
                "CREATE SCHEMA app; CREATE TABLE users(id INT); SET search_path TO app; CREATE TABLE users(id INT); INSERT INTO users SELECT id FROM public.users; SET search_path TO public; ALTER TABLE users ADD COLUMN login TEXT; DROP TABLE users;"
                [ ("public.users", [2, 7, 8])
                , ("app.users", [4, 5])
                , ("users", [2, 4, 5, 7, 8])
                , ("other.users", [])
                ]
            check
                PostgreSQL
                "CREATE TABLE users(id INT); CREATE TEMP TABLE users(id INT); INSERT INTO users VALUES (1); DROP TABLE users; INSERT INTO users VALUES (2);"
                [("pg_temp.users", [2, 3, 4]), ("public.users", [1, 5])]
            check
                PostgreSQL
                "CREATE SCHEMA app; SET search_path TO app, public; CREATE TABLE public.users(id INT); INSERT INTO users VALUES (1); ALTER TABLE users RENAME TO members;"
                [("public.users", [3, 4, 5]), ("public.members", [5]), ("app.users", []), ("app.members", [])]
            check
                SQLite
                "CREATE TABLE users(id INT); CREATE TEMP TABLE users(id INT); INSERT INTO users VALUES (1); INSERT INTO main.users VALUES (2);"
                [("main.users", [1, 4]), ("temp.users", [2, 3])]
            check
                DuckDB
                "CREATE TABLE users(id INT); INSERT INTO users VALUES (1); CREATE VIEW v AS SELECT * FROM users;"
                [("main.users", [1, 2]), ("main.v", [3])]
            check
                MySQL
                "USE app; CREATE TABLE users(id INT); USE archive; CREATE TABLE users(id INT);"
                [("app.users", [2]), ("archive.users", [4])]
        , testCase "MySQL implicit DDL commit warns inside BEGIN and autocommit=0, not for temporary tables" $ do
            let sql =
                    "BEGIN;\n"
                        <> "CREATE TEMPORARY TABLE tmp (x INT);\n"
                        <> "DROP TEMPORARY TABLE tmp;\n"
                        <> "CREATE TABLE real_t (x INT);\n"
                        <> "ROLLBACK;\n"
                        <> "SET autocommit = 0;\n"
                        <> "CREATE TABLE auto_t (x INT);\n"
            parsed <- parseOrFail MySQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, implicitCommits, liveDeps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks MySQL initSess sql units graph implicitCommits liveDeps
                commits = filter ((== "implicit-ddl-commit") . findingCode) (lintFindings report)
            assertEqual
                "only non-temporary DDL inside active tx/autocommit=0 triggers implicit commit"
                [(4, [1]), (7, [])]
                [ (locStatement (findingLocation f), map locStatement (findingRelatedLocations f))
                | f <- commits
                ]
            assertBool
                "all implicit commits are warnings"
                (all ((== SeverityWarning) . findingSeverity) commits)

            let pgSQL = "BEGIN;\nCREATE TABLE real_t (x INT);\nROLLBACK;\n"
            pgParsed <- parseOrFail PostgreSQL pgSQL
            let pgUnits = parsedUnits pgParsed
                pgInit = parsedInitialSession pgParsed
                (pgGraph, _, pgImplicit, pgLive) = analyzeStatementsForLint pgInit pgUnits
                pgReport = analyzeStaticRisks PostgreSQL pgInit pgSQL pgUnits pgGraph pgImplicit pgLive
            assertBool
                "PostgreSQL transactional DDL never reports implicit-ddl-commit"
                (not (any ((== "implicit-ddl-commit") . findingCode) (lintFindings pgReport)))
        , testCase "lint reports live prior view and FK dependents on DROP and ALTER DROP COLUMN" $ do
            let sql =
                    "CREATE TABLE users (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE orders (id INT PRIMARY KEY, user_id INT REFERENCES users(id));\n"
                        <> "CREATE VIEW v_user_orders AS SELECT u.id, o.id AS order_id FROM users u JOIN orders o ON u.id = o.user_id;\n"
                        <> "DROP TABLE orders;\n"
                        <> "ALTER TABLE users DROP COLUMN id;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, implicitCommits, liveDeps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph implicitCommits liveDeps
                destructive = filter ((== "destructive-ddl") . findingCode) (lintFindings report)
            assertEqual "both DROP and ALTER produce findings" 2 (length destructive)
            case destructive of
                [dropF, alterF] -> do
                    assertEqual "DROP TABLE orders warns" SeverityWarning (findingSeverity dropF)
                    assertBool
                        "DROP TABLE reports public.v_user_orders"
                        (DependentObject DepView "public.v_user_orders" `elem` findingDependents dropF)
                    assertEqual "ALTER TABLE users DROP COLUMN id warns" SeverityWarning (findingSeverity alterF)
                    assertBool
                        "ALTER DROP COLUMN reports public.v_user_orders"
                        (DependentObject DepView "public.v_user_orders" `elem` findingDependents alterF)
                    assertBool
                        "ALTER DROP COLUMN reports referencing foreign key"
                        (any ((== DepForeignKey) . depObjKind) (findingDependents alterF))
                _ -> assertFailure ("expected two destructive-ddl findings, got " ++ show destructive)
        , testCase "SQLite lint distinguishes column-free views from column-dependent views" $ do
            let alter = "ALTER TABLE t DROP COLUMN b;"
            forM_
                [ (SQLite, "COUNT(*) FROM t", alter, [])
                , (SQLite, "COUNT(1) FROM t", alter, [])
                , (SQLite, "COUNT(b) FROM t", alter, ["main.v"])
                , (SQLite, "COUNT(*) FROM t WHERE b IS NOT NULL", alter, ["main.v"])
                , (SQLite, "COUNT(*) FILTER (WHERE b IS NOT NULL) FROM t", alter, ["main.v"])
                , (SQLite, "* FROM t", alter, ["main.v"])
                , (SQLite, "42 FROM t", alter, [])
                , (SQLite, "42 AS b FROM t", alter, [])
                , (SQLite, "42 FROM t", "DROP TABLE t;", ["main.v"])
                , (SQLite, "42 FROM t ORDER BY b", alter, ["main.v"])
                , (SQLite, "42 FROM t WHERE b > 0", alter, ["main.v"])
                , (SQLite, "row_number() OVER (ORDER BY b) FROM t", alter, ["main.v"])
                , (SQLite, "b FROM t", alter, ["main.v"])
                , (SQLite, "a FROM t", alter, [])
                , (SQLite, "random() FROM t", alter, ["main.v"])
                , (SQLite, "WITH x AS (SELECT b FROM t) SELECT b FROM x", alter, ["main.v"])
                , (SQLite, "TRUE FROM t", "ALTER TABLE t DROP COLUMN \"TRUE\";", ["main.v"])
                , (PostgreSQL, "42 FROM t", alter, ["public.v"])
                , (SQLite, "COUNT(*) FROM t", "DROP TABLE t;", ["main.v"])
                , (SQLite, "COUNT(TRUE) FROM t", "ALTER TABLE t DROP COLUMN \"TRUE\";", ["main.v"])
                , (PostgreSQL, "COUNT(*) FROM t", alter, ["public.v"])
                ]
                \(dialect, query, ddl, expected) -> do
                    let body = if BSC.isPrefixOf "WITH " query then query else "SELECT " <> query
                        sql = "CREATE TABLE t(a int, b int, \"TRUE\" int); CREATE VIEW v AS " <> body <> "; " <> ddl
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        initSess = parsedInitialSession parsed
                        (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                        report = analyzeStaticRisks dialect initSess sql units graph commits deps
                    assertEqual
                        "the destructive DDL finding survives even without dependents"
                        [if null expected then SeverityInfo else SeverityWarning]
                        [findingSeverity f | f <- lintFindings report, findingCode f == "destructive-ddl"]
                    assertEqual
                        (show (dialect, query, ddl))
                        expected
                        [name | f <- lintFindings report, DependentObject DepView name <- findingDependents f]
        , testCase "SQLite lint attributes DROP COLUMN to a cross-table trigger read" $ do
            forM_
                [ ("b", "", "t", True)
                , ("a", "", "t", False)
                , ("b", "CREATE TEMP TABLE t(a,b);\n", "main.t", True)
                , ("b", "CREATE TEMP TABLE t(a,b);\n", "temp.t", False)
                ]
                \(bodyColumn, shadow, target, depends) -> do
                    let sql =
                            "CREATE TABLE t(a INT, b INT);\n"
                                <> "CREATE TABLE u(c);\n"
                                <> "CREATE TRIGGER tr AFTER INSERT ON u BEGIN SELECT "
                                <> bodyColumn
                                <> " FROM t; END;\n"
                                <> shadow
                                <> "ALTER TABLE "
                                <> target
                                <> " DROP COLUMN b;"
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        initSess = parsedInitialSession parsed
                        (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                        report = analyzeStaticRisks SQLite initSess sql units graph commits deps
                        triggers = [name | f <- lintFindings report, DependentObject DepTrigger name <- findingDependents f]
                    assertEqual
                        "only the removed-column read implicates tr"
                        ["main.tr" | depends]
                        triggers
        , testCase "SQLite lint preserves stored view binding under TEMP table shadowing" $ do
            let temp = "CREATE TEMP TABLE t(a,b);\n"
                persistent = "CREATE VIEW main.v AS SELECT b FROM t;\n"
                temporary = "CREATE TEMP VIEW v AS SELECT b FROM t;\n"
            forM_
                [ (persistent <> temp, "main", ["main.v"])
                , (temp <> persistent, "main", ["main.v"])
                , (persistent <> temp, "temp", [])
                , (temporary <> temp, "temp", ["v"])
                , (temporary <> temp, "main", [])
                ]
                \(setup, schema, expected) -> do
                    let sql = "CREATE TABLE main.t(a,b);\n" <> setup <> "ALTER TABLE " <> schema <> ".t DROP COLUMN b;"
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        initSess = parsedInitialSession parsed
                        (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                        report = analyzeStaticRisks SQLite initSess sql units graph commits deps
                    assertEqual
                        "only the view bound to the altered column is reported"
                        expected
                        [name | f <- lintFindings report, DependentObject DepView name <- findingDependents f]
        , testCase "lint describes only the breaking actions in a multi-action ALTER" $ do
            let sql =
                    "CREATE TABLE t(a INT, b INT, c INT);\nALTER TABLE t ALTER COLUMN a SET DEFAULT 1, DROP COLUMN b, ALTER COLUMN c SET NOT NULL;"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph commits deps
            assertEqual
                "one finding preserves source order without the harmless default change"
                ["Potentially breaking ALTER TABLE on t (actions: DROP COLUMN b; ALTER COLUMN c SET NOT NULL)"]
                (map findingMessage (lintFindings report))
        , testCase "PostgreSQL lint identifies FKs affected by dropping their parent key" $ do
            let parent = "CREATE TABLE p(id int, code int, CONSTRAINT pk PRIMARY KEY(id), CONSTRAINT uq UNIQUE(code));"
                child = "CREATE TABLE c(x int, CONSTRAINT fk FOREIGN KEY(x) REFERENCES p(id));"
                implicit = "CREATE TABLE c(x int, CONSTRAINT fk FOREIGN KEY(x) REFERENCES p);"
            forM_
                [ (parent <> child, "p", "pk", ["public.c.fk"])
                , (parent <> implicit, "p", "pk CASCADE", ["public.c.fk"])
                , (parent <> child, "p", "uq", [])
                ,
                    ( parent <> "CREATE TABLE c(x int, CONSTRAINT fk FOREIGN KEY(x) REFERENCES p(code));"
                    , "p"
                    , "uq"
                    , ["public.c.fk"]
                    )
                , (parent <> child <> "ALTER TABLE c DROP CONSTRAINT fk;", "p", "pk", [])
                ,
                    ( "CREATE SCHEMA a; CREATE SCHEMA b; SET search_path=a,public;"
                        <> parent
                        <> child
                        <> "SET search_path=b,public;"
                        <> parent
                    , "a.p"
                    , "pk"
                    , ["a.c.fk"]
                    )
                ]
                $ \(setup, target, key, expected) -> do
                    let sql = setup <> "ALTER TABLE " <> target <> " DROP CONSTRAINT " <> key <> ";"
                    parsed <- parseOrFail PostgreSQL sql
                    let units = parsedUnits parsed
                        initSess = parsedInitialSession parsed
                        (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                        report = analyzeStaticRisks PostgreSQL initSess sql units graph commits deps
                    case reverse (lintFindings report) of
                        finding : _ -> do
                            assertEqual
                                "only affected FK dependents"
                                (map (DependentObject DepForeignKey) expected)
                                (findingDependents finding)
                            assertEqual
                                "warning only with affected objects"
                                (if null expected then SeverityInfo else SeverityWarning)
                                (findingSeverity finding)
                        [] -> assertFailure "missing DROP CONSTRAINT finding"
        , testCase "lint attributes an FK to its bound parent, not the current namesake" $ do
            let pg =
                    "CREATE SCHEMA a; CREATE SCHEMA b; CREATE TABLE a.p(id int PRIMARY KEY); CREATE TABLE b.p(id int PRIMARY KEY); "
                        <> "SET search_path TO a,b; CREATE TABLE a.c(x int REFERENCES p(id)); SET search_path TO b; "
                sq owner =
                    "ATTACH ':memory:' AS aux; CREATE TABLE main.p(id int PRIMARY KEY); CREATE TEMP TABLE p(id int PRIMARY KEY); "
                        <> "CREATE TABLE aux.p(id int PRIMARY KEY); CREATE TABLE "
                        <> owner
                        <> ".c(x int REFERENCES p(id)); "
            forM_
                [ (PostgreSQL, pg, "a.p", True)
                , (PostgreSQL, pg, "b.p", False)
                , (SQLite, sq "main", "main.p", True)
                , (SQLite, sq "main", "temp.p", False)
                , (SQLite, sq "aux", "aux.p", True)
                , (SQLite, sq "aux", "main.p", False)
                ]
                \(dialect, setup, target, bound) -> do
                    let sql = setup <> "DROP TABLE " <> target <> ";"
                    parsed <- parseOrFail dialect sql
                    let units = parsedUnits parsed
                        initSess = parsedInitialSession parsed
                        (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                        report = analyzeStaticRisks dialect initSess sql units graph commits deps
                    assertEqual
                        (show (dialect, target))
                        [() | bound]
                        [() | f <- lintFindings report, DependentObject DepForeignKey _ <- findingDependents f]
        , testCase "lint reports both sides of a self-referential foreign key" $ do
            let sql =
                    "CREATE TABLE tree (id INT PRIMARY KEY, parent_id INT, note INT, CONSTRAINT parent_fk FOREIGN KEY (parent_id) REFERENCES tree);\n"
                        <> "ALTER TABLE tree DROP COLUMN note;\n"
                        <> "ALTER TABLE tree DROP COLUMN id;\n"
                        <> "CREATE TABLE branch (id INT PRIMARY KEY, parent_id INT, CONSTRAINT parent_fk FOREIGN KEY (parent_id) REFERENCES branch(id));\n"
                        <> "ALTER TABLE branch DROP COLUMN parent_id;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph commits deps
            assertEqual
                "both alterations report their named foreign key"
                [(3, "public.tree.parent_fk"), (5, "public.branch.parent_fk")]
                [ (locStatement (findingLocation f), name)
                | f <- lintFindings report
                , DependentObject DepForeignKey name <- findingDependents f
                ]
        , testCase "lint locations keep UTF-8 columns, CRLF lines and byte offsets" $ do
            let sql = TE.encodeUtf8 "-- header\r\nSELECT '前'; DROP TABLE t;\r\n  DROP TABLE u;"
                prefix = TE.encodeUtf8 "-- header\r\nSELECT '前'; "
            parsed <- parseOrFail SQLite sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks SQLite initSess sql units graph commits deps
            assertEqual
                "line and character column differ from a byte offset"
                [(2, 13, BSC.length prefix), (3, 3, BSC.length prefix + 17)]
                [ (locStartLine loc, locStartCol loc, locStartByte loc)
                | f <- lintFindings report
                , let loc = findingLocation f
                ]
        , testCase "lint suppresses internal barrier noise and reports parse-error cleanly" $ do
            let sql =
                    "SET statement_timeout = 0;\n"
                        <> "CREATE TABLE t (x INT, y INT);\n"
                        <> "ALTER TABLE t DROP COLUMN x;\n"
                        <> "SELECT y FROM t;\n"
                        <> "SELECT '前'; SELECT INTERVAL '1' DAY TO 7;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, implicitCommits, liveDeps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph implicitCommits liveDeps
                findings = lintFindings report
                parseErrs = filter ((== "parse-error") . findingCode) findings
                barrierNoise = filter ((== "global-barrier") . findingCode) findings
                destructive = filter ((== "destructive-ddl") . findingCode) findings
                textOut = renderLintText report
            assertEqual "one parse error" 1 (length parseErrs)
            assertEqual "no internal global-barrier warnings emitted" [] barrierNoise
            case parseErrs of
                [err] -> do
                    assertEqual "exact line 5 for parse error" 5 (locStartLine (findingLocation err))
                    assertEqual "error severity" SeverityError (findingSeverity err)
                    assertEqual "summary counts error" 1 (summaryErrors (lintSummary report))
                _ -> assertFailure "expected exactly one parse error"
            case destructive of
                [d] -> do
                    assertEqual
                        "ALTER DROP COLUMN warns when later statements depend on it"
                        SeverityWarning
                        (findingSeverity d)
                    assertBool "identifies downstream SELECT" (4 `elem` map locStatement (findingRelatedLocations d))
                    assertEqual "target table recorded" ["t"] (findingTargets d)
                other -> assertFailure ("expected one destructive-ddl finding, got " ++ show other)
            assertBool
                "human text output includes error code and summary"
                ("parse-error" `T.isInfixOf` textOut && "1 error(s)" `T.isInfixOf` textOut)
        , testCase "non-breaking ALTER COLUMN SET DEFAULT is not flagged and clean report ends with newline" $ do
            let sql =
                    "CREATE TABLE t (x INT);\n"
                        <> "ALTER TABLE t ALTER COLUMN x SET DEFAULT 0;\n"
                        <> "DROP TABLE unused_t;\n"
                        <> "SET statement_timeout = 0;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, implicitCommits, liveDeps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph implicitCommits liveDeps
                destructive = filter ((== "destructive-ddl") . findingCode) (lintFindings report)
            assertEqual "only DROP is reported" 1 (length destructive)
            case destructive of
                [d] -> do
                    assertEqual "isolated DROP stays info even when SET follows" SeverityInfo (findingSeverity d)
                    assertEqual "no dependents" [] (map locStatement (findingRelatedLocations d))
                _ -> assertFailure "expected single destructive finding"

            let cleanSQL = "CREATE TABLE clean_t (x INT);\n"
            cleanParsed <- parseOrFail PostgreSQL cleanSQL
            let cleanUnits = parsedUnits cleanParsed
                cleanInit = parsedInitialSession cleanParsed
                (cg, _, cic, cld) = analyzeStatementsForLint cleanInit cleanUnits
                cleanOut = renderLintText (analyzeStaticRisks PostgreSQL cleanInit cleanSQL cleanUnits cg cic cld)
            assertBool "clean text output ends with newline" ("\n" `T.isSuffixOf` cleanOut)

            let jointDropSQL =
                    "CREATE TABLE p (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE c (id INT, pid INT REFERENCES p(id));\n"
                        <> "DROP TABLE p, c;\n"
            jointParsed <- parseOrFail MySQL jointDropSQL
            let jointUnits = parsedUnits jointParsed
                jointInit = parsedInitialSession jointParsed
                (jg, _, jic, jld) = analyzeStatementsForLint jointInit jointUnits
                jointReport = analyzeStaticRisks MySQL jointInit jointDropSQL jointUnits jg jic jld
            case filter ((== "destructive-ddl") . findingCode) (lintFindings jointReport) of
                [jd] ->
                    assertEqual
                        "dropping parent and child together does not report child FK as broken"
                        []
                        (findingDependents jd)
                other -> assertFailure ("expected one DROP finding, got " ++ show other)
        , testCase "collectGlobalBarriers pinpoints statement IDs, line numbers, and BarrierReasons" $ do
            let sql =
                    "CREATE TABLE t(x INT);\n"
                        <> "\n"
                        <> "SELECT * FROM generate_series(1, 5);\n"
                        <> "SELECT 1;\n"
            parsed <- parseOrFail MySQL sql
            let hits = collectGlobalBarriers sql (parsedInitialSession parsed) (parsedUnits parsed)
            assertEqual
                "only the unparsed MySQL TVF statement introduces a global SyntaxErrorBarrier on line 3"
                [GlobalBarrierHit {gbhStatementId = 2, gbhLine = 3, gbhReasons = [SyntaxErrorBarrier]}]
                hits
            pgParsed <- parseOrFail PostgreSQL sql
            assertEqual
                "valid PostgreSQL TVF script has no global barriers"
                []
                (collectGlobalBarriers sql (parsedInitialSession pgParsed) (parsedUnits pgParsed))
        , testCase
            "buildStallDiagnostics emits actionable barrier and flag hints without spamming minimal runs"
            $ do
                let baseInput =
                        StallDiagnosticsInput
                            { sdiStatus = StallCompleted
                            , sdiReducedBytes = 9
                            , sdiReducedStatements = 1
                            , sdiReductionRatio = 0.0
                            , sdiDialect = "sqlite"
                            , sdiIntraStatement = False
                            , sdiSupportsSyntaxScope = True
                            , sdiSupportsUnrestricted = True
                            , sdiUnrestricted = True
                            , sdiJobs = 1
                            , sdiGlobalBarriers = []
                            }
                -- Tiny already-minimal SQL stays quiet.
                assertEqual
                    "tiny unchanged SQL emits no stall notes"
                    (StallDiagnostics Nothing Nothing)
                    (buildStallDiagnostics baseInput)
                -- Healthy high-shrink run without fences stays quiet.
                assertEqual
                    "high-shrink clean run emits no stall notes"
                    (StallDiagnostics Nothing Nothing)
                    ( buildStallDiagnostics
                        baseInput {sdiReducedBytes = 120, sdiReducedStatements = 2, sdiReductionRatio = 85.0}
                    )
                -- Single fat statement stalled in default statement scope recommends --scope syntax.
                assertEqual
                    "large single statement recommends --scope syntax"
                    (StallDiagnostics Nothing (Just "try --scope syntax to shrink inside remaining statements"))
                    ( buildStallDiagnostics
                        baseInput {sdiReducedBytes = 256, sdiReducedStatements = 1, sdiReductionRatio = 0.0}
                    )
                -- Multi-statement global fence names statement ID, line, BarrierReason, and concrete flags.
                let fenceHit = GlobalBarrierHit 2 4 [UnknownDDLBarrier]
                    fenceDiag =
                        buildStallDiagnostics
                            baseInput
                                { sdiReducedBytes = 200
                                , sdiReducedStatements = 3
                                , sdiReductionRatio = 10.0
                                , sdiUnrestricted = False
                                , sdiGlobalBarriers = [fenceHit]
                                }
                assertEqual
                    "barrier note names statement ID, line, and reason"
                    (Just "global fence in reduced SQL at #2 (line 4): UnknownDDLBarrier")
                    (sdBarrierNote fenceDiag)
                assertEqual
                    "hint note lists --explain-slice, --scope syntax, and --no-unrestricted removal"
                    ( Just
                        "inspect the reduced SQL with --explain-slice 3:2; try --scope syntax to shrink inside remaining statements; remove --no-unrestricted to allow ddmin fallback past conservative fences"
                    )
                    (sdHintNote fenceDiag)
                -- Strategies that do not support --unrestricted (exact, audit-only, ddmin-only) omit --no-unrestricted hints.
                let exactFenceDiag =
                        buildStallDiagnostics
                            baseInput
                                { sdiReducedBytes = 200
                                , sdiReducedStatements = 3
                                , sdiReductionRatio = 10.0
                                , sdiSupportsUnrestricted = False
                                , sdiUnrestricted = False
                                , sdiGlobalBarriers = [fenceHit]
                                }
                assertEqual
                    "hint note omits --no-unrestricted when strategy does not support --unrestricted"
                    ( Just
                        "inspect the reduced SQL with --explain-slice 3:2; try --scope syntax to shrink inside remaining statements"
                    )
                    (sdHintNote exactFenceDiag)
                -- All-syntax-error script suggests checking --dialect and omits --scope syntax.
                let synDiag =
                        buildStallDiagnostics
                            baseInput
                                { sdiDialect = "mysql"
                                , sdiReducedBytes = 120
                                , sdiReducedStatements = 1
                                , sdiGlobalBarriers = [GlobalBarrierHit 1 1 [SyntaxErrorBarrier]]
                                }
                assertEqual
                    "syntax error barrier note"
                    (Just "global fence in reduced SQL at #1 (line 1): SyntaxErrorBarrier")
                    (sdBarrierNote synDiag)
                assertEqual
                    "syntax error hint checks dialect without suggesting --scope syntax"
                    (Just "verify --dialect mysql or SQL syntax at line 1 of the reduced SQL")
                    (sdHintNote synDiag)
                -- More than 3 global barriers caps output with (+N more) and timeout suggests budget + jobs.
                let manyHits =
                        [ GlobalBarrierHit 1 1 [UnknownDDLBarrier]
                        , GlobalBarrierHit 2 2 [UnknownStatementBarrier]
                        , GlobalBarrierHit 3 3 [UnknownSessionEffectBarrier]
                        , GlobalBarrierHit 4 4 [SyntaxErrorBarrier]
                        ]
                    manyDiag =
                        buildStallDiagnostics
                            baseInput
                                { sdiStatus = StallTimeout
                                , sdiReducedBytes = 300
                                , sdiReducedStatements = 5
                                , sdiReductionRatio = 40.0
                                , sdiIntraStatement = True
                                , sdiGlobalBarriers = manyHits
                                }
                assertEqual
                    "barrier note caps at 3 entries with overflow count"
                    ( Just
                        "global fence in reduced SQL at #1 (line 1): UnknownDDLBarrier; #2 (line 2): UnknownStatementBarrier; #3 (line 3): UnknownSessionEffectBarrier (+1 more)"
                    )
                    (sdBarrierNote manyDiag)
                assertBool
                    "timeout hint includes --budget and --jobs"
                    (maybe False ("raise --budget or add --jobs N" `T.isInfixOf`) (sdHintNote manyDiag))
        , testCase "migration stdin alias does not collapse actual paths" $ do
            let files =
                    [ MigrationFile "-" "" [] False
                    , MigrationFile "stdin" "" [] False
                    , MigrationFile (T.pack ("." </> "-")) "" [] False
                    ]
                selected query = fmap (map mfIsTarget) (selectLintTargets [query] files)
            assertEqual "stdin spelling selects actual file" (Right [False, True, False]) (selected "stdin")
            assertEqual "dash selects stdin" (Right [True, False, False]) (selected "-")
            assertEqual
                "explicit dash path selects file"
                (Right [False, False, True])
                (selected (T.pack ("." </> "-")))
            assertEqual
                "stdin alias remains available"
                (Right [True])
                (fmap (map mfIsTarget) (selectLintTargets ["stdin"] (take 1 files)))
            let sql = "DROP TABLE t;"
            parsed <- parseOrFail PostgreSQL sql
            let report =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession parsed)
                        [ MigrationFile "-" sql (parsedUnits parsed) True
                        , MigrationFile "stdin" sql (parsedUnits parsed) True
                        ]
                labels = renderLintText report
            assertBool "text identifies stream" ("<stdin>:1:1:" `T.isInfixOf` labels)
            assertBool "text identifies file" ("stdin:1:1:" `T.isInfixOf` labels)
        , testCase "renderLintSarif produces valid SARIF 2.1.0 with severity mapping, URIs, and regions" $ do
            let sql =
                    "CREATE TABLE orders (id INT PRIMARY KEY);\n"
                        <> "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                        <> "DROP TABLE orders;\n"
                        <> "DROP TABLE unused_tmp;\n"
                        <> "SELECT INTERVAL '1' DAY TO 7;\n"
            parsed <- parseOrFail PostgreSQL sql
            let units = parsedUnits parsed
                initSess = parsedInitialSession parsed
                (graph, _, commits, deps) = analyzeStatementsForLint initSess units
                report = analyzeStaticRisks PostgreSQL initSess sql units graph commits deps
                sarifVal = renderLintSarif (T.pack ("." </> "migrations" </> "001_drop.sql")) report
                parseSarif = withObject "sarif" $ \top -> do
                    schema <- top .: "$schema"
                    ver <- top .: "version"
                    runs <- top .: "runs"
                    case runs of
                        [runVal] -> flip (withObject "run") runVal $ \runObj -> do
                            tool <- runObj .: "tool"
                            driver <- withObject "tool" (.: "driver") tool
                            (dName, dVer, ruleIds) <- flip (withObject "driver") driver $ \drv -> do
                                n <- drv .: "name"
                                v <- drv .: "version"
                                rs <- drv .: "rules"
                                rids <- mapM (withObject "rule" (.: "id")) rs
                                pure (n :: T.Text, v :: T.Text, rids :: [T.Text])
                            results <- runObj .: "results"
                            parsedResults <- forM_Results results
                            props <- runObj .: "properties"
                            dialect <- withObject "props" (.: "dialect") props
                            pure (schema :: T.Text, ver :: T.Text, dName, dVer, ruleIds, parsedResults, dialect :: T.Text)
                        _ -> fail "expected single SARIF run"
                forM_Results = mapM $ withObject "result" $ \r -> do
                    rid <- r .: "ruleId"
                    lvl <- r .: "level"
                    locs <- r .: "locations"
                    (uri, sLine, sCol, bOff, bLen) <- case locs of
                        [loc] -> flip (withObject "loc") loc $ \l -> do
                            pl <- l .: "physicalLocation"
                            flip (withObject "phys") pl $ \p -> do
                                art <- p .: "artifactLocation"
                                u <- withObject "art" (.: "uri") art
                                reg <- p .: "region"
                                flip (withObject "reg") reg $ \rg ->
                                    (u,,,,)
                                        <$> rg .: "startLine"
                                        <*> rg .: "startColumn"
                                        <*> rg .: "byteOffset"
                                        <*> rg .: "byteLength"
                        _ -> fail "expected one physical location"
                    pure
                        (rid :: T.Text, lvl :: T.Text, uri :: T.Text, sLine :: Int, sCol :: Int, bOff :: Int, bLen :: Int)
            case parseEither parseSarif sarifVal of
                Left err -> assertFailure ("SARIF decode failed: " ++ err)
                Right (schema, ver, dName, dVer, ruleIds, results, dialect) -> do
                    assertEqual "SARIF schema URL" "https://json.schemastore.org/sarif-2.1.0.json" schema
                    assertEqual "SARIF version" "2.1.0" ver
                    assertEqual "driver name" "occam" dName
                    assertEqual "driver version matches Occam.Version" (T.pack version) dVer
                    assertEqual "dialect property" "postgresql" dialect
                    assertBool
                        "all built-in rules declared"
                        (all (`elem` ruleIds) ["parse-error", "implicit-ddl-commit", "destructive-ddl"])
                    assertEqual
                        "warning, note (info), and error findings map to valid SARIF 2.1.0 levels and normalized URI"
                        [ ("destructive-ddl", "warning", "migrations/001_drop.sql", 3, 1)
                        , ("destructive-ddl", "note", "migrations/001_drop.sql", 4, 1)
                        , ("parse-error", "error", "migrations/001_drop.sql", 5, 28)
                        ]
                        [(rid, lvl, uri, sl, sc) | (rid, lvl, uri, sl, sc, _, _) <- results]
                    assertBool
                        "all regions have non-negative offsets and positive byte lengths"
                        (all (\(_, _, _, _, _, bo, bl) -> bo >= 0 && bl > 0) results)
            -- A stream artifact is not the real file named stdin (nor the real file named -).
            forM_ [("-", "stdin:"), ("stdin", "stdin"), (T.pack ("." </> "-"), "-")] $ \(path, expectedUri) ->
                case parseEither parseSarif (renderLintSarif path report) of
                    Left err -> assertFailure ("SARIF artifact decode failed: " ++ err)
                    Right (_, _, _, _, _, results, _) ->
                        assertBool
                            "SARIF keeps stream and filesystem artifacts distinct"
                            (all (\(_, _, uri, _, _, _, _) -> uri == expectedUri) results)
        , testCase
            "analyzeStaticRisksMulti replays ordered files, scopes via selectLintTargets, and emits per-file SARIF URIs"
            $ do
                let sql1 = "CREATE TABLE orders (id INT PRIMARY KEY, note TEXT);\nDROP TABLE legacy_tmp;\n"
                    sql2 = "CREATE VIEW v_orders AS SELECT id, note FROM orders;\n"
                    sql3 = "ALTER TABLE orders DROP COLUMN note;\nDO $$ BEGIN NULL; END $$;\n"
                    sql4 = "SELECT * FROM orders;\nSELECT INTERVAL '1' DAY TO 7;\n"
                p1 <- parseOrFail PostgreSQL sql1
                p2 <- parseOrFail PostgreSQL sql2
                p3 <- parseOrFail PostgreSQL sql3
                p4 <- parseOrFail PostgreSQL sql4
                let allFiles =
                        [ MigrationFile "migrations/001_init.sql" sql1 (parsedUnits p1) True
                        , MigrationFile "migrations/002_views.sql" sql2 (parsedUnits p2) True
                        , MigrationFile "migrations/003_alter.sql" sql3 (parsedUnits p3) True
                        , MigrationFile "migrations/004_query.sql" sql4 (parsedUnits p4) True
                        ]
                files <-
                    either (assertFailure . T.unpack) pure $
                        selectLintTargets ["003_alter.sql", "migrations/004_query.sql"] allFiles
                let report = analyzeStaticRisksMulti PostgreSQL (parsedInitialSession p1) files
                    textOut = renderLintText report
                    sarifVal = renderLintSarif "migrations/003_alter.sql" report
                assertEqual "target statement count excludes unselected files" 4 (lintStatements report)
                assertEqual "replay covers every migration statement" 7 (lintReplayedStatements report)
                assertEqual
                    "summary counts 1 error and 1 warning (no legacy info)"
                    (LintSummary 1 1 0)
                    (lintSummary report)
                assertEqual
                    "unmodeled target location points to 003_alter.sql:#2"
                    [(Just "migrations/003_alter.sql", 2, 2)]
                    [(locFile l, locStatement l, locStartLine l) | l <- lintUnmodeledLocations report]
                assertEqual
                    "coverage explanation uses the same per-file origin"
                    [(Just "migrations/003_alter.sql", 2, ["unknown-statement"])]
                    [ (locFile location, locStatement location, map coverageCode reasons)
                    | CoverageGap location reasons <- lintUnmodeledDetails report
                    ]
                case lintFindings report of
                    [alterFinding, parseFinding] -> do
                        assertEqual
                            "alter finding file"
                            (Just "migrations/003_alter.sql")
                            (locFile (findingLocation alterFinding))
                        assertEqual "alter finding local stmt #1" 1 (locStatement (findingLocation alterFinding))
                        assertEqual "alter finding elevated to warning" SeverityWarning (findingSeverity alterFinding)
                        assertEqual
                            "live view dependent carried across earlier migration"
                            [DependentObject DepView "public.v_orders"]
                            (findingDependents alterFinding)
                        assertBool
                            ("message attributes cross-file downstream dependent: " ++ T.unpack (findingMessage alterFinding))
                            ("migrations/004_query.sql:#1" `T.isInfixOf` findingMessage alterFinding)
                        assertEqual
                            "parse error file"
                            (Just "migrations/004_query.sql")
                            (locFile (findingLocation parseFinding))
                        assertEqual
                            "parse error local line 2 col 28"
                            (2, 28)
                            (locStartLine (findingLocation parseFinding), locStartCol (findingLocation parseFinding))
                    other -> assertFailure ("expected 2 target findings, got " ++ show other)
                assertBool
                    "text output qualifies findings and coverage with file paths"
                    ( "migrations/003_alter.sql:1:1: warning [destructive-ddl]" `T.isInfixOf` textOut
                        && "migrations/004_query.sql:2:28: error [parse-error]" `T.isInfixOf` textOut
                        && "migrations/003_alter.sql:2:1: Static coverage is incomplete for unmodeled statement #2"
                            `T.isInfixOf` textOut
                    )
                let extractUris = withObject "sarif" $ \top -> do
                        runs <- top .: "runs"
                        case runs of
                            [r] -> flip (withObject "run") r $ \ro -> do
                                res <- ro .: "results"
                                mapM
                                    ( withObject "res" $ \o -> do
                                        locs <- o .: "locations"
                                        case locs of
                                            [loc] -> flip (withObject "loc") loc $ \l -> do
                                                pl <- l .: "physicalLocation"
                                                art <- withObject "pl" (.: "artifactLocation") pl
                                                withObject "art" (.: "uri") art
                                            _ -> fail "expected one location"
                                    )
                                    res
                            _ -> fail "expected one run"
                assertEqual
                    "SARIF assigns each finding its own migration file URI"
                    (Right ["migrations/003_alter.sql" :: T.Text, "migrations/004_query.sql"])
                    (parseEither extractUris sarifVal)

                -- Unknown --only file returns a clear error.
                case selectLintTargets ["missing.sql"] allFiles of
                    Left err -> assertBool ("unknown --only error: " ++ T.unpack err) ("not found" `T.isInfixOf` err)
                    Right _ -> assertFailure "expected unknown --only file error"

                -- Cross-file MySQL implicit DDL commit attributes opener file and local statement ID.
                let txSQL = "BEGIN;\n"
                    ddlSQL = "CREATE TABLE t (x INT);\n"
                ptx <- parseOrFail MySQL txSQL
                pddl <- parseOrFail MySQL ddlSQL
                let txReport =
                        analyzeStaticRisksMulti
                            MySQL
                            (parsedInitialSession ptx)
                            [ MigrationFile "001_tx.sql" txSQL (parsedUnits ptx) False
                            , MigrationFile "002_ddl.sql" ddlSQL (parsedUnits pddl) True
                            ]
                case lintFindings txReport of
                    [f] -> do
                        assertEqual "implicit-ddl-commit code" "implicit-ddl-commit" (findingCode f)
                        assertBool
                            "message cites cross-file opener"
                            ("opened at 001_tx.sql:#1" `T.isInfixOf` findingMessage f)
                        case findingRelatedLocations f of
                            [location] -> do
                                assertEqual "opener source file" (Just "001_tx.sql") (locFile location)
                                assertEqual "opener source statement" 1 (locStatement location)
                                assertEqual "opener source line" 1 (locStartLine location)
                                assertEqual "opener source byte" 0 (locStartByte location)
                            other -> assertFailure ("expected one cross-file related location, got " ++ show other)
                    other -> assertFailure ("expected single cross-file implicit commit finding, got " ++ show other)
                -- Wrong-directory query must not fall back to matching another directory's basename.
                assertBool
                    "wrong directory --only does not match basename in another dir"
                    ( case selectLintTargets
                        ["other/001_tx.sql"]
                        [ MigrationFile "dir_a/001_tx.sql" txSQL (parsedUnits ptx) False
                        , MigrationFile "dir_b/002_ddl.sql" ddlSQL (parsedUnits pddl) False
                        ] of
                        Left _ -> True
                        Right _ -> False
                    )
                -- Related locations must use source-local statement IDs.
                let multiTx = "BEGIN;\nSELECT 1;\n"
                    multiDdl = "BEGIN;\nCREATE TABLE t2 (id INT);\n"
                pmt <- parseOrFail MySQL multiTx
                pmd <- parseOrFail MySQL multiDdl
                let multiReport =
                        analyzeStaticRisksMulti
                            MySQL
                            (parsedInitialSession pmt)
                            [ MigrationFile "001_tx.sql" multiTx (parsedUnits pmt) False
                            , MigrationFile "002_ddl.sql" multiDdl (parsedUnits pmd) True
                            ]
                case lintFindings multiReport of
                    [f] -> do
                        assertEqual
                            "same-file opener uses local statement id, not global id 3"
                            [1]
                            (map locStatement (findingRelatedLocations f))
                        case findingRelatedLocations f of
                            [location] ->
                                assertEqual "same-file opener retains file" (Just "002_ddl.sql") (locFile location)
                            other -> assertFailure ("expected one same-file related location, got " ++ show other)
                    other -> assertFailure ("expected single implicit-commit finding, got " ++ show other)
        , testCase
            "staticSliceMultiSQL slices across ordered files with exact bytes and file-qualified lines"
            $ do
                let sql1 = "CREATE TABLE orders (id INT PRIMARY KEY);\nCREATE TABLE audit (id INT);\n"
                    sql2 = "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                    sql3 = "DROP TABLE orders;\n"
                p1 <- parseOrFail PostgreSQL sql1
                p2 <- parseOrFail PostgreSQL sql2
                p3 <- parseOrFail PostgreSQL sql3
                let files =
                        [ MigrationFile "migrations/001_init.sql" sql1 (parsedUnits p1) True
                        , MigrationFile "migrations/002_views.sql" sql2 (parsedUnits p2) True
                        , MigrationFile "migrations/003_drop.sql" sql3 (parsedUnits p3) True
                        ]
                    initSess = parsedInitialSession p1
                case staticSliceMultiSQL PostgreSQL initSess files SliceBackward [] ["v_orders"] of
                    Left err -> assertFailure ("object slice failed: " ++ T.unpack err)
                    Right res -> do
                        assertEqual
                            "kept files exclude 003_drop.sql"
                            ["migrations/001_init.sql", "migrations/002_views.sql"]
                            [p | (p, _, _) <- msrKeptByFile res]
                        let combined = msrCombinedSQL res
                        assertBool "keeps orders definition" ("CREATE TABLE orders" `BSC.isInfixOf` combined)
                        assertBool "drops unrelated audit table" (not ("CREATE TABLE audit" `BSC.isInfixOf` combined))
                        assertBool "keeps v_orders view" ("CREATE VIEW v_orders" `BSC.isInfixOf` combined)
                        assertBool "emits source headers" ("-- source: migrations/001_init.sql\n" `BSC.isInfixOf` combined)
                        reparsed <- parseOrFail PostgreSQL combined
                        assertEqual
                            "combined multi-file slice reparses cleanly"
                            [Nothing, Nothing]
                            (map unitParseError (parsedUnits reparsed))
                -- Bare line number fails cleanly when slicing multiple files; FILE:LINE resolves cleanly.
                case staticSliceMultiSQL PostgreSQL initSess files SliceBackward [SliceLineOnly 1] [] of
                    Left err -> assertBool ("bare line error: " ++ T.unpack err) ("FILE:LINE" `T.isInfixOf` err)
                    Right _ -> assertFailure "expected bare --line rejection on multiple files"
                case staticSliceMultiSQL PostgreSQL initSess files SliceBackward [SliceFileLine "002_views.sql" 1] [] of
                    Left err -> assertFailure ("basename FILE:LINE slice failed: " ++ T.unpack err)
                    Right res ->
                        assertEqual
                            "basename FILE:LINE slices 001 + 002 only"
                            ["migrations/001_init.sql", "migrations/002_views.sql"]
                            [p | (p, _, _) <- msrKeptByFile res]
                -- Ambiguous basename returns clear error.
                let dupFiles =
                        [ MigrationFile "a/001.sql" sql1 (parsedUnits p1) True
                        , MigrationFile "b/001.sql" sql2 (parsedUnits p2) True
                        ]
                case staticSliceMultiSQL PostgreSQL initSess dupFiles SliceBackward [SliceFileLine "001.sql" 1] [] of
                    Left err -> assertBool ("ambiguous error: " ++ T.unpack err) ("ambiguous" `T.isInfixOf` err)
                    Right _ -> assertFailure "expected ambiguous file error"
        , testCase
            "lint reports partition, inheritance, detach, history purge, and cross-file autocommit-off DDL risks"
            $ do
                -- 1. Partition child dependents and DETACH PARTITION.
                let partSQL =
                        "CREATE TABLE events (id INT, note TEXT) PARTITION BY RANGE (id);\n"
                            <> "CREATE TABLE events_p1 PARTITION OF events FOR VALUES FROM (1) TO (10);\n"
                            <> "ALTER TABLE events DROP COLUMN note;\n"
                            <> "ALTER TABLE events DETACH PARTITION events_p1;\n"
                pPart <- parseOrFail PostgreSQL partSQL
                let partReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pPart)
                            [MigrationFile "part.sql" partSQL (parsedUnits pPart) True]
                case lintFindings partReport of
                    [alterF, detachF] -> do
                        assertEqual
                            "alter flags partition child"
                            [DependentObject DepPartition "public.events_p1"]
                            (findingDependents alterF)
                        assertEqual "alter elevated to warning" SeverityWarning (findingSeverity alterF)
                        assertBool "detach message" ("DETACH PARTITION statement" `T.isInfixOf` findingMessage detachF)
                        assertEqual "detach targets parent and child" ["events", "events_p1"] (findingTargets detachF)
                    other -> assertFailure ("expected alter + detach findings, got " ++ show other)

                -- Joint DROP TABLE parent, partition does not falsely report the dropped partition.
                let jointPartSQL = partSQL <> "DROP TABLE events_p1, events;\n"
                pJoint <- parseOrFail PostgreSQL jointPartSQL
                let jointReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pJoint)
                            [MigrationFile "joint.sql" jointPartSQL (parsedUnits pJoint) True]
                case reverse (lintFindings jointReport) of
                    dropF : _ ->
                        assertEqual "joint drop omits co-dropped partition" [] (findingDependents dropF)
                    [] -> assertFailure "expected DROP finding"

                -- 2. Inheritance child dependents respect ALTER TABLE ONLY and flag NO INHERIT.
                let inhSQL =
                        "CREATE TABLE base (id INT, note1 TEXT, note2 TEXT);\n"
                            <> "CREATE TABLE sub () INHERITS (base);\n"
                            <> "ALTER TABLE ONLY base DROP COLUMN note1;\n"
                            <> "ALTER TABLE base DROP COLUMN note2;\n"
                            <> "ALTER TABLE sub NO INHERIT base;\n"
                pInh <- parseOrFail PostgreSQL inhSQL
                let inhReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pInh)
                            [MigrationFile "inh.sql" inhSQL (parsedUnits pInh) True]
                case lintFindings inhReport of
                    [onlyF, allF, detachInhF] -> do
                        assertEqual "ALTER TABLE ONLY omits inherited child" [] (findingDependents onlyF)
                        assertEqual
                            "ALTER TABLE flags inherited child"
                            [DependentObject DepInheritance "public.sub"]
                            (findingDependents allF)
                        assertBool "NO INHERIT message" ("NO INHERIT statement" `T.isInfixOf` findingMessage detachInhF)
                    other -> assertFailure ("expected 3 inheritance findings, got " ++ show other)

                -- 3. MariaDB DELETE HISTORY is reported as destructive DDL.
                let histSQL =
                        "CREATE TABLE h (id INT) WITH SYSTEM VERSIONING;\n"
                            <> "DELETE HISTORY FROM h;\n"
                pHist <- parseOrFail MariaDB histSQL
                let histReport =
                        analyzeStaticRisksMulti
                            MariaDB
                            (parsedInitialSession pHist)
                            [MigrationFile "hist.sql" histSQL (parsedUnits pHist) True]
                case lintFindings histReport of
                    [hF] -> do
                        assertBool "DELETE HISTORY message" ("DELETE HISTORY statement" `T.isInfixOf` findingMessage hF)
                        assertEqual "DELETE HISTORY target" ["h"] (findingTargets hF)
                    other -> assertFailure ("expected single DELETE HISTORY finding, got " ++ show other)

                -- 4. Cross-file SET autocommit = 0 followed by CREATE TABLE flags implicit-ddl-commit.
                let autoSQL = "SET autocommit = 0;\n"
                    ddlSQL = "CREATE TABLE t (x INT);\n"
                pAuto <- parseOrFail MySQL autoSQL
                pDdl <- parseOrFail MySQL ddlSQL
                let autoReport =
                        analyzeStaticRisksMulti
                            MySQL
                            (parsedInitialSession pAuto)
                            [ MigrationFile "001_session.sql" autoSQL (parsedUnits pAuto) False
                            , MigrationFile "002_ddl.sql" ddlSQL (parsedUnits pDdl) True
                            ]
                case lintFindings autoReport of
                    [cF] -> do
                        assertEqual "implicit-ddl-commit code" "implicit-ddl-commit" (findingCode cF)
                        assertEqual "implicit-ddl-commit warning severity" SeverityWarning (findingSeverity cF)
                        assertBool "mentions autocommit disabled" ("autocommit disabled" `T.isInfixOf` findingMessage cF)
                    other -> assertFailure ("expected single cross-file autocommit-off finding, got " ++ show other)

                -- 5. PostgreSQL TRUNCATE flags partition/sub-partition and inheritance children unless ONLY or co-truncated.
                let truncPartSQL =
                        "CREATE TABLE events (id INT) PARTITION BY RANGE (id);\n"
                            <> "CREATE TABLE events_p1 PARTITION OF events FOR VALUES FROM (1) TO (10) PARTITION BY RANGE (id);\n"
                            <> "CREATE TABLE events_p1_sub PARTITION OF events_p1 FOR VALUES FROM (1) TO (5);\n"
                            <> "TRUNCATE events;\n"
                            <> "TRUNCATE events, events_p1, events_p1_sub;\n"
                pTruncPart <- parseOrFail PostgreSQL truncPartSQL
                let truncPartReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pTruncPart)
                            [MigrationFile "trunc_part.sql" truncPartSQL (parsedUnits pTruncPart) True]
                case lintFindings truncPartReport of
                    [parentTrunc, jointTrunc] -> do
                        assertEqual "TRUNCATE parent elevated to warning" SeverityWarning (findingSeverity parentTrunc)
                        assertEqual
                            "TRUNCATE parent lists partition and sub-partition dependents"
                            [ DependentObject DepPartition "public.events_p1"
                            , DependentObject DepPartition "public.events_p1_sub"
                            ]
                            (findingDependents parentTrunc)
                        assertEqual
                            "joint TRUNCATE merges multi-target list into one finding"
                            ["events", "events_p1", "events_p1_sub"]
                            (findingTargets jointTrunc)
                        assertEqual "joint TRUNCATE omits co-truncated partitions" [] (findingDependents jointTrunc)
                        assertEqual "joint TRUNCATE stays info" SeverityInfo (findingSeverity jointTrunc)
                    other -> assertFailure ("expected 2 deduplicated TRUNCATE findings, got " ++ show other)

                let truncInhSQL =
                        "CREATE TABLE base (id INT);\n"
                            <> "CREATE TABLE child () INHERITS (base);\n"
                            <> "TRUNCATE ONLY base;\n"
                            <> "TRUNCATE base;\n"
                pTruncInh <- parseOrFail PostgreSQL truncInhSQL
                let truncInhReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pTruncInh)
                            [MigrationFile "trunc_inh.sql" truncInhSQL (parsedUnits pTruncInh) True]
                case lintFindings truncInhReport of
                    [onlyTrunc, allTrunc] -> do
                        assertEqual "TRUNCATE ONLY omits inherited child" [] (findingDependents onlyTrunc)
                        assertEqual "TRUNCATE ONLY stays info" SeverityInfo (findingSeverity onlyTrunc)
                        assertEqual
                            "TRUNCATE flags inherited child"
                            [DependentObject DepInheritance "public.child"]
                            (findingDependents allTrunc)
                        assertEqual "TRUNCATE elevated to warning" SeverityWarning (findingSeverity allTrunc)
                    other -> assertFailure ("expected 2 TRUNCATE inheritance findings, got " ++ show other)
        , testCase "parseFrontendFiles retains caller-owned source identity on fatal errors" $ do
            case parseFrontendFiles
                (defaultParseOptions PostgreSQL)
                ((False, "SELECT 1;") :| [(True, BS.pack [255])]) of
                Left (label, _) -> assertEqual "failing source, not the first" True label
                Right _ -> assertFailure "invalid UTF-8 was accepted"
        , testCase
            "parseFrontendFiles + staticSliceMultiSQL preserve DuckDB cross-file macros and file boundaries"
            $ do
                -- 1. DuckDB scalar macro shadowing built-in abs across files (backward + forward).
                let m1 = "CREATE MACRO abs(i) AS i * 2;\n"
                    m2 = "SELECT abs(21);\n"
                (pm1, pm2) <- case parseFrontendFiles (defaultParseOptions DuckDB) (((), m1) :| [((), m2)]) of
                    Left err -> assertFailure ("parseFrontendFiles failed: " ++ show err)
                    Right (a :| [b]) -> pure (a, b)
                    Right _ -> assertFailure "unexpected parseFrontendFiles count"
                let macroFiles =
                        [ MigrationFile "macros/1.sql" m1 (parsedUnits pm1) True
                        , MigrationFile "macros/2.sql" m2 (parsedUnits pm2) True
                        ]
                case staticSliceMultiSQL
                    DuckDB
                    (parsedInitialSession pm1)
                    macroFiles
                    SliceBackward
                    [SliceFileLine "2.sql" 1]
                    [] of
                    Left err -> assertFailure ("DuckDB backward macro slice failed: " ++ T.unpack err)
                    Right res ->
                        assertEqual
                            "backward slice keeps macro definition file"
                            ["macros/1.sql", "macros/2.sql"]
                            [p | (p, _, _) <- msrKeptByFile res]
                case staticSliceMultiSQL
                    DuckDB
                    (parsedInitialSession pm1)
                    macroFiles
                    SliceForward
                    [SliceFileLine "1.sql" 1]
                    [] of
                    Left err -> assertFailure ("DuckDB forward macro slice failed: " ++ T.unpack err)
                    Right res ->
                        assertEqual
                            "forward slice keeps macro call file"
                            ["macros/1.sql", "macros/2.sql"]
                            [p | (p, _, _) <- msrKeptByFile res]

                -- 2. DuckDB table macro reading a table across three files.
                let t1 = "CREATE TABLE t(x INT);\nINSERT INTO t VALUES (42);\n"
                    t2 = "CREATE MACRO m() AS TABLE SELECT x FROM t;\n"
                    t3 = "SELECT * FROM m();\n"
                tParsed <-
                    either
                        (assertFailure . show)
                        pure
                        (parseFrontendFiles (defaultParseOptions DuckDB) (((), t1) :| [((), t2), ((), t3)]))
                let tblMacroFiles =
                        zipWith3
                            (\p bs ps -> MigrationFile p bs (parsedUnits ps) True)
                            ["1.sql", "2.sql", "3.sql"]
                            [t1, t2, t3]
                            (NE.toList tParsed)
                case staticSliceMultiSQL
                    DuckDB
                    (parsedInitialSession (NE.head tParsed))
                    tblMacroFiles
                    SliceBackward
                    [SliceFileLine "3.sql" 1]
                    [] of
                    Left err -> assertFailure ("DuckDB table macro backward slice failed: " ++ T.unpack err)
                    Right res ->
                        assertEqual
                            "table macro backward slice keeps table, macro, and query"
                            ["1.sql", "2.sql", "3.sql"]
                            [p | (p, _, _) <- msrKeptByFile res]

                -- 3. Joining files missing trailing semicolons (including trailing line comments) stays valid SQL.
                let s1 = "CREATE TABLE t(x) -- trailing comment"
                    s2 = "INSERT INTO t VALUES (42)"
                    s3 = "SELECT * FROM t;"
                sParsed <-
                    either
                        (assertFailure . show)
                        pure
                        (parseFrontendFiles (defaultParseOptions SQLite) (((), s1) :| [((), s2), ((), s3)]))
                let sqliteFiles =
                        zipWith3
                            (\p bs ps -> MigrationFile p bs (parsedUnits ps) True)
                            ["migrations/1.sql", "migrations/2.sql", "migrations/10.sql"]
                            [s1, s2, s3]
                            (NE.toList sParsed)
                case staticSliceMultiSQL
                    SQLite
                    (parsedInitialSession (NE.head sParsed))
                    sqliteFiles
                    SliceBackward
                    [SliceFileLine "10.sql" 1]
                    [] of
                    Left err -> assertFailure ("SQLite missing-terminator slice failed: " ++ T.unpack err)
                    Right res -> do
                        reparsed <- parseOrFail SQLite (msrCombinedSQL res)
                        assertEqual
                            "joined SQLite slice reparses into 3 valid statements"
                            [Nothing, Nothing, Nothing]
                            (map unitParseError (parsedUnits reparsed))

                -- 4. MySQL custom DELIMITER resets cleanly at file boundaries.
                let d1 = "DELIMITER $$\nCREATE TABLE t(x INT)$$\n"
                    d2 = "INSERT INTO t VALUES (1);\nSELECT * FROM t;\n"
                dParsed <-
                    either
                        (assertFailure . show)
                        pure
                        (parseFrontendFiles (defaultParseOptions MySQL) (((), d1) :| [((), d2)]))
                let mysqlFiles =
                        zipWith3
                            (\p bs ps -> MigrationFile p bs (parsedUnits ps) True)
                            ["1.sql", "2.sql"]
                            [d1, d2]
                            (NE.toList dParsed)
                case staticSliceMultiSQL
                    MySQL
                    (parsedInitialSession (NE.head dParsed))
                    mysqlFiles
                    SliceBackward
                    [SliceFileLine "2.sql" 2]
                    [] of
                    Left err -> assertFailure ("MySQL DELIMITER boundary slice failed: " ++ T.unpack err)
                    Right res -> do
                        assertBool "emits DELIMITER ; reset" ("DELIMITER ;\n" `BSC.isInfixOf` msrCombinedSQL res)
                        reparsed <- parseOrFail MySQL (msrCombinedSQL res)
                        assertEqual
                            "joined MySQL DELIMITER slice reparses into 3 valid statements"
                            [Nothing, Nothing, Nothing]
                            (map unitParseError (parsedUnits reparsed))
        , testCase "lint reports ignored SQLite foreign-key assignments only within a transaction" $ do
            let before = "PRAGMA foreign_keys=ON;\nBEGIN;\n"
                target =
                    "PRAGMA foreign_keys;\n"
                        <> "PRAGMA main.foreign_keys(OFF);\n"
                        <> "COMMIT;\n"
                        <> "PRAGMA foreign_keys=ON;\n"
                        <> "SAVEPOINT migrate;\n"
                        <> "PRAGMA foreign_keys=1;\n"
                        <> "RELEASE migrate;\n"
                        <> "PRAGMA foreign_keys=OFF;\n"
                after = "BEGIN;\nPRAGMA foreign_keys=ON;\nROLLBACK;\n"
            pBefore <- parseOrFail SQLite before
            pTarget <- parseOrFail SQLite target
            pAfter <- parseOrFail SQLite after
            let report =
                    analyzeStaticRisksMulti
                        SQLite
                        (parsedInitialSession pBefore)
                        [ MigrationFile "before.sql" before (parsedUnits pBefore) False
                        , MigrationFile "target.sql" target (parsedUnits pTarget) True
                        , MigrationFile "after.sql" after (parsedUnits pAfter) False
                        ]
                findings = lintFindings report
            assertEqual "selected ignored assignments" [2, 6] (map (locStatement . findingLocation) findings)
            assertEqual "warning codes" (replicate 2 "ignored-foreign-key-pragma") (map findingCode findings)
            assertEqual "severity" (replicate 2 SeverityWarning) (map findingSeverity findings)
            assertEqual
                "each ignored assignment relates to its transaction opener"
                [[(Just "before.sql", 2)], [(Just "target.sql", 5)]]
                (map (map (\loc -> (locFile loc, locStatement loc)) . findingRelatedLocations) findings)
        , testCase "lint does not claim ignored foreign-key assignments after uncertain transaction effects" $ do
            forM_
                [ "CREATE TABLE t(id INT UNIQUE); BEGIN; INSERT OR ROLLBACK INTO t VALUES(1); PRAGMA foreign_keys=ON;"
                , "BEGIN; SELECT FROM; PRAGMA foreign_keys=ON;"
                ]
                $ \sql -> do
                    parsed <- parseOrFail SQLite sql
                    let report =
                            analyzeStaticRisksMulti
                                SQLite
                                (parsedInitialSession parsed)
                                [MigrationFile "uncertain.sql" sql (parsedUnits parsed) True]
                    assertEqual
                        "no definitive warning when replay may not retain the transaction"
                        []
                        (filter ((== "ignored-foreign-key-pragma") . findingCode) (lintFindings report))
        , testCase "lint flags transaction-forbidden statements in PG and SQLite without false positives" $ do
            let pgTxSQL =
                    "CREATE TABLE p (id INT) PARTITION BY RANGE (id);\n"
                        <> "CREATE TABLE c PARTITION OF p FOR VALUES FROM (1) TO (10);\n"
                        <> "BEGIN;\n"
                        <> "CREATE INDEX CONCURRENTLY idx_p ON p (id);\n"
                        <> "DROP INDEX CONCURRENTLY idx_p;\n"
                        <> "REINDEX INDEX CONCURRENTLY idx_p;\n"
                        <> "REINDEX DATABASE mydb;\n"
                        <> "ALTER TABLE p DETACH PARTITION c CONCURRENTLY;\n"
                        <> "VACUUM p;\n"
                        <> "CREATE DATABASE other_db;\n"
                        <> "DROP DATABASE other_db;\n"
                        <> "COMMIT;\n"
            pPg <- parseOrFail PostgreSQL pgTxSQL
            let (pgGraph, _, pgDetails) = analyzeStatementsForLintDetailed (parsedInitialSession pPg) (parsedUnits pPg)
                pgReport =
                    analyzeStaticRisksDetailed
                        PostgreSQL
                        (parsedInitialSession pPg)
                        pgTxSQL
                        (parsedUnits pPg)
                        pgGraph
                        pgDetails
                txFindings = filter ((== "transaction-forbidden") . findingCode) (lintFindings pgReport)
            assertEqual "all 8 PG forbidden statements flagged inside BEGIN" 8 (length txFindings)
            assertEqual
                "all transaction-forbidden findings point to BEGIN #3"
                (replicate 8 [3])
                (map (map locStatement . findingRelatedLocations) txFindings)
            assertBool
                "mentions CREATE INDEX CONCURRENTLY"
                (any (("CREATE INDEX CONCURRENTLY" `T.isInfixOf`) . findingMessage) txFindings)
            assertBool
                "mentions DROP INDEX CONCURRENTLY"
                (any (("DROP INDEX CONCURRENTLY" `T.isInfixOf`) . findingMessage) txFindings)
            assertBool
                "mentions DETACH PARTITION CONCURRENTLY"
                (any (("DETACH PARTITION CONCURRENTLY" `T.isInfixOf`) . findingMessage) txFindings)

            -- Cross-file PG transaction opener + SARIF rule registration.
            let fTx = "CREATE TABLE t (id INT);\nBEGIN;\n"
                fIdx = "CREATE INDEX CONCURRENTLY idx_t ON t (id);\n"
            pFTx <- parseOrFail PostgreSQL fTx
            pFIdx <- parseOrFail PostgreSQL fIdx
            let crossReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pFTx)
                        [ MigrationFile "001_tx.sql" fTx (parsedUnits pFTx) False
                        , MigrationFile "002_idx.sql" fIdx (parsedUnits pFIdx) True
                        ]
            case lintFindings crossReport of
                [f] -> do
                    assertEqual "cross-file code" "transaction-forbidden" (findingCode f)
                    assertEqual "cross-file warning severity" SeverityWarning (findingSeverity f)
                    assertBool "cross-file opener ref" ("001_tx.sql:#2" `T.isInfixOf` findingMessage f)
                other -> assertFailure ("expected 1 cross-file tx-forbidden finding, got " ++ show other)
            let sarifVal = renderLintSarif "002_idx.sql" crossReport
                extractRuleIds = parseEither $ withObject "sarif" $ \o -> do
                    runs <- o .: "runs"
                    case runs of
                        (run : _) -> do
                            tool <- run .: "tool"
                            driver <- tool .: "driver"
                            rules <- driver .: "rules"
                            traverse (withObject "rule" (.: "id")) rules
                        [] -> fail "empty runs"
            case extractRuleIds sarifVal of
                Left err -> assertFailure ("invalid SARIF: " ++ err)
                Right ruleIds -> do
                    assertBool
                        "SARIF registers transaction-forbidden"
                        ("transaction-forbidden" `elem` (ruleIds :: [T.Text]))
                    assertBool
                        "SARIF registers invalid-concurrent-refresh"
                        ("invalid-concurrent-refresh" `elem` ruleIds)
                    assertBool "SARIF registers dropped-object-reference" ("dropped-object-reference" `elem` ruleIds)

            -- PG clean cases: allowed inside tx or executed outside tx after COMMIT/ROLLBACK.
            let pgCleanSQL =
                    "CREATE TABLE p (id INT) PARTITION BY RANGE (id);\n"
                        <> "CREATE TABLE c PARTITION OF p FOR VALUES FROM (1) TO (10);\n"
                        <> "CREATE TYPE mood AS ENUM ('ok');\n"
                        <> "CREATE MATERIALIZED VIEW mv AS SELECT id FROM p WITH DATA;\n"
                        <> "CREATE INDEX CONCURRENTLY idx_outside ON p (id);\n"
                        <> "BEGIN;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
                        <> "ALTER TYPE mood ADD VALUE 'calm';\n"
                        <> "ALTER TABLE p DETACH PARTITION c FINALIZE;\n"
                        <> "COMMIT;\n"
                        <> "VACUUM p;\n"
                        <> "BEGIN;\n"
                        <> "ROLLBACK;\n"
                        <> "DROP INDEX CONCURRENTLY idx_outside;\n"
            pPgClean <- parseOrFail PostgreSQL pgCleanSQL
            let pgCleanReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pPgClean)
                        [MigrationFile "clean.sql" pgCleanSQL (parsedUnits pPgClean) True]
            assertEqual
                "no PG false positives for transaction-forbidden"
                []
                (filter ((== "transaction-forbidden") . findingCode) (lintFindings pgCleanReport))

            -- SQLite: VACUUM inside BEGIN or SAVEPOINT warns; outside transaction or in DuckDB is clean.
            let sqliteTxSQL = "BEGIN;\nVACUUM;\nCOMMIT;\nVACUUM;\nSAVEPOINT sp;\nVACUUM;\nRELEASE sp;\n"
            pSq <- parseOrFail SQLite sqliteTxSQL
            let sqReport =
                    analyzeStaticRisksMulti
                        SQLite
                        (parsedInitialSession pSq)
                        [MigrationFile "sq.sql" sqliteTxSQL (parsedUnits pSq) True]
                sqTx = filter ((== "transaction-forbidden") . findingCode) (lintFindings sqReport)
            assertEqual "SQLite flags both in-tx VACUUMs" [2, 6] (map (locStatement . findingLocation) sqTx)
            assertEqual
                "SQLite cites both BEGIN #1 and SAVEPOINT #5 openers"
                [[1], [5]]
                (map (map locStatement . findingRelatedLocations) sqTx)

            -- PG parenthesized REINDEX (CONCURRENTLY) inside BEGIN warns; CONCURRENTLY false does not.
            let pgReindexOptsSQL =
                    "BEGIN;\nREINDEX (CONCURRENTLY) TABLE t;\nREINDEX (CONCURRENTLY false) TABLE t;\nCOMMIT;\n"
            pPgRdx <- parseOrFail PostgreSQL pgReindexOptsSQL
            let pgRdxReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pPgRdx)
                        [MigrationFile "rdx.sql" pgReindexOptsSQL (parsedUnits pPgRdx) True]
                pgRdxTx = filter ((== "transaction-forbidden") . findingCode) (lintFindings pgRdxReport)
            assertEqual
                "REINDEX (CONCURRENTLY) flagged, CONCURRENTLY false clean"
                [2]
                (map (locStatement . findingLocation) pgRdxTx)

            let duckVacSQL = "BEGIN;\nVACUUM;\nCOMMIT;\n"
            pDk <- parseOrFail DuckDB duckVacSQL
            let dkReport =
                    analyzeStaticRisksMulti
                        DuckDB
                        (parsedInitialSession pDk)
                        [MigrationFile "dk.sql" duckVacSQL (parsedUnits pDk) True]
            assertEqual "DuckDB VACUUM inside BEGIN is clean" [] (lintFindings dkReport)
        , testCase "PostgreSQL constraint index attachment retains coupled pg_class name history" $ do
            let setup =
                    [ "CREATE TABLE t(id INT);"
                    , "INSERT INTO t VALUES (1);"
                    , "CREATE UNIQUE INDEX old_idx ON t(id);"
                    , "SELECT id FROM t;"
                    ]
                attach = "ALTER TABLE t ADD CONSTRAINT renamed_key UNIQUE USING INDEX old_idx;"
                reuse =
                    [ "CREATE TABLE old_idx(v INT);"
                    , "INSERT INTO old_idx VALUES (2);"
                    , "SELECT v FROM old_idx;"
                    ]
                destination =
                    [ "CREATE TABLE renamed_key(v INT);"
                    , "INSERT INTO renamed_key VALUES (2);"
                    , "SELECT v FROM renamed_key;"
                    ]
                retained rows = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail PostgreSQL sql
                    let units = parsedUnits parsed
                        statements = map unitStatement units
                        session = parsedInitialSession parsed
                        (graph, _, _, _) = analyzeStatementsForLint session units
                        (kept, _) =
                            staticSliceSQL
                                sql
                                statements
                                (buildRelaxedGraph session statements graph)
                                SliceBackward
                                (IntSet.fromList [4, length rows])
                    assertEqual "fixture parses" (replicate (length rows) Nothing) (map unitParseError units)
                    pure (map (unStatementId . stmtId) kept)
            forM_ [reuse, destination] $ \later -> do
                kept <- retained (setup ++ [attach] ++ later)
                assertBool "reuse or collision keeps possible rename" (5 `elem` kept)
            prior <- retained (setup ++ ["DROP INDEX old_idx;", attach] ++ reuse)
            assertBool "attempted attachment keeps prior actual release" (all (`elem` prior) [5, 6])
            blocker <- retained (setup ++ ["CREATE TABLE renamed_key(v INT);", attach] ++ reuse)
            assertBool "attempted attachment keeps destination occupant" (all (`elem` blocker) [5, 6])
            foreignOwner <-
                retained
                    ( setup
                        ++ [ "DROP INDEX old_idx;"
                           , "CREATE TABLE other(id INT);"
                           , "CREATE UNIQUE INDEX old_idx ON other(id);"
                           , attach
                           ]
                        ++ reuse
                    )
            assertBool "attempted attachment keeps different source owner" (all (`elem` foreignOwner) [5 .. 8])
            forM_
                [ "ALTER TABLE t ADD CONSTRAINT old_idx UNIQUE USING INDEX old_idx;"
                , "ALTER TABLE t ADD UNIQUE USING INDEX old_idx;"
                ]
                $ \sameName -> do
                    same <- retained (setup ++ [sameName] ++ reuse)
                    assertBool "same-name attachment releases no name" (5 `notElem` same)
            other <- retained (setup ++ [attach, "CREATE TABLE unrelated(v INT);", "SELECT v FROM unrelated;"])
            assertBool "unrelated name does not require attachment" (5 `notElem` other)
            rejected <-
                retained (take 2 setup ++ ["CREATE INDEX old_idx ON t(id);", "SELECT id FROM t;", attach] ++ reuse)
            assertBool "unproven attachment preserves attempted release" (5 `elem` rejected)
            rolledBack <- retained (setup ++ ["BEGIN;", attach, "ROLLBACK;"] ++ reuse)
            assertBool "rollback restores name-event snapshot" (6 `notElem` rolledBack)
        , testCase "concurrent materialized-view refresh requires a suitable unique index" $ do
            let cases =
                    [ ([], True)
                    , (["CREATE INDEX idx ON mv(id);"], True)
                    , (["CREATE UNIQUE INDEX idx ON mv(id) WHERE id>0;"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv((id+1));"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv((id));"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv((id::int));"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);", "DROP INDEX idx;"], True)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);", "CREATE INDEX idx ON mv(id);"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);", "CREATE INDEX IF NOT EXISTS idx ON mv(id);"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);", "BEGIN;", "DROP INDEX idx;", "ROLLBACK;"], False)
                    , (["CREATE UNIQUE INDEX idx ON mv(id);", "BEGIN;", "DROP INDEX CONCURRENTLY idx;", "COMMIT;"], False)
                    , (["CREATE UNIQUE INDEX ON mv(id);"], False)
                    , (["DO $$ BEGIN NULL; END $$;"], False)
                    ]
                invalidRefreshes sql = do
                    parsed <- parseOrFail PostgreSQL sql
                    let report =
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession parsed)
                                [MigrationFile "refresh.sql" sql (parsedUnits parsed) True]
                    assertEqual "fixture parses" [] (filter ((== "parse-error") . findingCode) (lintFindings report))
                    pure (filter ((== "invalid-concurrent-refresh") . findingCode) (lintFindings report))
            forM_ cases $ \(setup, rejected) -> do
                let sql =
                        BSC.unlines $
                            ["CREATE MATERIALIZED VIEW mv AS SELECT 1 AS id;"]
                                ++ setup
                                ++ ["REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"]
                findings <- invalidRefreshes sql
                assertEqual (show setup) rejected (not (null findings))
            let collatedSQL =
                    "CREATE MATERIALIZED VIEW mv AS SELECT 'a'::text AS id;\n"
                        <> "CREATE UNIQUE INDEX idx ON mv((id COLLATE \"C\"));\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
            assertEqual "collation is eligible in PostgreSQL" [] =<< invalidRefreshes collatedSQL
            let conditionalSQL =
                    "CREATE MATERIALIZED VIEW IF NOT EXISTS mv AS SELECT 1 AS id WITH NO DATA;\n"
                        <> "REFRESH MATERIALIZED VIEW mv;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
            assertEqual "conditional creation does not prove absent indexes even after population" []
                =<< invalidRefreshes conditionalSQL
        , testCase "anonymous index uncertainty does not suppress unrelated dropped-object findings" $ do
            let sql =
                    "CREATE TABLE t(id INT);\n"
                        <> "DROP TABLE t;\n"
                        <> "CREATE MATERIALIZED VIEW mv AS SELECT 1 AS id;\n"
                        <> "CREATE UNIQUE INDEX ON mv(id);\n"
                        <> "SELECT * FROM t;\n"
            parsed <- parseOrFail PostgreSQL sql
            let report =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession parsed)
                        [MigrationFile "dropped.sql" sql (parsedUnits parsed) True]
                findings = filter ((== "dropped-object-reference") . findingCode) (lintFindings report)
            assertEqual
                "unrelated removed relation still known"
                [5]
                (map (locStatement . findingLocation) findings)
        , testCase "static slices preserve rejected refresh and unknown anonymous index effects" $ do
            let base =
                    [ "CREATE TABLE src(id INT);"
                    , "INSERT INTO src VALUES (1);"
                    , "CREATE MATERIALIZED VIEW mv AS SELECT id FROM src;"
                    ]
                check statements roots retained = do
                    let sql = BSC.unlines statements
                    parsed <- parseOrFail PostgreSQL sql
                    sliced <-
                        either (assertFailure . T.unpack) pure $
                            staticSliceMultiSQL
                                PostgreSQL
                                (parsedInitialSession parsed)
                                [MigrationFile "refresh.sql" sql (parsedUnits parsed) True]
                                SliceBackward
                                (map SliceLineOnly roots)
                                []
                    assertBool "index operation retained" (retained `BSC.isInfixOf` msrCombinedSQL sliced)
            check
                ( base
                    ++ [ "CREATE UNIQUE INDEX idx ON mv(id);"
                       , "SELECT id FROM mv;"
                       , "DROP INDEX idx;"
                       , "INSERT INTO src VALUES (2);"
                       , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                       , "SELECT id FROM mv;"
                       ]
                )
                [5, 9]
                "DROP INDEX idx"
            check
                ( base
                    ++ [ "CREATE UNIQUE INDEX idx ON mv(id);"
                       , "SELECT id FROM mv;"
                       , "DROP INDEX idx;"
                       , "CREATE UNIQUE INDEX partial ON mv(id) WHERE id>0;"
                       , "INSERT INTO src VALUES (2);"
                       , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                       , "SELECT id FROM mv;"
                       ]
                )
                [5, 10]
                "DROP INDEX idx"
            check
                ( base
                    ++ [ "CREATE UNIQUE INDEX ON mv(id);"
                       , "INSERT INTO src VALUES (2);"
                       , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                       , "SELECT id FROM mv;"
                       ]
                )
                [7]
                "CREATE UNIQUE INDEX ON mv(id)"
            check
                ( base
                    ++ [ "CREATE UNIQUE INDEX idx ON mv(id);"
                       , "BEGIN;"
                       , "DROP INDEX CONCURRENTLY idx;"
                       , "COMMIT;"
                       , "INSERT INTO src VALUES (2);"
                       , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                       , "SELECT id FROM mv;"
                       ]
                )
                [10]
                "BEGIN;\nDROP INDEX CONCURRENTLY idx;\nCOMMIT;"
        , testCase
            "conditional materialized-view recreation keeps population certainty only for proven vacancy"
            $ do
                let setup =
                        "CREATE MATERIALIZED VIEW public.mv AS SELECT 1 AS id;\n"
                            <> "DROP MATERIALIZED VIEW public.mv;\n"
                    target =
                        "CREATE MATERIALIZED VIEW IF NOT EXISTS public.mv AS SELECT 1 AS id WITH NO DATA;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY public.mv;\n"
                context <- parseOrFail PostgreSQL setup
                current <- parseOrFail PostgreSQL target
                let report =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession context)
                            [ MigrationFile "001.sql" setup (parsedUnits context) False
                            , MigrationFile "002.sql" target (parsedUnits current) True
                            ]
                case filter ((== "invalid-concurrent-refresh") . findingCode) (lintFindings report) of
                    [finding] -> do
                        assertEqual "target refresh line" 2 (locStatement (findingLocation finding))
                        assertEqual "related recreation" [1] (map locStatement (findingRelatedLocations finding))
                        assertBool
                            "population diagnosis"
                            ("requires a populated materialized view" `T.isInfixOf` findingMessage finding)
                    other -> assertFailure (show other)
                let uncertainCases =
                        [ target
                        , setup
                            <> "DO $$ BEGIN EXECUTE 'CREATE MATERIALIZED VIEW public.mv AS SELECT 1 AS id'; EXECUTE 'CREATE UNIQUE INDEX idx ON public.mv(id)'; END $$;\n"
                            <> target
                        , "CREATE MATERIALIZED VIEW public.mv AS SELECT 1 AS id;\n"
                            <> "CREATE UNIQUE INDEX idx ON public.mv(id);\n"
                            <> "BEGIN;\nDROP MATERIALIZED VIEW public.mv;\nROLLBACK;\n"
                            <> target
                        ]
                forM_ uncertainCases $ \sql -> do
                    parsed <- parseOrFail PostgreSQL sql
                    let uncertainReport =
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession parsed)
                                [MigrationFile "uncertain.sql" sql (parsedUnits parsed) True]
                    assertEqual
                        "uncertain or skipped conditional CREATE does not prove unpopulated view"
                        []
                        (filter ((== "invalid-concurrent-refresh") . findingCode) (lintFindings uncertainReport))
        , testCase "lint flags invalid concurrent materialized view refresh across files" $ do
            let mvInit =
                    "CREATE TABLE items (id INT);\n"
                        <> "CREATE MATERIALIZED VIEW mv_empty AS SELECT id FROM items WITH NO DATA;\n"
                        <> "CREATE MATERIALIZED VIEW mv_full AS SELECT id FROM items WITH DATA;\n"
                        <> "CREATE UNIQUE INDEX mv_empty_id ON mv_empty(id);\n"
                mvOps =
                    "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_empty;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_full WITH NO DATA;\n"
                        <> "REFRESH MATERIALIZED VIEW mv_empty;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_empty;\n"
                        <> "REFRESH MATERIALIZED VIEW mv_full WITH NO DATA;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_full;\n"
                        <> "REFRESH MATERIALIZED VIEW CONCURRENTLY ext_mv;\n"
            pInit <- parseOrFail PostgreSQL mvInit
            pOps <- parseOrFail PostgreSQL mvOps
            let mvReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pInit)
                        [ MigrationFile "001_mv.sql" mvInit (parsedUnits pInit) False
                        , MigrationFile "002_refresh.sql" mvOps (parsedUnits pOps) True
                        ]
            case lintFindings mvReport of
                [f1, f2, f3] -> do
                    assertEqual
                        "all 3 invalid-concurrent-refresh"
                        (replicate 3 "invalid-concurrent-refresh")
                        (map findingCode [f1, f2, f3])
                    assertEqual
                        "flagged statements are #1, #2, #6"
                        [1, 2, 6]
                        (map (locStatement . findingLocation) [f1, f2, f3])
                    assertBool
                        "f1 cites cross-file CREATE WITH NO DATA"
                        ("001_mv.sql:#2" `T.isInfixOf` findingMessage f1)
                    assertBool
                        "f2 cites WITH NO DATA conflict"
                        ("cannot be used with WITH NO DATA" `T.isInfixOf` findingMessage f2)
                    assertBool "f3 cites local REFRESH WITH NO DATA #5" ("#5" `T.isInfixOf` findingMessage f3)
                    assertEqual "f3 related local statement" [5] (map locStatement (findingRelatedLocations f3))
                other -> assertFailure ("expected 3 invalid-concurrent-refresh findings, got " ++ show other)
        , testCase
            "lint reports live dependents for TRUNCATE FK, DROP SCHEMA, DROP SEQUENCE, DROP TYPE, and DROP DOMAIN"
            $ do
                -- 1. TRUNCATE FK restrict, co-truncated pair, and transitive CASCADE.
                let truncFkSQL =
                        "CREATE TABLE gp (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE parent (id INT PRIMARY KEY, gp_id INT REFERENCES gp(id));\n"
                            <> "CREATE TABLE child (id INT PRIMARY KEY, p_id INT CONSTRAINT fk_cp REFERENCES parent(id));\n"
                            <> "TRUNCATE parent;\n"
                            <> "TRUNCATE parent, child;\n"
                            <> "TRUNCATE gp CASCADE;\n"
                pTruncFk <- parseOrFail PostgreSQL truncFkSQL
                let truncFkReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pTruncFk)
                            [MigrationFile "trunc_fk.sql" truncFkSQL (parsedUnits pTruncFk) True]
                case lintFindings truncFkReport of
                    [restrictF, jointF, cascadeF] -> do
                        assertEqual "restrict TRUNCATE warns" SeverityWarning (findingSeverity restrictF)
                        assertEqual
                            "restrict TRUNCATE lists child FK"
                            [DependentObject DepForeignKey "public.child.fk_cp"]
                            (findingDependents restrictF)
                        assertEqual "co-truncated TRUNCATE stays info" SeverityInfo (findingSeverity jointF)
                        assertEqual "co-truncated TRUNCATE targets merged" ["parent", "child"] (findingTargets jointF)
                        assertEqual "co-truncated TRUNCATE has no unmentioned FK dependents" [] (findingDependents jointF)
                        assertEqual "CASCADE TRUNCATE warns" SeverityWarning (findingSeverity cascadeF)
                        assertEqual
                            "CASCADE TRUNCATE transitively lists cascaded tables"
                            [DependentObject DepTable "public.child", DependentObject DepTable "public.parent"]
                            (findingDependents cascadeF)
                    other -> assertFailure ("expected 3 TRUNCATE FK findings, got " ++ show other)

                -- MySQL SET FOREIGN_KEY_CHECKS = 0 suppresses TRUNCATE FK conflict.
                let myFkOff =
                        "CREATE TABLE p (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE c (id INT, p_id INT, FOREIGN KEY (p_id) REFERENCES p(id));\n"
                            <> "SET FOREIGN_KEY_CHECKS = 0;\n"
                            <> "TRUNCATE TABLE p;\n"
                pMyFkOff <- parseOrFail MySQL myFkOff
                let myFkOffReport =
                        analyzeStaticRisksMulti
                            MySQL
                            (parsedInitialSession pMyFkOff)
                            [MigrationFile "my_fk.sql" myFkOff (parsedUnits pMyFkOff) True]
                case lintFindings myFkOffReport of
                    [f] -> assertEqual "FOREIGN_KEY_CHECKS=0 omits FK dependents" [] (findingDependents f)
                    other -> assertFailure ("expected 1 MySQL TRUNCATE finding, got " ++ show other)

                -- 2. DROP SCHEMA live contents + external dependents vs empty schema.
                let schemaSQL =
                        "CREATE SCHEMA app;\n"
                            <> "CREATE SCHEMA empty_s;\n"
                            <> "CREATE TYPE app.mood AS ENUM ('ok');\n"
                            <> "CREATE DOMAIN app.email AS TEXT;\n"
                            <> "CREATE SEQUENCE app.s_id;\n"
                            <> "CREATE TABLE app.users (id INT PRIMARY KEY, m app.mood, e app.email);\n"
                            <> "CREATE VIEW app.v_users AS SELECT id FROM app.users;\n"
                            <> "CREATE TABLE public.orders (id INT, user_id INT CONSTRAINT fk_u REFERENCES app.users(id));\n"
                            <> "DROP SCHEMA app;\n"
                            <> "DROP SCHEMA empty_s;\n"
                pSch <- parseOrFail PostgreSQL schemaSQL
                let schReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pSch)
                            [MigrationFile "sch.sql" schemaSQL (parsedUnits pSch) True]
                case lintFindings schReport of
                    [appDrop, emptyDrop] -> do
                        assertEqual "nonempty DROP SCHEMA warns" SeverityWarning (findingSeverity appDrop)
                        let deps = Set.fromList (findingDependents appDrop)
                        assertBool "lists schema table" (Set.member (DependentObject DepTable "app.users") deps)
                        assertBool "lists schema view" (Set.member (DependentObject DepView "app.v_users") deps)
                        assertBool "lists schema sequence" (Set.member (DependentObject DepSequence "app.s_id") deps)
                        assertBool "lists schema type" (Set.member (DependentObject DepType "app.mood") deps)
                        assertBool "lists schema domain" (Set.member (DependentObject DepDomain "app.email") deps)
                        assertBool
                            "lists external FK"
                            (Set.member (DependentObject DepForeignKey "public.orders.fk_u") deps)
                        assertEqual "empty DROP SCHEMA stays info" SeverityInfo (findingSeverity emptyDrop)
                        assertEqual "empty DROP SCHEMA has no dependents" [] (findingDependents emptyDrop)
                    other -> assertFailure ("expected 2 DROP SCHEMA findings, got " ++ show other)

                -- 3. DROP SEQUENCE bound default owners (PostgreSQL + DuckDB).
                let pgSeqSQL =
                        "CREATE SEQUENCE s1;\n"
                            <> "CREATE SEQUENCE s2;\n"
                            <> "CREATE SEQUENCE s_unused;\n"
                            <> "CREATE TABLE t1 (id INT DEFAULT nextval('s1'));\n"
                            <> "CREATE TABLE t2 (id INT DEFAULT nextval('s2'::regclass));\n"
                            <> "DROP SEQUENCE s1;\n"
                            <> "DROP SEQUENCE s2;\n"
                            <> "DROP SEQUENCE s_unused;\n"
                pPgSeq <- parseOrFail PostgreSQL pgSeqSQL
                let pgSeqReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pPgSeq)
                            [MigrationFile "pg_seq.sql" pgSeqSQL (parsedUnits pPgSeq) True]
                case lintFindings pgSeqReport of
                    [d1, d2, dUnused] -> do
                        assertEqual "s1 lists t1" [DependentObject DepTable "public.t1"] (findingDependents d1)
                        assertEqual "s2 lists t2" [DependentObject DepTable "public.t2"] (findingDependents d2)
                        assertEqual "s_unused stays info" SeverityInfo (findingSeverity dUnused)
                        assertEqual "s_unused has no dependents" [] (findingDependents dUnused)
                    other -> assertFailure ("expected 3 PG DROP SEQUENCE findings, got " ++ show other)

                let duckSeqSQL =
                        "CREATE SEQUENCE s_duck;\n"
                            <> "CREATE TABLE t_duck (id INT DEFAULT nextval('s_duck'));\n"
                            <> "DROP SEQUENCE s_duck;\n"
                pDuckSeq <- parseOrFail DuckDB duckSeqSQL
                let duckSeqReport =
                        analyzeStaticRisksMulti
                            DuckDB
                            (parsedInitialSession pDuckSeq)
                            [MigrationFile "duck_seq.sql" duckSeqSQL (parsedUnits pDuckSeq) True]
                case lintFindings duckSeqReport of
                    [dDuck] ->
                        assertEqual
                            "DuckDB DROP SEQUENCE lists bound table"
                            [DependentObject DepTable "main.t_duck"]
                            (findingDependents dDuck)
                    other -> assertFailure ("expected 1 DuckDB DROP SEQUENCE finding, got " ++ show other)

                -- 4. DROP TYPE and DROP DOMAIN dependents (including PG DROP TYPE on domain).
                let pgTypeSQL =
                        "CREATE TYPE mood AS ENUM ('ok', 'sad');\n"
                            <> "CREATE DOMAIN d_mood AS mood;\n"
                            <> "CREATE TABLE t_m (m mood, dm d_mood);\n"
                            <> "DROP TYPE mood;\n"
                            <> "DROP DOMAIN d_mood;\n"
                            <> "DROP TYPE d_mood;\n"
                pPgType <- parseOrFail PostgreSQL pgTypeSQL
                let pgTypeReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pPgType)
                            [MigrationFile "pg_type.sql" pgTypeSQL (parsedUnits pPgType) True]
                case lintFindings pgTypeReport of
                    [dropMood, dropDom, dropDomViaType] -> do
                        assertEqual
                            "DROP TYPE mood lists dependent domain and table"
                            [DependentObject DepTable "public.t_m", DependentObject DepDomain "public.d_mood"]
                            (findingDependents dropMood)
                        assertEqual
                            "DROP DOMAIN d_mood lists dependent table"
                            [DependentObject DepTable "public.t_m"]
                            (findingDependents dropDom)
                        assertEqual
                            "PG DROP TYPE on domain lists dependent table"
                            [DependentObject DepTable "public.t_m"]
                            (findingDependents dropDomViaType)
                    other -> assertFailure ("expected 3 PG type/domain findings, got " ++ show other)
        , testCase "lint detects same-sequence use-after-drop and use-after-rename with zero false positives" $ do
            -- 1. Cross-file DROP TABLE followed by SELECT / INSERT / ALTER.
            let m1 = "CREATE TABLE users (id INT PRIMARY KEY, email TEXT);\n"
                m2 = "DROP TABLE users;\n"
                m3 =
                    "SELECT id FROM users;\n"
                        <> "INSERT INTO users (id) VALUES (1);\n"
                        <> "ALTER TABLE users ADD COLUMN age INT;\n"
            pm1 <- parseOrFail PostgreSQL m1
            pm2 <- parseOrFail PostgreSQL m2
            pm3 <- parseOrFail PostgreSQL m3
            let dropRefReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pm1)
                        [ MigrationFile "001_schema.sql" m1 (parsedUnits pm1) False
                        , MigrationFile "002_drop.sql" m2 (parsedUnits pm2) False
                        , MigrationFile "003_use.sql" m3 (parsedUnits pm3) True
                        ]
                dropRefs = filter ((== "dropped-object-reference") . findingCode) (lintFindings dropRefReport)
            assertEqual
                "all 3 post-drop statements flagged"
                [1, 2, 3]
                (map (locStatement . findingLocation) dropRefs)
            assertBool
                "cross-file drop ref cites 002_drop.sql:#1"
                (all (("002_drop.sql:#1" `T.isInfixOf`) . findingMessage) dropRefs)

            -- 2. RENAME TABLE and RENAME COLUMN + external DROP/RENAME + DROP COLUMN across DML/DDL.
            let renameAndColSQL =
                    "CREATE TABLE legacy (id INT);\n"
                        <> "ALTER TABLE legacy RENAME TO accounts;\n"
                        <> "SELECT * FROM legacy;\n"
                        <> "CREATE TABLE orders (id INT, user_id INT, email TEXT, old_note TEXT);\n"
                        <> "ALTER TABLE orders DROP COLUMN email;\n"
                        <> "ALTER TABLE orders RENAME COLUMN old_note TO note;\n"
                        <> "SELECT email FROM orders;\n"
                        <> "SELECT o.email FROM orders o JOIN accounts a ON o.user_id = a.id;\n"
                        <> "UPDATE orders SET email = 'x';\n"
                        <> "UPDATE orders SET id = 1 WHERE email = 'x';\n"
                        <> "DELETE FROM orders WHERE email = 'x';\n"
                        <> "INSERT INTO orders (email) VALUES ('x');\n"
                        <> "CREATE INDEX idx_e ON orders (email);\n"
                        <> "ALTER TABLE orders ALTER COLUMN email SET NOT NULL;\n"
                        <> "SELECT old_note FROM orders;\n"
                        <> "DROP TABLE ext_legacy;\n"
                        <> "SELECT * FROM ext_legacy;\n"
                        <> "ALTER TABLE ext_a RENAME TO ext_b;\n"
                        <> "SELECT * FROM ext_a;\n"
                        <> "CREATE TYPE mood AS ENUM ('ok');\n"
                        <> "CREATE TABLE moods (id INT, m mood);\n"
                        <> "DROP TYPE mood CASCADE;\n"
                        <> "SELECT m FROM moods;\n"
            pRC <- parseOrFail PostgreSQL renameAndColSQL
            let rcReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pRC)
                        [MigrationFile "rc.sql" renameAndColSQL (parsedUnits pRC) True]
                rcRefs = filter ((== "dropped-object-reference") . findingCode) (lintFindings rcReport)
            assertEqual
                "every dropped/renamed relation and column use is flagged"
                [3, 7, 8, 9, 10, 11, 12, 13, 14, 15, 17, 19, 23]
                (map (locStatement . findingLocation) rcRefs)
            assertBool
                "relation rename message includes destination"
                (any (("renamed to public.accounts at #2" `T.isInfixOf`) . findingMessage) rcRefs)
            assertBool
                "column rename message includes destination"
                (any (("renamed to note at #6" `T.isInfixOf`) . findingMessage) rcRefs)

            -- 3. Zero false positives matrix.
            let cleanMatrixSQL =
                    "CREATE TABLE users (id INT, email TEXT);\n"
                        <> "DROP TABLE users;\n"
                        <> "DROP TABLE IF EXISTS users;\n"
                        <> "ALTER TABLE IF EXISTS users ADD COLUMN x INT;\n"
                        <> "CREATE TABLE users (id INT, email TEXT);\n"
                        <> "SELECT id, email FROM users;\n"
                        <> "ALTER TABLE users DROP COLUMN email;\n"
                        <> "ALTER TABLE users DROP COLUMN IF EXISTS email;\n"
                        <> "ALTER TABLE users ADD COLUMN email TEXT;\n"
                        <> "SELECT email FROM users;\n"
                        <> "BEGIN;\n"
                        <> "DROP TABLE users;\n"
                        <> "ROLLBACK;\n"
                        <> "SELECT id FROM users;\n"
                        <> "BEGIN;\n"
                        <> "ALTER TABLE users DROP COLUMN email;\n"
                        <> "ROLLBACK;\n"
                        <> "SELECT email FROM users;\n"
                        <> "CREATE TEMP TABLE ext_t (id INT);\n"
                        <> "DROP TABLE ext_t;\n"
                        <> "SELECT id FROM ext_t;\n"
                        <> "SELECT a, b FROM never_defined_tbl;\n"
                        <> "CREATE TABLE t1 (id INT, x INT);\n"
                        <> "CREATE TABLE t2 (id INT, x INT);\n"
                        <> "ALTER TABLE t1 DROP COLUMN x;\n"
                        <> "SELECT x FROM t1 JOIN t2 ON t1.id = t2.id;\n"
                        <> "SELECT id AS x FROM t1 ORDER BY x;\n"
                        <> "DROP TABLE t2;\n"
                        <> "WITH t2 AS (SELECT 1 AS x) SELECT x FROM t2;\n"
                        <> "ALTER TABLE t1 ADD COLUMN x INT, ALTER COLUMN x SET NOT NULL;\n"
                        <> "SELECT x FROM t1;\n"
            pCleanM <- parseOrFail PostgreSQL cleanMatrixSQL
            let cleanMReport =
                    analyzeStaticRisksMulti
                        PostgreSQL
                        (parsedInitialSession pCleanM)
                        [MigrationFile "clean_matrix.sql" cleanMatrixSQL (parsedUnits pCleanM) True]
            assertEqual
                "zero dropped-object-reference false positives across all clean patterns"
                []
                (filter ((== "dropped-object-reference") . findingCode) (lintFindings cleanMReport))

            -- MySQL atomic RENAME TABLE swap reusing a previously dropped temp table name.
            let mysqlSwapSQL =
                    "CREATE TABLE a (id INT);\n"
                        <> "CREATE TABLE b (id INT);\n"
                        <> "CREATE TABLE t_swap (id INT);\n"
                        <> "DROP TABLE t_swap;\n"
                        <> "RENAME TABLE a TO t_swap, b TO a, t_swap TO b;\n"
            pSwap <- parseOrFail MySQL mysqlSwapSQL
            let swapReport =
                    analyzeStaticRisksMulti
                        MySQL
                        (parsedInitialSession pSwap)
                        [MigrationFile "swap.sql" mysqlSwapSQL (parsedUnits pSwap) True]
            assertEqual
                "MySQL RENAME TABLE swap has zero dropped-object-reference false positives"
                []
                (filter ((== "dropped-object-reference") . findingCode) (lintFindings swapReport))
        , testCase
            "lint handles multi-schema resolution, aliases, opaque DDL, PG DROP DATABASE, altered defaults, and cascades"
            $ do
                -- 1. Multi-schema search_path, SQLite ATTACH, and DuckDB USE fallback do not false-positive.
                let pgSearchPathSQL =
                        "CREATE SCHEMA app;\n"
                            <> "SET search_path = app, public;\n"
                            <> "CREATE TABLE app.users (id INT);\n"
                            <> "DROP TABLE app.users;\n"
                            <> "SELECT * FROM users;\n"
                            <> "SELECT * FROM app.users;\n"
                pPgSp <- parseOrFail PostgreSQL pgSearchPathSQL
                let pgSpRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pPgSp)
                                    [MigrationFile "sp.sql" pgSearchPathSQL (parsedUnits pPgSp) True]
                assertEqual
                    "PG search_path skips unqualified fallback, flags explicit app.users"
                    [6]
                    (map (locStatement . findingLocation) pgSpRefs)

                let sqliteAttachSQL =
                        "ATTACH DATABASE ':memory:' AS aux;\n"
                            <> "CREATE TABLE main.t (id INT);\n"
                            <> "DROP TABLE main.t;\n"
                            <> "SELECT * FROM t;\n"
                pSqAtt <- parseOrFail SQLite sqliteAttachSQL
                let sqAttRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqAtt)
                                    [MigrationFile "sq_att.sql" sqliteAttachSQL (parsedUnits pSqAtt) True]
                assertEqual "SQLite ATTACH suppresses unqualified fallback" [] sqAttRefs

                let duckUseSQL =
                        "CREATE SCHEMA s1;\n"
                            <> "USE s1;\n"
                            <> "CREATE TABLE s1.t (id INT);\n"
                            <> "DROP TABLE s1.t;\n"
                            <> "SELECT * FROM t;\n"
                pDuckUse <- parseOrFail DuckDB duckUseSQL
                let duckUseRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    DuckDB
                                    (parsedInitialSession pDuckUse)
                                    [MigrationFile "duck_use.sql" duckUseSQL (parsedUnits pDuckUse) True]
                assertEqual "DuckDB USE s1 suppresses unqualified fallback to main" [] duckUseRefs

                -- 2. Alias column lists, 3-way JOIN USING, unaliased subquery/SRF, AliasGroup, and CTE shadowing.
                let scopeCleanPgSQL =
                        "CREATE TABLE t (id INT, old_col TEXT, unnest INT);\n"
                            <> "CREATE TABLE a (id INT, k INT, x INT);\n"
                            <> "CREATE TABLE b (id INT, k INT, x INT);\n"
                            <> "CREATE TABLE c (id INT, k INT);\n"
                            <> "ALTER TABLE t DROP COLUMN old_col;\n"
                            <> "ALTER TABLE t DROP COLUMN unnest;\n"
                            <> "ALTER TABLE a DROP COLUMN k;\n"
                            <> "ALTER TABLE a DROP COLUMN x;\n"
                            <> "SELECT u.old_col FROM t AS u(old_col);\n"
                            <> "SELECT old_col FROM t AS u(old_col);\n"
                            <> "SELECT u.old_col FROM t AS u(old_col), t;\n"
                            <> "SELECT * FROM a JOIN b ON a.id = b.id JOIN c USING (k);\n"
                            <> "SELECT unnest FROM t, unnest(ARRAY[1, 2]);\n"
                            <> "WITH cte AS (SELECT id, x FROM b) SELECT g.x FROM (a JOIN cte ON a.id = cte.id) AS g;\n"
                            <> "SELECT (WITH a AS (SELECT 1 AS x) SELECT a.x FROM a) FROM a;\n"
                pScPg <- parseOrFail PostgreSQL scopeCleanPgSQL
                let scPgRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pScPg)
                                    [MigrationFile "scope_clean.sql" scopeCleanPgSQL (parsedUnits pScPg) True]
                assertEqual
                    "zero false positives on alias lists, 3-way USING, SRF, AliasGroup, CTE shadow"
                    []
                    scPgRefs

                -- 2-way bare JOIN USING still catches dropped join key, and EXPLAIN INSERT catches dropped source col.
                let scopeCatchPgSQL =
                        "CREATE TABLE a (id INT, k INT);\n"
                            <> "CREATE TABLE c (id INT, k INT);\n"
                            <> "CREATE TABLE dst (id INT);\n"
                            <> "ALTER TABLE a DROP COLUMN k;\n"
                            <> "SELECT * FROM a JOIN c USING (k);\n"
                            <> "EXPLAIN INSERT INTO dst SELECT k FROM a;\n"
                pScCatch <- parseOrFail PostgreSQL scopeCatchPgSQL
                let scCatchRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pScCatch)
                                    [MigrationFile "scope_catch.sql" scopeCatchPgSQL (parsedUnits pScCatch) True]
                assertEqual
                    "2-way USING and EXPLAIN INSERT catch dropped column"
                    [5, 6]
                    (map (locStatement . findingLocation) scCatchRefs)

                -- SQLite unaliased subquery and rowid/oid unmasking.
                let sqliteCleanSQL =
                        "CREATE TABLE t (id INT, x INT, oid TEXT);\n"
                            <> "CREATE TABLE s (x INT);\n"
                            <> "ALTER TABLE t DROP COLUMN x;\n"
                            <> "ALTER TABLE t DROP COLUMN oid;\n"
                            <> "SELECT x FROM t, (SELECT x FROM s);\n"
                            <> "SELECT oid FROM t;\n"
                pSqCl <- parseOrFail SQLite sqliteCleanSQL
                let sqClRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqCl)
                                    [MigrationFile "sq_clean.sql" sqliteCleanSQL (parsedUnits pSqCl) True]
                assertEqual "SQLite unaliased subquery and implicit oid unmasking are clean" [] sqClRefs

                -- 3. ALTER TABLE IF EXISTS RENAME / ATTACH PARTITION, PG DROP DATABASE, altered PG sequence default.
                let pgEdgeSQL =
                        "CREATE TABLE users (id INT, legacy TEXT);\n"
                            <> "CREATE TABLE p (id INT) PARTITION BY RANGE (id);\n"
                            <> "CREATE TABLE c (id INT);\n"
                            <> "DROP TABLE users;\n"
                            <> "DROP TABLE p;\n"
                            <> "ALTER TABLE IF EXISTS users RENAME TO accounts;\n"
                            <> "ALTER TABLE IF EXISTS users RENAME COLUMN legacy TO note;\n"
                            <> "ALTER TABLE IF EXISTS p ATTACH PARTITION c FOR VALUES FROM (1) TO (10);\n"
                            <> "CREATE TABLE public.live_tbl (id INT);\n"
                            <> "DROP DATABASE public;\n"
                            <> "CREATE SEQUENCE s1;\n"
                            <> "CREATE TABLE t_seq (id INT DEFAULT nextval('s1'));\n"
                            <> "ALTER TABLE t_seq ALTER COLUMN id SET DEFAULT 0;\n"
                            <> "DROP SEQUENCE s1;\n"
                pPgEdge <- parseOrFail PostgreSQL pgEdgeSQL
                let pgEdgeReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pPgEdge)
                            [MigrationFile "pg_edge.sql" pgEdgeSQL (parsedUnits pPgEdge) True]
                assertEqual
                    "IF EXISTS RENAME and ATTACH PARTITION do not trigger dropped-object-reference"
                    []
                    (filter ((== "dropped-object-reference") . findingCode) (lintFindings pgEdgeReport))
                let dropDbFindings = filter ((== 10) . locStatement . findingLocation) (lintFindings pgEdgeReport)
                    dropSeqFindings = filter ((== 14) . locStatement . findingLocation) (lintFindings pgEdgeReport)
                assertEqual
                    "PG DROP DATABASE public has no schema dependents"
                    [[]]
                    (map findingDependents dropDbFindings)
                assertEqual
                    "PG DROP SEQUENCE after SET DEFAULT 0 has no dependents"
                    [[]]
                    (map findingDependents dropSeqFindings)

                -- 4. Opaque DDL invalidation: PG DO block (dropped table + MV population), SET SCHEMA, ClickHouse ATTACH/EXCHANGE.
                let pgOpaqueSQL =
                        "CREATE TABLE t (id INT);\n"
                            <> "CREATE MATERIALIZED VIEW mv AS SELECT id FROM t WITH NO DATA;\n"
                            <> "DROP TABLE t;\n"
                            <> "DO $$ BEGIN EXECUTE 'CREATE TABLE t (id INT)'; END $$;\n"
                            <> "SELECT id FROM t;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
                            <> "CREATE SCHEMA s2;\n"
                            <> "CREATE TABLE s2.m (id INT);\n"
                            <> "DROP TABLE s2.m;\n"
                            <> "CREATE TABLE public.m (id INT);\n"
                            <> "ALTER TABLE public.m SET SCHEMA s2;\n"
                            <> "SELECT id FROM s2.m;\n"
                pPgOp <- parseOrFail PostgreSQL pgOpaqueSQL
                let pgOpFindings =
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pPgOp)
                                [MigrationFile "pg_opaque.sql" pgOpaqueSQL (parsedUnits pPgOp) True]
                assertEqual
                    "DO and SET SCHEMA clear dropped-object-reference and unpopulated-MV certainty"
                    []
                    ( filter
                        (\f -> findingCode f `elem` ["dropped-object-reference", "invalid-concurrent-refresh"])
                        pgOpFindings
                    )

                let chOpaqueSQL =
                        "CREATE TABLE t (id Int32) ENGINE = MergeTree ORDER BY id;\n"
                            <> "DROP TABLE t;\n"
                            <> "ATTACH TABLE t (id Int32) ENGINE = MergeTree ORDER BY id;\n"
                            <> "SELECT id FROM t;\n"
                            <> "CREATE TABLE a (id Int32, x Int32) ENGINE = MergeTree ORDER BY id;\n"
                            <> "CREATE TABLE b (id Int32, x Int32) ENGINE = MergeTree ORDER BY id;\n"
                            <> "ALTER TABLE a DROP COLUMN x;\n"
                            <> "EXCHANGE TABLES a AND b;\n"
                            <> "SELECT x FROM a;\n"
                pChOp <- parseOrFail ClickHouse chOpaqueSQL
                let chOpRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChOp)
                                    [MigrationFile "ch_opaque.sql" chOpaqueSQL (parsedUnits pChOp) True]
                assertEqual "ClickHouse ATTACH TABLE and EXCHANGE TABLES have zero false positives" [] chOpRefs

                -- 5. MySQL multi-action ALTER TABLE and mixed-qualification RENAME TABLE swap.
                let myMultiSQL =
                        "USE app;\n"
                            <> "CREATE TABLE t (id INT, a INT, b INT);\n"
                            <> "ALTER TABLE t DROP COLUMN a;\n"
                            <> "ALTER TABLE t ADD COLUMN a INT, RENAME COLUMN a TO a2;\n"
                            <> "ALTER TABLE t RENAME COLUMN b TO a, MODIFY COLUMN a BIGINT;\n"
                            <> "CREATE TABLE x (id INT);\n"
                            <> "CREATE TABLE y (id INT);\n"
                            <> "CREATE TABLE t_swap (id INT);\n"
                            <> "DROP TABLE t_swap;\n"
                            <> "RENAME TABLE x TO app.t_swap, y TO x, t_swap TO y;\n"
                pMyMulti <- parseOrFail MySQL myMultiSQL
                let myMultiRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    MySQL
                                    (parsedInitialSession pMyMulti)
                                    [MigrationFile "my_multi.sql" myMultiSQL (parsedUnits pMyMulti) True]
                assertEqual "MySQL multi-action ALTER and qualified RENAME swap are clean" [] myMultiRefs

                let mariaIfExistsMultiSQL =
                        "CREATE TABLE t (id INT, a INT);\n"
                            <> "ALTER TABLE t DROP COLUMN a;\n"
                            <> "ALTER TABLE IF EXISTS t ADD COLUMN a INT, RENAME COLUMN a TO a2;\n"
                pMariaMulti <- parseOrFail MariaDB mariaIfExistsMultiSQL
                let mariaMultiRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    MariaDB
                                    (parsedInitialSession pMariaMulti)
                                    [MigrationFile "maria_multi.sql" mariaIfExistsMultiSQL (parsedUnits pMariaMulti) True]
                assertEqual "MariaDB ALTER TABLE IF EXISTS ADD+RENAME on live table is clean" [] mariaMultiRefs

                -- 6. CREATE TABLE LIKE dropped_t, DROP COLUMN CASCADE views, multi-target DROP SCHEMA, MV ROLLBACK.
                let mediumChecksSQL =
                        "CREATE TABLE tpl (id INT);\n"
                            <> "DROP TABLE tpl;\n"
                            <> "CREATE TABLE copy_t (LIKE tpl);\n"
                            <> "CREATE TABLE base (id INT, x INT);\n"
                            <> "CREATE VIEW v_base AS SELECT id, x FROM base;\n"
                            <> "ALTER TABLE base DROP COLUMN x CASCADE;\n"
                            <> "SELECT * FROM v_base;\n"
                            <> "CREATE SCHEMA s1;\n"
                            <> "CREATE SCHEMA s2;\n"
                            <> "CREATE TABLE s1.p (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE s2.c (id INT, p_id INT CONSTRAINT fk_p REFERENCES s1.p(id));\n"
                            <> "DROP SCHEMA s1, s2 CASCADE;\n"
                            <> "CREATE TABLE mv_src (id INT);\n"
                            <> "CREATE MATERIALIZED VIEW mv_rb AS SELECT id FROM mv_src WITH DATA;\n"
                            <> "CREATE UNIQUE INDEX mv_rb_id ON mv_rb(id);\n"
                            <> "BEGIN;\n"
                            <> "REFRESH MATERIALIZED VIEW mv_rb WITH NO DATA;\n"
                            <> "ROLLBACK;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_rb;\n"
                            <> "CREATE MATERIALIZED VIEW mv_sp AS SELECT id FROM mv_src WITH NO DATA;\n"
                            <> "BEGIN;\n"
                            <> "SAVEPOINT sp1;\n"
                            <> "REFRESH MATERIALIZED VIEW mv_sp;\n"
                            <> "ROLLBACK TO SAVEPOINT sp1;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_sp;\n"
                            <> "COMMIT;\n"
                pMed <- parseOrFail PostgreSQL mediumChecksSQL
                let medReport =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pMed)
                            [MigrationFile "med.sql" mediumChecksSQL (parsedUnits pMed) True]
                    medDropped = filter ((== "dropped-object-reference") . findingCode) (lintFindings medReport)
                    medRefresh = filter ((== "invalid-concurrent-refresh") . findingCode) (lintFindings medReport)
                    medSchema = filter ((== 12) . locStatement . findingLocation) (lintFindings medReport)
                assertEqual
                    "LIKE dropped_t (#3) and CASCADE-dropped view (#7) flagged"
                    [3, 7]
                    (map (locStatement . findingLocation) medDropped)
                assertEqual
                    "ROLLBACK keeps mv_rb populated; ROLLBACK TO SAVEPOINT keeps mv_sp unpopulated (#25)"
                    [25]
                    (map (locStatement . findingLocation) medRefresh)
                assertEqual
                    "multi-target DROP SCHEMA s1, s2 omits redundant cross-schema FK"
                    [[DependentObject DepTable "s1.p", DependentObject DepTable "s2.c"]]
                    (map findingDependents medSchema)
        , testCase
            "lint handles set-op ORDER BY, lambdas, list comprehensions, struct keys, REINDEX options, and SQLite UNIQUE drops"
            $ do
                -- 1. Set-op ORDER BY resolves to left branch output, not right branch table; nested subquery still checked.
                let unionSQL =
                        "CREATE TABLE t (a INT, b INT);\n"
                            <> "CREATE TABLE s (a INT, b INT);\n"
                            <> "ALTER TABLE t DROP COLUMN b;\n"
                            <> "SELECT b FROM s UNION SELECT a FROM t ORDER BY b;\n"
                            <> "SELECT a FROM s UNION SELECT a FROM s ORDER BY (SELECT t.b FROM t);\n"
                pUnion <- parseOrFail PostgreSQL unionSQL
                let unionRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pUnion)
                                    [MigrationFile "union.sql" unionSQL (parsedUnits pUnion) True]
                assertEqual
                    "set-op ORDER BY b is clean; ORDER BY subquery still catches t.b"
                    [5]
                    (map (locStatement . findingLocation) unionRefs)

                -- 2. DuckDB lambda params, list comprehension var, and struct literal keys are shadowed/ignored.
                let duckExprSQL =
                        "CREATE TABLE t (arr INT[], a INT, b INT);\n"
                            <> "ALTER TABLE t DROP COLUMN b;\n"
                            <> "SELECT list_transform(arr, lambda b: b + 1) FROM t;\n"
                            <> "SELECT list_transform(arr, b -> b + 1) FROM t;\n"
                            <> "SELECT [b + 1 FOR b IN arr IF b > 0] FROM t;\n"
                            <> "SELECT {b: a} FROM t;\n"
                            <> "SELECT list_transform(arr, lambda x: x + b) FROM t;\n"
                pDuckE <- parseOrFail DuckDB duckExprSQL
                let duckERefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    DuckDB
                                    (parsedInitialSession pDuckE)
                                    [MigrationFile "duck_expr.sql" duckExprSQL (parsedUnits pDuckE) True]
                assertEqual
                    "DuckDB lambda/arrow/comprehension/struct keys are clean; unshadowed b (#7) caught"
                    [7]
                    (map (locStatement . findingLocation) duckERefs)

                -- 3. ClickHouse lambda parameter shadowing.
                let chLambdaSQL =
                        "CREATE TABLE t (arr Array(Int32), b Int32) ENGINE = Memory;\n"
                            <> "ALTER TABLE t DROP COLUMN b;\n"
                            <> "SELECT arrayMap(b -> b + 1, arr) FROM t;\n"
                pChL <- parseOrFail ClickHouse chLambdaSQL
                let chLRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChL)
                                    [MigrationFile "ch_lambda.sql" chLambdaSQL (parsedUnits pChL) True]
                assertEqual "ClickHouse lambda param is shadowed" [] chLRefs

                -- 4. PG REINDEX SCHEMA flagged inside BEGIN; REINDEX (CONCURRENTLY 'no') clean.
                let pgRdxSQL =
                        "BEGIN;\n"
                            <> "REINDEX (CONCURRENTLY 'no') INDEX idx;\n"
                            <> "REINDEX (CONCURRENTLY 'f') TABLE t;\n"
                            <> "REINDEX SCHEMA app;\n"
                            <> "COMMIT;\n"
                pRdx <- parseOrFail PostgreSQL pgRdxSQL
                let rdxTx =
                        filter ((== "transaction-forbidden") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pRdx)
                                    [MigrationFile "rdx2.sql" pgRdxSQL (parsedUnits pRdx) True]
                assertEqual
                    "REINDEX SCHEMA (#4) flagged; 'no'/'f' false options clean"
                    [4]
                    (map (locStatement . findingLocation) rdxTx)

                -- 5. SQLite DROP COLUMN blocked by UNIQUE/PK/index does not mark column dropped.
                let sqBlkSQL =
                        "CREATE TABLE t (a INT PRIMARY KEY, b INT UNIQUE, c INT);\n"
                            <> "CREATE INDEX idx_c ON t (c);\n"
                            <> "ALTER TABLE t DROP COLUMN b;\n"
                            <> "ALTER TABLE t DROP COLUMN c;\n"
                            <> "SELECT b, c FROM t;\n"
                pSqBlk <- parseOrFail SQLite sqBlkSQL
                let sqBlkRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqBlk)
                                    [MigrationFile "sq_blk.sql" sqBlkSQL (parsedUnits pSqBlk) True]
                assertEqual "SQLite blocked DROP COLUMN on UNIQUE/indexed columns stays clean" [] sqBlkRefs
        , testCase
            "lint handles DuckDB arrow lambdas and struct shadows, SQLite trigger/FK drops, MV IF NOT EXISTS, and TRUNCATE ONLY CASCADE"
            $ do
                -- 1. DuckDB arrow lambdas (constant body, parenthesized param, tuple params) and STRUCT column sharing table name.
                let duckR3SQL =
                        "CREATE TABLE t (a INT, x INT, y INT, t STRUCT(x INT));\n"
                            <> "ALTER TABLE t DROP COLUMN x;\n"
                            <> "ALTER TABLE t DROP COLUMN y;\n"
                            <> "SELECT list_transform([1, 2, 3], x -> 1) FROM t;\n"
                            <> "SELECT list_transform([1, 2, 3], x -> 'const') FROM t;\n"
                            <> "SELECT list_transform([1, 2, 3], (x) -> x + 1) FROM t;\n"
                            <> "SELECT list_reduce([1, 2, 3], (x, y) -> x + y) FROM t;\n"
                            <> "SELECT t.x FROM t;\n"
                            <> "SELECT x FROM t;\n"
                pDuckR3 <- parseOrFail DuckDB duckR3SQL
                let duckR3Refs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    DuckDB
                                    (parsedInitialSession pDuckR3)
                                    [MigrationFile "duck_r3.sql" duckR3SQL (parsedUnits pDuckR3) True]
                assertEqual
                    "DuckDB arrow lambdas & STRUCT shadow clean; unqualified x (#9) caught"
                    [9]
                    (map (locStatement . findingLocation) duckR3Refs)

                -- 2. SQLite DROP COLUMN blocked by trigger or table-level FOREIGN KEY.
                let sqR3SQL =
                        "CREATE TABLE t (a INT, b INT);\n"
                            <> "CREATE TABLE log (x INT);\n"
                            <> "CREATE TRIGGER tr AFTER INSERT ON t BEGIN INSERT INTO log VALUES (NEW.b); END;\n"
                            <> "ALTER TABLE t DROP COLUMN b;\n"
                            <> "SELECT b FROM t;\n"
                            <> "CREATE TABLE p (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE c (id INT, pid INT, FOREIGN KEY(pid) REFERENCES p(id));\n"
                            <> "ALTER TABLE c DROP COLUMN pid;\n"
                            <> "SELECT pid FROM c;\n"
                pSqR3 <- parseOrFail SQLite sqR3SQL
                let sqR3Refs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqR3)
                                    [MigrationFile "sq_r3.sql" sqR3SQL (parsedUnits pSqR3) True]
                assertEqual "SQLite DROP COLUMN blocked by trigger/FK stays clean" [] sqR3Refs

                -- 3. PG REINDEX double-quoted/whitespace false, MV IF NOT EXISTS WITH NO DATA, and TRUNCATE ONLY p CASCADE.
                let pgR3SQL =
                        "BEGIN;\n"
                            <> "REINDEX (CONCURRENTLY \"false\") INDEX idx;\n"
                            <> "REINDEX (CONCURRENTLY ' false ') INDEX idx;\n"
                            <> "COMMIT;\n"
                            <> "CREATE TABLE t (id INT);\n"
                            <> "CREATE MATERIALIZED VIEW IF NOT EXISTS mv AS SELECT id FROM t WITH NO DATA;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
                            <> "REFRESH MATERIALIZED VIEW mv WITH NO DATA;\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;\n"
                            <> "CREATE TABLE p (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE ch () INHERITS (p);\n"
                            <> "CREATE TABLE ref (id INT PRIMARY KEY, p_id INT REFERENCES p(id));\n"
                            <> "TRUNCATE ONLY p CASCADE;\n"
                pPgR3 <- parseOrFail PostgreSQL pgR3SQL
                let pgR3Report =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession pPgR3)
                            [MigrationFile "pg_r3.sql" pgR3SQL (parsedUnits pPgR3) True]
                    pgR3Tx = filter ((== "transaction-forbidden") . findingCode) (lintFindings pgR3Report)
                    pgR3Mv = filter ((== "invalid-concurrent-refresh") . findingCode) (lintFindings pgR3Report)
                    pgR3Trunc = filter ((== 13) . locStatement . findingLocation) (lintFindings pgR3Report)
                assertEqual "REINDEX \"false\" / ' false ' are clean" [] pgR3Tx
                assertEqual
                    "MV IF NOT EXISTS clean (#7); explicit REFRESH WITH NO DATA (#9) caught"
                    [9]
                    (map (locStatement . findingLocation) pgR3Mv)
                assertEqual
                    "TRUNCATE ONLY p CASCADE omits inheritance child ch, keeps FK table ref"
                    [[DependentObject DepTable "public.ref"]]
                    (map findingDependents pgR3Trunc)
        , testCase "DuckDB dropped-column lint respects scope-visible field roots" $ do
            let sql =
                    "CREATE TABLE t (x INT, k INT);\n"
                        <> "CREATE TABLE u (q STRUCT(x INT));\n"
                        <> "ALTER TABLE t DROP COLUMN x;\n"
                        <> "SELECT q.x FROM t AS q CROSS JOIN u;\n"
                        <> "SELECT q.x FROM t AS q CROSS JOIN (SELECT {'x':43} AS q) s;\n"
                        <> "SELECT q.x FROM t AS q WHERE EXISTS (SELECT 1 FROM u);\n"
                        <> "SELECT q.x FROM t AS q WHERE EXISTS (SELECT 1 FROM (SELECT {'x':43} AS q) s);\n"
                        <> "SELECT q.x FROM t AS q;\n"
                        <> "CREATE SCHEMA q;\n"
                        <> "CREATE TABLE q.s (x INT, k INT);\n"
                        <> "CREATE TABLE nested_u (q STRUCT(s STRUCT(x INT)));\n"
                        <> "ALTER TABLE q.s DROP COLUMN x;\n"
                        <> "SELECT q.s.x FROM q.s CROSS JOIN nested_u;\n"
                        <> "SELECT q.s.x FROM q.s;\n"
            parsed <- parseOrFail DuckDB sql
            assertEqual "all controls parse" (replicate 14 Nothing) (map unitParseError (parsedUnits parsed))
            let refs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                DuckDB
                                (parsedInitialSession parsed)
                                [MigrationFile "duck_field_roots.sql" sql (parsedUnits parsed) True]
            assertEqual "only missing roots warn" [6, 7, 8, 14] (map (locStatement . findingLocation) refs)
        , testCase "SQLite 3.54 constraint actions validate before mutation and respect declaration order" $ do
            let checkWithUnmodeled rows expectedRejected expectedUnmodeled expectedUnverified expectedRefs = do
                    let sql = BSC.unlines rows
                    parsed <- parseOrFail SQLite sql
                    let units = parsedUnits parsed
                        session = parsedInitialSession parsed
                        (graph, barriers, details) = analyzeStatementsForLintDetailed session units
                        report = analyzeStaticRisksDetailed SQLite session sql units graph details
                        multi = analyzeStaticRisksMulti SQLite session [MigrationFile "changes.sql" sql units True]
                        rejected =
                            [ unStatementId sid
                            | (sid, bs) <- Map.toList barriers
                            , any ((== SQLiteRejectedAlterBarrier) . barrierReason) bs
                            ]
                        locations code =
                            [ locStatement (findingLocation finding) | finding <- lintFindings report, findingCode finding == code
                            ]
                        label = BSC.unpack sql
                    assertEqual label (replicate (length rows) Nothing) (map unitParseError units)
                    assertEqual label expectedRejected rejected
                    assertEqual label expectedUnmodeled (lintUnmodeledStatements report)
                    assertEqual label expectedUnmodeled (lintUnmodeledStatements multi)
                    assertEqual
                        label
                        expectedUnmodeled
                        (map (locStatement . coverageLocation) (lintUnmodeledDetails report))
                    assertEqual
                        label
                        expectedUnmodeled
                        (map (locStatement . coverageLocation) (lintUnmodeledDetails multi))
                    assertEqual
                        label
                        expectedUnverified
                        [ locStatement location
                        | CoverageGap location reasons <- lintUnmodeledDetails report
                        , any ((== "unverified-alter") . coverageCode) reasons
                        ]
                    assertEqual label expectedUnverified (locations "unverified-alter")
                    assertEqual label expectedRefs (locations "dropped-object-reference")
                check rows expectedRejected expectedUnknown =
                    checkWithUnmodeled rows expectedRejected expectedUnknown expectedUnknown
                create = "CREATE TABLE t(a INT,b INT);"
                add = "ALTER TABLE t ADD CONSTRAINT c CHECK(b>0);"
                dropC = "ALTER TABLE t DROP CONSTRAINT c;"
                dropB = "ALTER TABLE t DROP COLUMN b;"
                readB = "SELECT b FROM t;"
            check [create, add, dropB, dropC, dropB, readB] [] [] [6]
            check [create, "ALTER TABLE t ADD CHECK(b>0);", dropB, readB] [] [] []
            check
                [create, add, "ALTER TABLE t ADD CONSTRAINT C CHECK(a>0);", dropC, dropC, dropB, readB]
                [3, 5]
                []
                [7]
            check
                [ "CREATE TABLE t(a INT,b INT,CONSTRAINT c CHECK(b>0),CONSTRAINT c CHECK(a>0));"
                , dropC
                , dropB
                , readB
                ]
                []
                []
                [4]
            check
                ["CREATE TABLE t(a INT,b INT,CONSTRAINT c UNIQUE(b),CONSTRAINT c CHECK(a>0));", dropC, dropB, readB]
                [2]
                []
                []
            check
                [ "CREATE TABLE p(id INT PRIMARY KEY);"
                , "CREATE TABLE t(a INT,b INT,CONSTRAINT c FOREIGN KEY(b) REFERENCES p(id));"
                , dropC
                , dropB
                , readB
                ]
                []
                []
                [5]
            check [create, "INSERT INTO t VALUES(0,-1);", add, dropB, readB] [] [3, 4] []
            forM_ ["IGNORE", "REPLACE", "ROLLBACK", "FAIL", "ABORT"] $ \policy ->
                check
                    [ create
                    , "INSERT INTO t VALUES(0,NULL);"
                    , "ALTER TABLE t ALTER b SET NOT NULL ON CONFLICT " <> policy <> ";"
                    , readB
                    ]
                    []
                    [3]
                    []
            check [create, "BEGIN;", "INSERT INTO t VALUES(0,NULL);", add, "ROLLBACK;", dropB, readB] [] [4] [7]
            check
                [ create
                , "CREATE VIEW v AS SELECT a,b FROM t;"
                , "ALTER TABLE v ADD CONSTRAINT c CHECK(b>0);"
                , "ALTER TABLE v DROP CONSTRAINT c;"
                , "ALTER TABLE v ALTER COLUMN b SET NOT NULL;"
                ]
                [3, 4, 5]
                []
                []
            checkWithUnmodeled
                [ "CREATE VIRTUAL TABLE vt USING fts5(a);"
                , "ALTER TABLE vt ADD CONSTRAINT c CHECK(a>0);"
                , "ALTER TABLE vt ALTER COLUMN a SET NOT NULL;"
                ]
                [2, 3]
                [1]
                []
                []
            check
                [ "CREATE TABLE t(a INT CONSTRAINT c DEFAULT 1,b INT,CONSTRAINT c CHECK(b>0));"
                , "ALTER TABLE t ADD CONSTRAINT c CHECK(a>0);"
                , dropC
                , dropB
                , dropC
                , dropB
                , readB
                ]
                [2]
                []
                [7]
            check
                [ "CREATE TABLE t(a INT CONSTRAINT c NULL,b INT,CONSTRAINT c CHECK(b>0));"
                , dropC
                , dropB
                , readB
                ]
                [2]
                []
                []
            check
                [ "CREATE TABLE t(a INT CONSTRAINT c DEFAULT 1,b INT);"
                , "ALTER TABLE t DROP COLUMN a;"
                , add
                , dropB
                , readB
                ]
                []
                []
                []
        , testCase "SQLite declared rollback follows NOT NULL replacement, removal and DML overrides" $ do
            let setRule = "ALTER TABLE t ALTER b SET NOT NULL ON CONFLICT ROLLBACK;"
                insert = "INSERT INTO t VALUES(1,NULL);"
            forM_
                [ ([], insert, True)
                , ([], "UPDATE t SET b=NULL;", True)
                , ([], "INSERT INTO t VALUES(1,NULL) ON CONFLICT DO NOTHING;", True)
                , ([], "INSERT OR IGNORE INTO t VALUES(1,NULL);", False)
                , (["ALTER TABLE t ALTER b DROP NOT NULL;"], insert, False)
                , (["ALTER TABLE t ALTER b SET NOT NULL ON CONFLICT IGNORE;"], insert, False)
                , (["ALTER TABLE t RENAME COLUMN b TO k;"], insert, True)
                ]
                $ \(changes, write, expected) -> do
                    let sql =
                            BSC.unlines (["CREATE TABLE t(a INT,b INT);", setRule] ++ changes ++ ["BEGIN;", write, "ROLLBACK;"])
                    parsed <- parseOrFail SQLite sql
                    let (_, barriers, _, _) = analyzeStatementsForLint (parsedInitialSession parsed) (parsedUnits parsed)
                    assertEqual
                        (BSC.unpack sql)
                        expected
                        ( any
                            (maybe False (T.isPrefixOf "possible implicit SQLite transaction rollback") . barrierDetail)
                            (fold barriers)
                        )
            let namedSql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT,b INT CONSTRAINT nn NOT NULL ON CONFLICT ROLLBACK);"
                        , "ALTER TABLE t DROP CONSTRAINT nn;"
                        , "BEGIN;"
                        , insert
                        , "ROLLBACK;"
                        ]
            parsedNamed <- parseOrFail SQLite namedSql
            let (_, namedBarriers, _, _) = analyzeStatementsForLint (parsedInitialSession parsedNamed) (parsedUnits parsedNamed)
            assertBool
                "dropping named NOT NULL removes declared rollback hazard"
                ( not
                    ( any
                        (maybe False (T.isPrefixOf "possible implicit SQLite transaction rollback") . barrierDetail)
                        (fold namedBarriers)
                    )
                )
            let updateAfterUnverified =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,10);"
                        , "ALTER TABLE t ALTER COLUMN b SET NOT NULL ON CONFLICT IGNORE;"
                        , "UPDATE t SET b=20;"
                        , "UPDATE t SET b=NULL;"
                        , "SELECT b FROM t;"
                        ]
            parsedUpd <- parseOrFail SQLite updateAfterUnverified
            let (updGraph, _, _, _) = analyzeStatementsForLint (parsedInitialSession parsedUpd) (parsedUnits parsedUpd)
                kept = backwardSlice (StatementId 6) updGraph
            assertBool
                "unverified SET NOT NULL preserves prior UPDATE before unqualified UPDATE"
                (Set.member (StatementId 4) kept)
            let sarifReport =
                    let (g, _, d) = analyzeStatementsForLintDetailed (parsedInitialSession parsedUpd) (parsedUnits parsedUpd)
                     in renderLintSarif
                            "changes.sql"
                            ( analyzeStaticRisksDetailed
                                SQLite
                                (parsedInitialSession parsedUpd)
                                updateAfterUnverified
                                (parsedUnits parsedUpd)
                                g
                                d
                            )
                sarifText = T.pack (show sarifReport)
            assertBool
                "SARIF includes builtin unverified-alter rule description"
                ("ALTER TABLE depends on runtime row validation" `T.isInfixOf` sarifText)
        , testCase "SQLite DROP COLUMN lint tracks surviving declarations rather than trigger tokens" $ do
            let shadow source eventName body changes column =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT,b INT); CREATE TABLE u(" <> source <> ");"
                        , "CREATE TRIGGER tr AFTER " <> eventName <> " ON t BEGIN " <> body <> "; END;"
                        , changes
                        , "ALTER TABLE t DROP COLUMN " <> column <> "; SELECT " <> column <> " FROM t;"
                        ]
                local = shadow "b INT" "INSERT"
                qualified = "SELECT new.b FROM u AS new"
                added = shadow "a INT" "INSERT" qualified "ALTER TABLE u ADD b INT;" "b"
                cases =
                    [ (local qualified "" "b", True)
                    , (shadow "a INT" "INSERT" qualified "" "b", False)
                    , (shadow "b INT" "DELETE" "SELECT old.b FROM u AS old" "" "b", True)
                    , (local "SELECT new.b FROM (SELECT 1 AS b) AS new" "" "b", True)
                    , (local "SELECT new.b FROM (SELECT 1 AS a) AS new" "" "b", False)
                    , (local "SELECT (SELECT new.b) FROM u AS new" "" "b", True)
                    , (local "SELECT 1 FROM u AS new JOIN (SELECT new.b) AS s" "" "b", False)
                    , (local (qualified <> " UNION SELECT new.b") "" "b", False)
                    , (local qualified "ALTER TABLE u RENAME TO v;" "b", True)
                    , (local qualified "ALTER TABLE t RENAME COLUMN b TO c;" "c", True)
                    , (shadow "a INT" "INSERT" qualified "ALTER TABLE t RENAME COLUMN b TO c;" "c", False)
                    ,
                        ( local qualified "ALTER TABLE u RENAME COLUMN b TO c; ALTER TABLE t RENAME COLUMN b TO c;" "c"
                        , True
                        )
                    , (local qualified "DROP TABLE u; CREATE TABLE u(a INT);" "b", False)
                    ,
                        ( local qualified "ALTER TABLE t RENAME COLUMN b TO c; DROP TABLE u; CREATE TABLE u(c INT);" "c"
                        , False
                        )
                    , (added, True)
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT NEW.a; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TRIGGER tr AFTER UPDATE OF b ON t BEGIN SELECT NEW.a; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TABLE u(b INT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT b FROM u; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    , ("CREATE TABLE t(a INT,b INT CHECK(b>0)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;", True)
                    , ("CREATE TABLE t(a INT); ALTER TABLE t DROP COLUMN a; SELECT a FROM t;", False)
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT NEW.b; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT b FROM t; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT); CREATE TRIGGER tr AFTER UPDATE ON t WHEN OLD.b>0 BEGIN SELECT NEW.a; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    , ("CREATE TABLE t(a INT,b INT,CHECK(b>0)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;", False)
                    , ("CREATE TABLE t(a INT CHECK(b>0),b INT); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;", False)
                    ,
                        ( "CREATE TABLE t(a INT,b INT CHECK(a>0),c INT); ALTER TABLE t DROP COLUMN b; ALTER TABLE t DROP COLUMN a; SELECT a FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT CHECK(b>0)); ALTER TABLE t RENAME COLUMN b TO c; ALTER TABLE t DROP COLUMN c; SELECT c FROM t;"
                        , True
                        )
                    ]
            late <- parseOrFail SQLite added
            let (g, _, _, _) = analyzeStatementsForLint (parsedInitialSession late) (parsedUnits late)
            assertBool
                "DROP needs the new shadowing column"
                (Set.member (StatementId 4) (backwardSlice (StatementId 5) g))
            forM_ cases $ \(sql, expected) -> do
                parsed <- parseOrFail SQLite sql
                let refs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession parsed)
                                    [MigrationFile "sqlite_drop.sql" sql (parsedUnits parsed) True]
                assertEqual (BSC.unpack sql) expected (not (null refs))
        , testCase "SQLite trigger literal fallbacks and repeated CHECK names preserve ownership evidence" $ do
            let cases =
                    [
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT TRUE; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t WHEN TRUE BEGIN SELECT NEW.a; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t WHEN 1 IS NOT FALSE BEGIN SELECT NEW.a; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT \"TRUE\"; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT TRUE,\"TRUE\"; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a,b); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT missing; END; ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a, true); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT TRUE; END; ALTER TABLE t DROP COLUMN true; SELECT t.true FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a, true); CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT NEW.true; END; ALTER TABLE t DROP COLUMN true; SELECT t.true FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a INT CONSTRAINT x CHECK(b>0), b INT CONSTRAINT x CHECK(b>0)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ,
                        ( "CREATE TABLE t(a INT, b INT CONSTRAINT x CHECK(b>0) CONSTRAINT x CHECK(b<5)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a INT CONSTRAINT x CHECK(a>0), b INT CONSTRAINT x CHECK(b>0)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , True
                        )
                    ,
                        ( "CREATE TABLE t(a INT,b INT CONSTRAINT x CHECK(b>0),CONSTRAINT x CHECK(b>0)); ALTER TABLE t DROP COLUMN b; SELECT b FROM t;"
                        , False
                        )
                    ]
            forM_ cases $ \(sql, expected) -> do
                parsed <- parseOrFail SQLite sql
                let refs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession parsed)
                                    [MigrationFile "sqlite_drop_review.sql" sql (parsedUnits parsed) True]
                assertEqual (BSC.unpack sql) expected (not (null refs))
        , testCase
            "lint handles CTE shadowing of outer aliases, ClickHouse ARRAY JOIN aliases, and PG/DuckDB whole-row references"
            $ do
                -- 1. Inner unaliased CTE shadowing an outer aliased table across PG/SQLite/DuckDB/MySQL.
                let cteAliasShadowSQL =
                        "CREATE TABLE t (id INT, old_col INT);\n"
                            <> "ALTER TABLE t DROP COLUMN old_col;\n"
                            <> "SELECT (WITH s AS (SELECT 1 AS old_col) SELECT s.old_col FROM s) FROM t AS s;\n"
                forM_ [PostgreSQL, SQLite, DuckDB, MySQL] $ \dialect -> do
                    p <- parseOrFail dialect cteAliasShadowSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "cte_shadow.sql" cteAliasShadowSQL (parsedUnits p) True]
                    assertEqual ("CTE shadows outer alias in " ++ show dialect) [] refs

                -- 2. ClickHouse ARRAY JOIN / LEFT ARRAY JOIN alias suppresses unqualified, keeps qualified t.old_col.
                let chArrayJoinSQL =
                        "CREATE TABLE t (id Int32, arr Array(Int32), old_col Int32) ENGINE = MergeTree ORDER BY id;\n"
                            <> "ALTER TABLE t DROP COLUMN old_col;\n"
                            <> "SELECT old_col FROM t ARRAY JOIN [1, 2, 3] AS old_col;\n"
                            <> "SELECT old_col FROM t LEFT ARRAY JOIN t.arr AS old_col;\n"
                            <> "SELECT id FROM t ARRAY JOIN [1, 2] AS old_col WHERE old_col > 0;\n"
                            <> "SELECT t.old_col FROM t ARRAY JOIN [1, 2] AS old_col;\n"
                pChAj <- parseOrFail ClickHouse chArrayJoinSQL
                let chAjRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChAj)
                                    [MigrationFile "ch_aj.sql" chArrayJoinSQL (parsedUnits pChAj) True]
                assertEqual
                    "ClickHouse ARRAY JOIN alias clean; qualified t.old_col (#6) caught"
                    [6]
                    (map (locStatement . findingLocation) chAjRefs)

                -- 3. PG and DuckDB whole-row table/alias references stay clean; qualified x.x still caught.
                let wholeRowSQL =
                        "CREATE TABLE t (id INT, old_col INT, t INT);\n"
                            <> "ALTER TABLE t DROP COLUMN old_col;\n"
                            <> "ALTER TABLE t DROP COLUMN t;\n"
                            <> "SELECT old_col FROM t AS old_col;\n"
                            <> "SELECT t FROM t;\n"
                            <> "SELECT old_col.old_col FROM t AS old_col;\n"
                forM_ [PostgreSQL, DuckDB] $ \dialect -> do
                    p <- parseOrFail dialect wholeRowSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "whole_row.sql" wholeRowSQL (parsedUnits p) True]
                    assertEqual
                        ("whole-row refs clean, qualified x.x (#6) caught in " ++ show dialect)
                        [6]
                        (map (locStatement . findingLocation) refs)
        , testCase
            "ClickHouse scalar WITH models alias visibility, free variables, CTEs, and nested scopes (#723)"
            $ do
                let semOf parsed idx = case unitFacts (parsedUnits parsed !! idx) of
                        Just facts -> factSemantics facts
                        Nothing -> error ("expected StatementFacts for unit " ++ show idx)
                    exactColsOf parsed idx =
                        [ (map identText (nameParts (nameRefName ref)), identText col)
                        | (ref, col, _) <- factExactColumnRefs (semOf parsed idx)
                        ]
                    readTablesOf parsed idx =
                        [map identText (nameParts (nameRefName (readSource rf))) | ReadOp rf <- factOps (semOf parsed idx)]
                    readColsOf parsed idx =
                        [ (map identText (nameParts (nameRefName (readSource rf))), map identText (readColumns rf))
                        | ReadOp rf <- factOps (semOf parsed idx)
                        ]
                    barriersOf parsed idx = factBarriers (semOf parsed idx)
                    droppedRefs sql = do
                        p <- parseOrFail ClickHouse sql
                        let refs =
                                filter ((== "dropped-object-reference") . findingCode) $
                                    lintFindings $
                                        analyzeStaticRisksMulti
                                            ClickHouse
                                            (parsedInitialSession p)
                                            [MigrationFile "ch_with.sql" sql (parsedUnits p) True]
                        pure (map (locStatement . findingLocation) refs)

                -- 1. All three issue #723 queries produce clean semantics (no bogus reads/refs/barriers).
                p1 <- parseOrFail ClickHouse "WITH 2 AS n SELECT n+1;"
                assertEqual "case 1 reads" [] (readTablesOf p1 0)
                assertEqual "case 1 exact cols" [] (exactColsOf p1 0)
                assertEqual "case 1 barriers" [] (barriersOf p1 0)

                p2 <-
                    parseOrFail ClickHouse $
                        "CREATE TABLE t(a UInt32, b UInt32) ENGINE=Memory;\n"
                            <> "INSERT INTO t VALUES(2, 9);\n"
                            <> "WITH a+1 AS k SELECT sum(k) FROM t;\n"
                assertEqual "case 2 reads" [["t"]] (readTablesOf p2 2)
                assertEqual
                    "case 2 read cols conservatively retain k and resolve free var a"
                    [(["t"], ["k", "a"])]
                    (readColsOf p2 2)
                assertEqual "case 2 exact cols resolve a, not k" [(["t"], "a")] (exactColsOf p2 2)
                assertEqual "case 2 barriers" [] (barriersOf p2 2)

                p3 <- parseOrFail ClickHouse "WITH 2 AS n, q AS (SELECT n+1 AS k) SELECT k FROM q;"
                assertEqual "case 3 reads (q is CTE, n is scalar)" [] (readTablesOf p3 0)
                assertEqual "case 3 exact cols" [] (exactColsOf p3 0)
                assertEqual "case 3 barriers" [] (barriersOf p3 0)

                -- 2. Scalar alias does not shadow or reference a physical table of the same name.
                tableShadowRefs <-
                    droppedRefs $
                        "CREATE TABLE n(x UInt32) ENGINE=Memory;\n"
                            <> "DROP TABLE n;\n"
                            <> "WITH 2 AS n SELECT n+1;\n"
                            <> "WITH 2 AS n SELECT x FROM n;\n"
                assertEqual
                    "scalar alias n clean (#3); FROM n still caught (#4)"
                    [4]
                    tableShadowRefs

                -- 3. Free-variable resolution, shadowing, self/forward refs, sibling CTEs, subqueries, UNION ALL.
                lintSQL <-
                    droppedRefs $
                        "CREATE TABLE t(a UInt32, old_col UInt32) ENGINE=Memory;\n" -- 1
                            <> "CREATE TABLE u(id UInt32, old_col UInt32) ENGINE=Memory;\n" -- 2
                            <> "CREATE TABLE t2(a UInt32) ENGINE=Memory;\n" -- 3
                            <> "ALTER TABLE t DROP COLUMN old_col;\n" -- 4
                            <> "ALTER TABLE u DROP COLUMN old_col;\n" -- 5
                            <> "WITH a+1 AS old_col SELECT sum(old_col) FROM t;\n" -- 6: clean (scalar shadows)
                            <> "WITH old_col+1 AS k SELECT sum(k) FROM t;\n" -- 7: catch t.old_col
                            <> "WITH old_col+1 AS k SELECT 1 FROM t;\n" -- 8: catch unreferenced t.old_col
                            <> "WITH 2 AS old_col SELECT t.old_col FROM t;\n" -- 9: catch qualified t.old_col
                            <> "WITH old_col+1 AS k, q AS (SELECT k FROM t) SELECT k FROM q;\n" -- 10: catch t.old_col in sibling CTE
                            <> "WITH 2 AS old_col, old_col+1 AS k SELECT k FROM t;\n" -- 11: clean (chained scalar)
                            <> "WITH old_col+1 AS old_col SELECT old_col FROM t;\n" -- 12: catch only RHS self-ref (1 ref)
                            <> "WITH old_col+1 AS k, 2 AS old_col SELECT k FROM t;\n" -- 13: catch forward ref t.old_col
                            <> "WITH 2 AS old_col SELECT x FROM (WITH old_col+1 AS k SELECT k AS x FROM t);\n" -- 14: clean (nested)
                            <> "WITH (SELECT old_col FROM u) AS n SELECT n;\n" -- 15: catch u.old_col in scalar subquery
                            <> "WITH old_col+1 AS k SELECT k FROM t UNION ALL SELECT a FROM t2;\n" -- 16: catch t.old_col in arm 1
                            <> "WITH old_col+1 AS k SELECT a FROM t WHERE k > 0;\n" -- 17: catch t.old_col via WHERE k
                assertEqual
                    "exact dropped-object statements for ClickHouse scalar WITH"
                    [7, 8, 9, 10, 12, 13, 15, 16, 17]
                    lintSQL

                -- 4. Forward relation CTE inside scalar subquery does not bind to later CTE.
                pFwd <-
                    parseOrFail
                        ClickHouse
                        "WITH (SELECT x FROM r) AS n, r AS (SELECT 1 AS x) SELECT n;\n"
                assertEqual "forward r inside scalar subquery stays physical" [["r"]] (readTablesOf pFwd 0)

                -- 5. Scalar alias k used inside sibling CTE q does not produce bogus exact ref (t, k).
                pSib <-
                    parseOrFail ClickHouse $
                        "CREATE TABLE t(a UInt32, b UInt32) ENGINE=Memory;\n"
                            <> "WITH a+1 AS k, q AS (SELECT k, b FROM t) SELECT k, b FROM q;\n"
                assertEqual
                    "sibling CTE resolves free var a and b on t, never k"
                    (Set.fromList [(["t"], "a"), (["t"], "b")])
                    (Set.fromList (exactColsOf pSib 1))

                -- 6. Calling a scalar WITH lambda keeps free variables in the use-site scope.
                pCall <-
                    parseOrFail ClickHouse $
                        "CREATE TABLE t(a UInt32, old_col UInt32) ENGINE=Memory;\n"
                            <> "WITH (x -> x + old_col) AS f, q AS (SELECT f(a) AS k FROM t) SELECT k FROM q;\n"
                assertEqual
                    "direct lambda call in sibling CTE resolves a and old_col, not its parameter x"
                    (Set.fromList [(["t"], "a"), (["t"], "old_col")])
                    (Set.fromList (exactColsOf pCall 1))
        , testCase
            "lint handles SQLite file-backed ATTACH, table-level CHECK drop, PG bare SAVEPOINT, and colliding renames"
            $ do
                -- 1. SQLite file-backed ATTACH prevents unqualified dropped-object-reference false positives.
                let sqFileAttachSQL =
                        "CREATE TABLE t (x INT);\n"
                            <> "ATTACH DATABASE 'aux.db' AS aux;\n"
                            <> "DROP TABLE t;\n"
                            <> "SELECT * FROM t;\n"
                            <> "SELECT * FROM main.t;\n"
                pSqFile <- parseOrFail SQLite sqFileAttachSQL
                let sqFileRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqFile)
                                    [MigrationFile "sq_file_att.sql" sqFileAttachSQL (parsedUnits pSqFile) True]
                assertEqual
                    "SQLite file-backed ATTACH suppresses unqualified t, flags explicit main.t (#5)"
                    [5]
                    (map (locStatement . findingLocation) sqFileRefs)

                -- 2. SQLite table-level CHECK prevents DROP COLUMN from marking column dropped.
                let sqCheckSQL =
                        "CREATE TABLE t (a INT, b INT, CHECK (a > 0));\n"
                            <> "ALTER TABLE t DROP COLUMN a;\n"
                            <> "SELECT a FROM t;\n"
                pSqChk <- parseOrFail SQLite sqCheckSQL
                let sqChkRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqChk)
                                    [MigrationFile "sq_chk.sql" sqCheckSQL (parsedUnits pSqChk) True]
                assertEqual "SQLite DROP COLUMN blocked by CHECK stays clean" [] sqChkRefs

                -- 3. PostgreSQL bare SAVEPOINT outside BEGIN does not trigger transaction-forbidden.
                let pgBareSpSQL =
                        "SAVEPOINT sp;\n"
                            <> "CREATE INDEX CONCURRENTLY idx ON t (a);\n"
                            <> "VACUUM;\n"
                            <> "RELEASE sp;\n"
                pPgSp <- parseOrFail PostgreSQL pgBareSpSQL
                let pgSpTx =
                        filter ((== "transaction-forbidden") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pPgSp)
                                    [MigrationFile "pg_bare_sp.sql" pgBareSpSQL (parsedUnits pPgSp) True]
                assertEqual "PG bare SAVEPOINT outside BEGIN does not flag transaction-forbidden" [] pgSpTx

                -- 4. Colliding RENAME COLUMN / PG RENAME TABLE do not emit secondary dropped-object-reference.
                let collideColSQL =
                        "CREATE TABLE t (a INT, b INT);\n"
                            <> "ALTER TABLE t RENAME COLUMN a TO b;\n"
                            <> "SELECT a FROM t;\n"
                forM_ [PostgreSQL, MySQL] $ \dialect -> do
                    p <- parseOrFail dialect collideColSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "collide_col.sql" collideColSQL (parsedUnits p) True]
                    assertEqual ("colliding RENAME COLUMN stays clean in " ++ show dialect) [] refs

                let collideTblSQL =
                        "CREATE TABLE t (a INT);\n"
                            <> "CREATE TABLE u (x INT);\n"
                            <> "ALTER TABLE t RENAME TO u;\n"
                            <> "SELECT * FROM t;\n"
                pCT <- parseOrFail PostgreSQL collideTblSQL
                let ctRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pCT)
                                    [MigrationFile "collide_tbl.sql" collideTblSQL (parsedUnits pCT) True]
                assertEqual "PG colliding RENAME TABLE stays clean" [] ctRefs
        , testCase
            "lint skips invalid DROP kind mismatches, occupied renames, DuckDB CHECK drops, and PG inherited column drops"
            $ do
                -- 1. MySQL/MariaDB DROP TABLE on view / DROP VIEW on table, and ClickHouse DROP VIEW on table.
                let mysqlWrongDropSQL =
                        "CREATE VIEW v AS SELECT 1 AS a;\n"
                            <> "DROP TABLE IF EXISTS v;\n"
                            <> "SELECT * FROM v;\n"
                            <> "CREATE TABLE t (a INT);\n"
                            <> "DROP VIEW IF EXISTS t;\n"
                            <> "SELECT * FROM t;\n"
                forM_ [MySQL, MariaDB] $ \dialect -> do
                    p <- parseOrFail dialect mysqlWrongDropSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "wrong_drop.sql" mysqlWrongDropSQL (parsedUnits p) True]
                    assertEqual ("wrong DROP kind stays clean in " ++ show dialect) [] refs

                let chWrongDropSQL =
                        "CREATE TABLE t (a Int32) ENGINE = MergeTree ORDER BY a;\n"
                            <> "DROP VIEW t;\n"
                            <> "SELECT * FROM t;\n"
                pChW <- parseOrFail ClickHouse chWrongDropSQL
                let chWRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChW)
                                    [MigrationFile "ch_wrong_drop.sql" chWrongDropSQL (parsedUnits pChW) True]
                assertEqual "ClickHouse DROP VIEW on table stays clean" [] chWRefs

                -- 2. MySQL/MariaDB/ClickHouse RENAME TABLE onto occupied target stays clean.
                let myOccupiedRenameSQL =
                        "CREATE TABLE a (x INT);\n"
                            <> "CREATE TABLE b (y INT);\n"
                            <> "RENAME TABLE a TO b;\n"
                            <> "SELECT x FROM a;\n"
                forM_ [MySQL, MariaDB] $ \dialect -> do
                    p <- parseOrFail dialect myOccupiedRenameSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "occ_ren.sql" myOccupiedRenameSQL (parsedUnits p) True]
                    assertEqual ("occupied RENAME TABLE stays clean in " ++ show dialect) [] refs

                let chOccupiedRenameSQL =
                        "CREATE TABLE a (x Int32) ENGINE = MergeTree ORDER BY x;\n"
                            <> "CREATE TABLE b (y Int32) ENGINE = MergeTree ORDER BY y;\n"
                            <> "RENAME TABLE a TO b;\n"
                            <> "SELECT x FROM a;\n"
                pChR <- parseOrFail ClickHouse chOccupiedRenameSQL
                let chRRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChR)
                                    [MigrationFile "ch_occ_ren.sql" chOccupiedRenameSQL (parsedUnits pChR) True]
                assertEqual "ClickHouse occupied RENAME TABLE stays clean" [] chRRefs

                -- 3. DuckDB DROP COLUMN blocked by table-level CHECK stays clean.
                let duckChkDropSQL =
                        "CREATE TABLE t (a INT, b INT, CHECK (a > b));\n"
                            <> "ALTER TABLE t DROP COLUMN a;\n"
                            <> "SELECT a FROM t;\n"
                pDkC <- parseOrFail DuckDB duckChkDropSQL
                let dkCRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    DuckDB
                                    (parsedInitialSession pDkC)
                                    [MigrationFile "dk_chk.sql" duckChkDropSQL (parsedUnits pDkC) True]
                assertEqual "DuckDB DROP COLUMN blocked by CHECK stays clean" [] dkCRefs

                -- 4. PG ALTER TABLE child DROP COLUMN on inherited or partition column stays clean.
                let pgInhDropSQL =
                        "CREATE TABLE p (a INT, b INT);\n"
                            <> "CREATE TABLE c () INHERITS (p);\n"
                            <> "ALTER TABLE c DROP COLUMN a;\n"
                            <> "SELECT a FROM c;\n"
                            <> "CREATE TABLE part_p (a INT, b INT) PARTITION BY RANGE (a);\n"
                            <> "CREATE TABLE part_c PARTITION OF part_p FOR VALUES FROM (1) TO (10);\n"
                            <> "ALTER TABLE part_c DROP COLUMN b;\n"
                            <> "SELECT b FROM part_c;\n"
                pPgI <- parseOrFail PostgreSQL pgInhDropSQL
                let pgIRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    PostgreSQL
                                    (parsedInitialSession pPgI)
                                    [MigrationFile "pg_inh_drop.sql" pgInhDropSQL (parsedUnits pPgI) True]
                assertEqual "PG DROP COLUMN on inherited/partition child stays clean" [] pgIRefs
        , testCase
            "lint skips MySQL/CH blocked DROP COLUMN, external SQLite rowid aliases, and PG/DuckDB niladic USER"
            $ do
                -- 1. MySQL/MariaDB DROP COLUMN blocked by same-table FK, CHECK, or last column.
                let mysqlBlkSQL =
                        "CREATE TABLE p (id INT PRIMARY KEY);\n"
                            <> "CREATE TABLE c (id INT, pid INT, FOREIGN KEY (pid) REFERENCES p(id));\n"
                            <> "ALTER TABLE c DROP COLUMN pid;\n"
                            <> "SELECT pid FROM c;\n"
                            <> "CREATE TABLE t_chk (id INT, v INT, CHECK (v > 0));\n"
                            <> "ALTER TABLE t_chk DROP COLUMN v;\n"
                            <> "SELECT v FROM t_chk;\n"
                            <> "CREATE TABLE t_one (id INT);\n"
                            <> "ALTER TABLE t_one DROP COLUMN id;\n"
                            <> "SELECT id FROM t_one;\n"
                forM_ [MySQL, MariaDB] $ \dialect -> do
                    p <- parseOrFail dialect mysqlBlkSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "my_blk.sql" mysqlBlkSQL (parsedUnits p) True]
                    assertEqual ("MySQL-family blocked DROP COLUMN stays clean in " ++ show dialect) [] refs

                -- 2. ClickHouse DROP/RENAME COLUMN blocked by key expressions, TTL, skip index, engine args, or last column.
                let chBlkSQL =
                        "CREATE TABLE t (id Int32, p Int32, s Int32, c Int32) ENGINE = MergeTree "
                            <> "PRIMARY KEY id PARTITION BY p ORDER BY (id, s, c) SAMPLE BY s;\n"
                            <> "ALTER TABLE t DROP COLUMN id;\n"
                            <> "ALTER TABLE t DROP COLUMN p;\n"
                            <> "ALTER TABLE t DROP COLUMN s;\n"
                            <> "ALTER TABLE t DROP COLUMN c;\n"
                            <> "SELECT id, p, s, c FROM t;\n"
                            <> "CREATE TABLE t_one (id Int32) ENGINE = Memory;\n"
                            <> "ALTER TABLE t_one DROP COLUMN id;\n"
                            <> "SELECT id FROM t_one;\n"
                            <> "CREATE TABLE t_expr (a Int32, b Int32, c Int32) ENGINE = MergeTree() ORDER BY (a + b) * c;\n"
                            <> "ALTER TABLE t_expr DROP COLUMN c;\n"
                            <> "SELECT c FROM t_expr;\n"
                            <> "CREATE TABLE t_kw (a Int32, comment String, to Int32, ttl Int32, d Date, "
                            <> "x Int32, ver Int32, INDEX idx_x x TYPE minmax) ENGINE = ReplacingMergeTree(ver) "
                            <> "ORDER BY a + comment TTL d;\n"
                            <> "ALTER TABLE t_kw DROP COLUMN comment;\n"
                            <> "ALTER TABLE t_kw DROP COLUMN d;\n"
                            <> "ALTER TABLE t_kw DROP COLUMN x;\n"
                            <> "ALTER TABLE t_kw DROP COLUMN ver;\n"
                            <> "ALTER TABLE t_kw RENAME COLUMN a TO a2;\n"
                            <> "SELECT a, comment, d, x, ver FROM t_kw;\n"
                pChB <- parseOrFail ClickHouse chBlkSQL
                let chBRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    ClickHouse
                                    (parsedInitialSession pChB)
                                    [MigrationFile "ch_blk.sql" chBlkSQL (parsedUnits pChB) True]
                assertEqual "ClickHouse key/last DROP and RENAME COLUMN stay clean" [] chBRefs

                -- 3. SQLite external table rowid aliases (oid, _rowid_, rowid) stay clean.
                let sqExtRowidSQL =
                        "ALTER TABLE ext DROP COLUMN oid;\n"
                            <> "ALTER TABLE ext DROP COLUMN _rowid_;\n"
                            <> "ALTER TABLE ext DROP COLUMN rowid;\n"
                            <> "SELECT oid, _rowid_, rowid FROM ext;\n"
                pSqExt <- parseOrFail SQLite sqExtRowidSQL
                let sqExtRefs =
                        filter ((== "dropped-object-reference") . findingCode) $
                            lintFindings $
                                analyzeStaticRisksMulti
                                    SQLite
                                    (parsedInitialSession pSqExt)
                                    [MigrationFile "sq_ext_rowid.sql" sqExtRowidSQL (parsedUnits pSqExt) True]
                assertEqual "SQLite external rowid aliases stay clean" [] sqExtRefs

                -- 4. PG & DuckDB bare USER niladic builtin stays clean while quoted "user" is caught.
                let userNiladicSQL =
                        "CREATE TABLE t (id INT, \"user\" INT);\n"
                            <> "ALTER TABLE t DROP COLUMN \"user\";\n"
                            <> "SELECT user FROM t;\n"
                            <> "SELECT \"user\" FROM t;\n"
                forM_ [PostgreSQL, DuckDB] $ \dialect -> do
                    p <- parseOrFail dialect userNiladicSQL
                    let refs =
                            filter ((== "dropped-object-reference") . findingCode) $
                                lintFindings $
                                    analyzeStaticRisksMulti
                                        dialect
                                        (parsedInitialSession p)
                                        [MigrationFile "user_niladic.sql" userNiladicSQL (parsedUnits p) True]
                    assertEqual
                        ("unquoted USER clean, quoted \"user\" (#4) caught in " ++ show dialect)
                        [4]
                        (map (locStatement . findingLocation) refs)
        , testCase "PostgreSQL output aliases are standalone names in ORDER and GROUP BY"
            $ forM_
                [ ("SELECT b FROM t WHERE EXISTS (SELECT 1 AS b);", True)
                , ("SELECT b AS b FROM t;", True)
                , ("SELECT a AS b FROM t WHERE b=1;", True)
                , ("SELECT a AS b FROM t ORDER BY b+1;", True)
                , ("SELECT a AS b FROM t GROUP BY b+1;", True)
                , ("SELECT a AS b FROM t ORDER BY ABS(b);", True)
                , ("SELECT a AS b FROM t ORDER BY b;", False)
                , ("SELECT a AS b FROM t ORDER BY (b);", False)
                , ("SELECT a AS b FROM t GROUP BY b;", False)
                ]
            $ \(query, expected) -> do
                let sql = "CREATE TABLE t(a INT,b INT); ALTER TABLE t DROP COLUMN b; " <> query
                parsed <- parseOrFail PostgreSQL sql
                let report =
                        analyzeStaticRisksMulti
                            PostgreSQL
                            (parsedInitialSession parsed)
                            [MigrationFile "alias.sql" sql (parsedUnits parsed) True]
                assertEqual
                    (BSC.unpack query)
                    expected
                    (any ((== "dropped-object-reference") . findingCode) (lintFindings report))
        , testCase "MySQL-family lint binds unqualified SET only for a proven single-table target" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ ("UPDATE t SET b=1;", True)
                    , ("UPDATE (t) SET b=1;", True)
                    , ("UPDATE ((t AS x)) SET b=1;", True)
                    , ("UPDATE t SET t.b=1;", True)
                    , ("UPDATE t SET a=1;", False)
                    , ("UPDATE t JOIN u ON t.a=u.a SET b=1;", False)
                    , ("UPDATE t,u SET b=1 WHERE t.a=u.a;", False)
                    , ("UPDATE t JOIN external_table e ON t.a=e.a SET b=1;", False)
                    , ("UPDATE (t JOIN u ON t.a=u.a) SET b=1;", False)
                    ]
                    $ \(stmt, expected) -> do
                        let sql =
                                "CREATE TABLE t(a INT,b INT);\n"
                                    <> "CREATE TABLE u(a INT,b INT);\n"
                                    <> "ALTER TABLE t DROP COLUMN b;\n"
                                    <> stmt
                        parsed <- parseOrFail dialect sql
                        let report =
                                analyzeStaticRisksMulti
                                    dialect
                                    (parsedInitialSession parsed)
                                    [MigrationFile "set-target.sql" sql (parsedUnits parsed) True]
                            hits = filter ((== "dropped-object-reference") . findingCode) (lintFindings report)
                        assertEqual
                            (show dialect <> ": " <> BSC.unpack stmt)
                            [4 | expected]
                            (map (locStatement . findingLocation) hits)
        , testCase "self-ref FK, scoped SELECT alias, SQLite trigger cols, and boolean fallback" $ do
            -- 1. Recreating a dropped PG table with a self-referential FK must not warn.
            let selfFkSQL =
                    "CREATE TABLE public.t (id int PRIMARY KEY);\n"
                        <> "DROP TABLE public.t;\n"
                        <> "CREATE TABLE public.t (id int PRIMARY KEY, parent_id int REFERENCES public.t(id));\n"
            pSelfFk <- parseOrFail PostgreSQL selfFkSQL
            let selfFkRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pSelfFk)
                                [MigrationFile "self_fk.sql" selfFkSQL (parsedUnits pSelfFk) True]
            assertEqual "recreated table self-ref FK stays clean" [] selfFkRefs

            -- 2. Nested SELECT alias must not suppress outer dropped-column reference.
            let scopedAliasSQL =
                    "CREATE TABLE t (a int, b int);\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "SELECT b FROM t WHERE EXISTS (SELECT 1 AS b);\n"
            pScopedAlias <- parseOrFail PostgreSQL scopedAliasSQL
            let scopedAliasRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pScopedAlias)
                                [MigrationFile "scoped_alias.sql" scopedAliasSQL (parsedUnits pScopedAlias) True]
            assertEqual
                "nested SELECT alias does not hide outer dropped column (#3)"
                [3]
                (map (locStatement . findingLocation) scopedAliasRefs)

            -- 3. SQLite trigger blocks only referenced columns, not unrelated dropped columns.
            let sqTrigSQL =
                    "CREATE TABLE t (a INT, b INT, c INT);\n"
                        <> "CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT NEW.a; END;\n"
                        <> "ALTER TABLE t DROP COLUMN a;\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "SELECT a FROM t;\n"
                        <> "SELECT b FROM t;\n"
            pSqTrig <- parseOrFail SQLite sqTrigSQL
            let sqTrigRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                SQLite
                                (parsedInitialSession pSqTrig)
                                [MigrationFile "sq_trig.sql" sqTrigSQL (parsedUnits pSqTrig) True]
            assertEqual
                "SQLite trigger blocks NEW.a (#5 clean) but allows dropping b (#6 caught)"
                [6]
                (map (locStatement . findingLocation) sqTrigRefs)

            -- 4. SQLite unqualified TRUE/FALSE falls back to boolean literal after dropping same-named column.
            let sqBoolSQL =
                    "CREATE TABLE t (id INT, true INT, false INT);\n"
                        <> "ALTER TABLE t DROP COLUMN true;\n"
                        <> "ALTER TABLE t DROP COLUMN false;\n"
                        <> "SELECT true, false FROM t;\n"
            pSqBool <- parseOrFail SQLite sqBoolSQL
            let sqBoolRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                SQLite
                                (parsedInitialSession pSqBool)
                                [MigrationFile "sq_bool.sql" sqBoolSQL (parsedUnits pSqBool) True]
            assertEqual "SQLite TRUE/FALSE boolean fallback stays clean" [] sqBoolRefs
        , testCase "alias clause visibility, SQLite UPDATE OF/DQS, conditional rename, and ALTER IF EXISTS" $ do
            -- 1. PG SELECT b AS b and WHERE b = 1 still catch dropped b, while ORDER BY b stays suppressed.
            let pgAliasVisSQL =
                    "CREATE TABLE t (a INT, b INT);\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "SELECT b AS b FROM t;\n"
                        <> "SELECT 1 AS b FROM t WHERE b = 1;\n"
                        <> "SELECT 1 AS b FROM t ORDER BY b;\n"
            pPgAliasVis <- parseOrFail PostgreSQL pgAliasVisSQL
            let pgAliasVisRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pPgAliasVis)
                                [MigrationFile "pg_alias_vis.sql" pgAliasVisSQL (parsedUnits pPgAliasVis) True]
            assertEqual
                "PG alias does not hide SELECT b AS b (#3) or WHERE b (#4), hides ORDER BY b (#5)"
                [3, 4]
                (map (locStatement . findingLocation) pgAliasVisRefs)

            -- 2. SQLite UPDATE OF header does not block DROP COLUMN tracking.
            let sqUofSQL =
                    "CREATE TABLE t (a INT, b INT);\n"
                        <> "CREATE TRIGGER tr AFTER UPDATE OF b ON t BEGIN SELECT NEW.a; END;\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "SELECT b FROM t;\n"
            pSqUof <- parseOrFail SQLite sqUofSQL
            let sqUofRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                SQLite
                                (parsedInitialSession pSqUof)
                                [MigrationFile "sq_uof.sql" sqUofSQL (parsedUnits pSqUof) True]
            assertEqual
                "SQLite UPDATE OF header does not hide dropped column (#4)"
                [4]
                (map (locStatement . findingLocation) sqUofRefs)

            -- 3. Conditional RENAME of a known-dropped source preserves destination removal history.
            let condRenSQL =
                    "CREATE TABLE public.a (id INT);\n"
                        <> "CREATE TABLE public.b (id INT);\n"
                        <> "DROP TABLE public.a;\n"
                        <> "DROP TABLE public.b;\n"
                        <> "ALTER TABLE IF EXISTS public.a RENAME TO b;\n"
                        <> "SELECT * FROM public.b;\n"
            pCondRen <- parseOrFail PostgreSQL condRenSQL
            let condRenRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pCondRen)
                                [MigrationFile "cond_ren.sql" condRenSQL (parsedUnits pCondRen) True]
            assertEqual
                "conditional RENAME of dropped source preserves dropped target (#6)"
                [6]
                (map (locStatement . findingLocation) condRenRefs)

            -- 4. SQLite unqualified double-quoted name stays clean (DQS fallback), while qualified/bracket/backtick warn.
            let sqDqsSQL =
                    "CREATE TABLE t (a INT, b INT);\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "SELECT \"b\" FROM t;\n"
                        <> "SELECT t.\"b\" FROM t;\n"
                        <> "SELECT [b] FROM t;\n"
                        <> "SELECT `b` FROM t;\n"
            pSqDqs <- parseOrFail SQLite sqDqsSQL
            let sqDqsRefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                SQLite
                                (parsedInitialSession pSqDqs)
                                [MigrationFile "sq_dqs.sql" sqDqsSQL (parsedUnits pSqDqs) True]
            assertEqual
                "SQLite unqualified \"b\" clean, qualified/bracket/backtick caught (#4, #5, #6)"
                [4, 5, 6]
                (map (locStatement . findingLocation) sqDqsRefs)

            -- 5. PG ALTER TABLE IF EXISTS still checks dropped columns when the table exists.
            let altIfExistsSQL =
                    "CREATE TABLE t (a INT, b INT);\n"
                        <> "ALTER TABLE t DROP COLUMN b;\n"
                        <> "ALTER TABLE IF EXISTS t ALTER COLUMN b SET NOT NULL;\n"
            pAltIfE <- parseOrFail PostgreSQL altIfExistsSQL
            let altIfERefs =
                    filter ((== "dropped-object-reference") . findingCode) $
                        lintFindings $
                            analyzeStaticRisksMulti
                                PostgreSQL
                                (parsedInitialSession pAltIfE)
                                [MigrationFile "alt_ife.sql" altIfExistsSQL (parsedUnits pAltIfE) True]
            assertEqual
                "ALTER TABLE IF EXISTS catches dropped column on existing table (#3)"
                [3]
                (map (locStatement . findingLocation) altIfERefs)
        , testCase
            "MySQL-family ALTER TABLE column-position anchor rejection and MariaDB 13.1.2 phases (#712)"
            $ do
                let check dialect rows expectedRejected expectedDropped = do
                        let sql = BSC.unlines rows
                        parsed <- parseOrFail dialect sql
                        let units = parsedUnits parsed
                            session = parsedInitialSession parsed
                            (graph, barriers, details) = analyzeStatementsForLintDetailed session units
                            report = analyzeStaticRisksDetailed dialect session sql units graph details
                            rejected =
                                [ unStatementId sid
                                | (sid, bs) <- Map.toList barriers
                                , any ((== MySQLFamilyRejectedAlterBarrier) . barrierReason) bs
                                ]
                            dropped =
                                [ locStatement (findingLocation finding)
                                | finding <- lintFindings report
                                , findingCode finding == "dropped-object-reference"
                                ]
                            label = show dialect <> ": " <> BSC.unpack sql
                        assertEqual label (replicate (length rows) Nothing) (map unitParseError units)
                        assertEqual (label <> " rejected") expectedRejected rejected
                        assertEqual (label <> " dropped-refs") expectedDropped dropped
                    tbl2 = "CREATE TABLE t(a INT,b INT);"
                    tbl3 = "CREATE TABLE t(a INT,b INT,x INT);"
                -- Issue repro: CHANGE after dropped anchor fails atomically; SELECT a remains valid.
                forM_ [MariaDB, MySQL] $ \dialect -> do
                    check
                        dialect
                        [ tbl3
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "ALTER TABLE t CHANGE COLUMN a c BIGINT AFTER b;"
                        , "SELECT a FROM t;"
                        ]
                        [3]
                        [3]
                    check
                        dialect
                        [ tbl3
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "ALTER TABLE t ADD COLUMN c INT AFTER b;"
                        , "SELECT c FROM t;"
                        ]
                        [3]
                        [3]
                    check
                        dialect
                        [ tbl3
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "ALTER TABLE t MODIFY COLUMN a BIGINT AFTER b;"
                        , "SELECT a FROM t;"
                        ]
                        [3]
                        [3]
                    -- Failed ADD b AFTER x (both dropped) preserves b's removed state.
                    check
                        dialect
                        [ tbl3
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "ALTER TABLE t DROP COLUMN x;"
                        , "ALTER TABLE t ADD COLUMN b INT AFTER x;"
                        , "SELECT b FROM t;"
                        ]
                        [4]
                        [4, 5]
                -- MariaDB 13.1.2 phase matrix (verified against sql_table.cc#L8648-L9153 in #712).
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT AFTER d, ADD COLUMN d INT;", "SELECT c FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN d INT, ADD COLUMN c INT AFTER d;", "SELECT d, c FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t DROP COLUMN b, ADD COLUMN c INT AFTER b;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT AFTER b, DROP COLUMN b;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT, ADD COLUMN c INT AFTER d;", "SELECT d, c FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT AFTER d, CHANGE COLUMN b d INT;", "SELECT d, c FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT, MODIFY COLUMN d INT FIRST;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t RENAME COLUMN b TO d, ADD COLUMN c INT AFTER d;", "SELECT d, c FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [ tbl2
                    , "ALTER TABLE t ADD COLUMN IF NOT EXISTS a INT AFTER missing, ADD COLUMN c INT;"
                    , "SELECT a, b, c FROM t;"
                    ]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t DROP COLUMN b, ADD COLUMN IF NOT EXISTS b INT;", "SELECT b FROM t;"]
                    []
                    [3]
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT, ADD COLUMN IF NOT EXISTS b INT;", "SELECT b FROM t;"]
                    []
                    [3]
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT, DROP COLUMN c;", "SELECT a, b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t DROP COLUMN b, ADD COLUMN b INT;", "SELECT b FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN b INT, DROP COLUMN b;", "SELECT b FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT, ADD COLUMN b INT;", "SELECT b, d FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN b INT, CHANGE COLUMN b d INT;", "SELECT b, d FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t DROP COLUMN b, MODIFY COLUMN b INT;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t MODIFY COLUMN b INT, DROP COLUMN b;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT, MODIFY COLUMN c BIGINT;", "SELECT c FROM t;"]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t ADD COLUMN c INT, CHANGE COLUMN c d INT;", "SELECT a, b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t RENAME COLUMN b TO d, CHANGE COLUMN d e INT;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT AFTER b;", "SELECT b FROM t;"]
                    [2]
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT AFTER d;", "SELECT b FROM t;"]
                    [2]
                    []
                -- Pre-ALTER implicit commit remains separate from atomic catalog rejection.
                let txSQL =
                        BSC.unlines
                            [ tbl3
                            , "ALTER TABLE t DROP COLUMN b;"
                            , "BEGIN;"
                            , "ALTER TABLE t CHANGE COLUMN a c BIGINT AFTER b;"
                            , "SELECT a FROM t;"
                            ]
                pTx <- parseOrFail MariaDB txSQL
                let (txGraph, txBarriers, txDetails) =
                        analyzeStatementsForLintDetailed (parsedInitialSession pTx) (parsedUnits pTx)
                    txReport =
                        analyzeStaticRisksDetailed
                            MariaDB
                            (parsedInitialSession pTx)
                            txSQL
                            (parsedUnits pTx)
                            txGraph
                            txDetails
                assertEqual
                    "failed ALTER inside tx still records rejection barrier"
                    [4]
                    [ unStatementId sid
                    | (sid, bs) <- Map.toList txBarriers
                    , any ((== MySQLFamilyRejectedAlterBarrier) . barrierReason) bs
                    ]
                assertEqual
                    "pre-ALTER implicit commit is still reported"
                    [4]
                    [ locStatement (findingLocation f)
                    | f <- lintFindings txReport
                    , findingCode f == "implicit-ddl-commit"
                    ]
                assertEqual
                    "SELECT a stays clean after failed ALTER inside tx"
                    [4]
                    [ locStatement (findingLocation f)
                    | f <- lintFindings txReport
                    , findingCode f == "dropped-object-reference"
                    ]
                -- Mixed index actions have not been validated by the column
                -- planner. A following placement must not use an inferred order.
                forM_ ["missing", "c"] $ \indexColumn ->
                    check
                        MariaDB
                        [ tbl2
                        , "ALTER TABLE t ADD COLUMN c INT FIRST, ADD INDEX ix(" <> indexColumn <> ");"
                        , "ALTER TABLE t ADD COLUMN d INT AFTER never_declared;"
                        ]
                        []
                        []
                -- Conservative fallback on opaque LIKE and ALGORITHM=INPLACE; MySQL multi-action stays conservative.
                check
                    MariaDB
                    [ "CREATE TABLE src(a INT);"
                    , "CREATE TABLE t LIKE src;"
                    , "ALTER TABLE t CHANGE COLUMN a c INT AFTER missing;"
                    ]
                    []
                    []
                check
                    MariaDB
                    [tbl2, "ALTER TABLE t CHANGE COLUMN a c INT AFTER missing, ALGORITHM=INPLACE;"]
                    []
                    []
                check
                    MySQL
                    [tbl2, "ALTER TABLE t CHANGE COLUMN b d INT, MODIFY COLUMN d INT FIRST;"]
                    []
                    []
        ]
