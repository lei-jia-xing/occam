-- | Replay the same relaxed slices produced by the static CLI.
module SemanticAlignmentChecks.DuckDB (duckdbSliceTests) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Either (isLeft)
import Data.IntSet qualified as IntSet
import Occam.Dependency (DependencyGraph (graphHasGlobalBarrier), analyzeStatementsForLintDetailed)
import Occam.Facts (StatementUnit (unitParseError))
import Occam.Parser (ParsedSQL (parsedInitialSession, parsedUnits), SQLDialect (DuckDB))
import Occam.StaticAnalysis (
    LintReport (lintFindings),
    StaticFinding (findingCode),
    analyzeStaticRisksDetailed,
 )
import SemanticAlignmentChecks.SliceAssertions (parseAndSlice, relaxedBackwardSlice)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase)
import TestSupport (executeDuckDBFixture)

duckdbSliceTests :: Maybe (ByteString -> IO [[Value]]) -> TestTree
duckdbSliceTests replay =
    testGroup
        "DuckDB static slice replay"
        [ testCase "CHECK dependencies use distinct physical roots and survive rejected changes" do
            let check body actions removed = do
                    let rows = ("CREATE TABLE t(" <> body <> ");") : ["ALTER TABLE t " <> a <> ";" | a <- actions]
                        ddl = BSC.unlines rows
                        sql = ddl <> "SELECT " <> removed <> " FROM t;"
                    (parsed, _, _, _) <- parseAndSlice DuckDB sql (length rows + 1)
                    let units = parsedUnits parsed
                        session = parsedInitialSession parsed
                        (graph, barriers, details) = analyzeStatementsForLintDetailed session units
                        report = analyzeStaticRisksDetailed DuckDB session sql units graph details
                    assertEqual (BSC.unpack sql) (replicate (length rows + 1) Nothing) (map unitParseError units)
                    pure (ddl, barriers, "dropped-object-reference" `elem` map findingCode (lintFindings report))
            forM_
                [ ("a INT,b INT CHECK(abs(b)>0)", ["DROP b"], "b")
                , ("a INT CHECK(b>0),b INT", ["DROP b"], "b")
                , ("a INT,b INT,CHECK(b+b>0)", ["DROP b"], "b")
                , ("a INT,b INT,CHECK(b>0)", ["RENAME COLUMN b TO k", "DROP k"], "k")
                , ("a INT,s STRUCT(x INT,y INT),CHECK(s.x>s.y)", ["DROP s"], "s")
                , ("a INT,t STRUCT(a INT),CHECK(t.a>0)", ["DROP a"], "a")
                , ("a INT,b INT,c INT,CHECK(b>a)", ["ALTER c TYPE BIGINT", "DROP c"], "c")
                ]
                $ \(body, actions, target) -> do
                    (ddl, barriers, dropped) <- check body actions target
                    assertBool (BSC.unpack ddl) (dropped && null barriers)
                    forM_ replay $ \execute -> assertEqual (BSC.unpack ddl) [[Number 0]] =<< execute (ddl <> "SELECT count(*) FROM t;")
            forM_
                [ ("a INT,s STRUCT(a INT),CHECK(s.a>a)", ["DROP a", "DROP s"], "s")
                , ("a INT,b INT,CONSTRAINT x CHECK(b>a),CONSTRAINT x CHECK(b>0)", ["DROP b", "DROP a"], "a")
                , ("a INT,b INT,c INT,CHECK(b>a)", ["DROP b", "RENAME COLUMN b TO k", "DROP k"], "k")
                , ("a INT,s STRUCT(x INT),CHECK(s.x>0)", ["ALTER s TYPE STRUCT(x BIGINT)"], "s")
                ]
                $ \(body, actions, target) -> do
                    (ddl, barriers, dropped) <- check body actions target
                    assertBool (BSC.unpack ddl) (not dropped && not (null barriers))
                    forM_ replay $ \_ -> do
                        result <- executeDuckDBFixture (ddl <> "SELECT count(*) FROM t;")
                        assertBool (BSC.unpack ddl) (isLeft result)
            -- Neither a qualifier without a matching physical root nor a
            -- generated column makes a proof about an unrelated DROP.
            forM_ ["a INT,t STRUCT(x INT),CHECK(t.x>0)", "a INT,b INT,g INT AS (b+1),CHECK(g>0)"] $ \body -> do
                (_, barriers, dropped) <- check body ["DROP a"] "a"
                assertBool (BSC.unpack body) (not dropped && not (null barriers))
        , testCase "DuckDB sequence defaults retain owner bindings for reads and advances" do
            let schemaSetup =
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE SEQUENCE a.s START 17;"
                    , "CREATE SEQUENCE b.s START 71;"
                    ]
                seed =
                    [ "CREATE TABLE a.seed AS SELECT nextval('a.s') AS v;"
                    , "CREATE TABLE b.seed AS SELECT nextval('b.s') AS v;"
                    ]
                checkBinding statements required expected = do
                    let sql = BSC.unlines statements
                        root = length statements
                    (parsed, graph, _, _) <- parseAndSlice DuckDB sql root
                    assertEqual (BSC.unpack sql) (replicate root Nothing) (map unitParseError (parsedUnits parsed))
                    let (kept, sliced) = relaxedBackwardSlice sql parsed graph root
                    forM_ required $ \idx -> assertBool (BSC.unpack sql) (IntSet.member idx kept)
                    forM_ replay $ \execute -> forM_ [sql, sliced] $ \source ->
                        assertEqual (BSC.unpack source) expected =<< execute source
            forM_ ["nextval('s')", "nextval('s')+1"] $ \expr ->
                checkBinding
                    ( schemaSetup
                        ++ seed
                        ++ [ "USE b;"
                           , "CREATE TABLE a.z(i INT DEFAULT " <> expr <> ");"
                           , "USE a;"
                           , "INSERT INTO a.z DEFAULT VALUES;"
                           , "SELECT currval('a.s');"
                           ]
                    )
                    [3, 5, 8, 10]
                    [[Number 18]]
            checkBinding
                ( schemaSetup
                    ++ seed
                    ++ [ "USE a;"
                       , "CREATE TABLE z(i INT DEFAULT currval('s'));"
                       , "USE b;"
                       , "INSERT INTO a.z DEFAULT VALUES;"
                       , "SELECT i FROM a.z;"
                       ]
                )
                [3, 5, 8, 10]
                [[Number 17]]
        , testCase "DuckDB composed defaults bind sequences and read live variables when used" do
            checkSlice
                [ "CREATE SEQUENCE s START 17;"
                , "CREATE TABLE seed AS SELECT nextval('s') AS v;"
                , "CREATE TABLE z(i INT DEFAULT nextval('s')+1);"
                , "INSERT INTO z DEFAULT VALUES;"
                , "SELECT currval('s');"
                ]
                [1 .. 5]
                [[Number 18]]
            checkSlice
                [ "SET VARIABLE hi=3;"
                , "CREATE TABLE z(i INT DEFAULT getvariable('hi')::INT);"
                , "SET VARIABLE hi=71;"
                , "INSERT INTO z DEFAULT VALUES;"
                , "SELECT i FROM z;"
                ]
                [1 .. 5]
                [[Number 71]]
        , testCase "DuckDB added defaults backfill eagerly and do not observe later reads" do
            checkSlice
                [ "SET VARIABLE hi=3;"
                , "CREATE TABLE z(i INT);"
                , "INSERT INTO z VALUES(1);"
                , "ALTER TABLE z ADD COLUMN v INT DEFAULT getvariable('hi')::INT;"
                , "SET VARIABLE hi=71;"
                , "SELECT v FROM z;"
                ]
                [1, 2, 3, 4, 6]
                [[Number 3]]
            checkSlice
                [ "CREATE SEQUENCE s START 17;"
                , "CREATE TABLE seed AS SELECT nextval('s') AS v;"
                , "CREATE TABLE z(i INT);"
                , "INSERT INTO z VALUES(1);"
                , "ALTER TABLE z ADD COLUMN v INT DEFAULT nextval('s')+1;"
                , "CREATE TABLE snap AS SELECT v FROM z;"
                , "SELECT currval('s');"
                ]
                [1, 2, 3, 4, 5, 7]
                [[Number 18]]
        , testCase "stored generated expressions and checks observe live execution" do
            let prefix = ["CREATE SEQUENCE s START 17;", "CREATE TABLE seed AS SELECT nextval('s') AS v;"]
                generated = "CREATE TABLE z(i INTEGER, x BIGINT GENERATED ALWAYS AS (nextval('s')));"
                checked = "CREATE TABLE z(i INTEGER CHECK(nextval('s') > 0));"
                insert = "INSERT INTO z(i) VALUES(1);"
                observe = "SELECT currval('s');"
            forM_ [generated, checked] $ \definition ->
                checkSlice (prefix ++ [definition, insert, observe]) [1 .. 5] [[Number 19]]
            checkSlice
                (prefix ++ [generated, insert, "CREATE TABLE snap AS SELECT x FROM z;", observe])
                [1 .. 6]
                [[Number 20]]
        , testCase "a virtual generated column reads the current DuckDB variable" do
            checkSlice
                [ "SET VARIABLE hi=3;"
                , "CREATE TABLE z(i INTEGER, x INTEGER GENERATED ALWAYS AS (getvariable('hi')::INTEGER));"
                , "INSERT INTO z(i) VALUES(1);"
                , "SET VARIABLE hi=71;"
                , "SELECT x FROM z;"
                ]
                [1 .. 5]
                [[Number 71]]
        , testCase "scalar and table macros bind separate definitions and live inputs" do
            let inc = "CREATE MACRO inc(x) AS x + 1;"
                noise = "CREATE TABLE unrelated(id INT);"
                call = "SELECT inc(4);"
                setup = ["CREATE TABLE rates(i INT);", "INSERT INTO rates VALUES(4);"]
                rate = "CREATE MACRO rate() AS TABLE SELECT i FROM rates;"
                scalar = "CREATE MACRO rate() AS (SELECT sum(i) FROM rates);"
                tableCall = "SELECT * FROM rate();"
            checkSlice [inc, noise, call] [1, 3] [[Number 5]]
            checkSlice (setup ++ [rate, noise, tableCall]) [1, 2, 3, 5] [[Number 4]]
            checkSlice
                (setup ++ [scalar, noise, "INSERT INTO rates VALUES(2);", "SELECT rate();"])
                [1, 2, 3, 5, 6]
                [[Number 6]]
            checkSlice (setup ++ [rate, scalar, tableCall]) [1, 2, 3, 5] [[Number 4]]
            checkSlice [inc, "CREATE TEMP MACRO inc(x) AS x+2;", call] [2, 3] [[Number 6]]
            checkSlice [inc, "CREATE OR REPLACE MACRO inc(x) AS x+10;", call] [1, 2, 3] [[Number 14]]
            checkSlice
                [inc, "CREATE MACRO m(x) AS inc(x);", "CREATE OR REPLACE MACRO inc(x) AS x+10;", "SELECT m(1);"]
                [1 .. 4]
                [[Number 11]]
            forM_
                [[inc, noise, call], setup ++ [rate, noise, tableCall], setup ++ [scalar, noise, "SELECT rate();"]]
                $ \statements -> do
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines statements) (length statements)
                    assertBool "known calls do not require global barriers" (not (graphHasGlobalBarrier graph))
                    assertBool
                        "full graph also removes unrelated DDL"
                        (not (IntSet.member (length statements - 1) deps))
            forM_
                [[inc, "SELECT mystery(1);"], [inc, "DROP MACRO inc;", call], ["BEGIN;", inc, "ROLLBACK;", call]]
                $ \statements -> do
                    (_, graph, _, _) <- parseAndSlice DuckDB (BSC.unlines statements) (length statements)
                    assertBool "unresolved calls retain a barrier" (graphHasGlobalBarrier graph)
        , testCase "a rejected replacement retains the old macro and its live input" do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE src(i INT);"
                        , "CREATE MACRO val() AS (SELECT sum(i) FROM src);"
                        , "CREATE OR REPLACE MACRO val() AS nonexistent_column;"
                        , "INSERT INTO src VALUES (41);"
                        , "SELECT val();"
                        ]
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql 5
            let (kept, _) = relaxedBackwardSlice sql parsed graph 5
            assertEqual "an attempted replacement may fail at bind time" [1 .. 5] (IntSet.toList kept)
        , testCase "a rejected view definition keeps possible live bodies" do
            let table = "CREATE TABLE src(i INT);"
                view = "CREATE VIEW v AS SELECT i FROM src;"
                bad = "CREATE OR REPLACE VIEW v AS SELECT badcol;"
                write = "INSERT INTO src VALUES(41);"
                readView = "SELECT * FROM v;"
                check statements = do
                    let sql = BSC.unlines statements
                        root = length statements
                    (parsed, graph, _, _) <- parseAndSlice DuckDB sql root
                    assertEqual "keep the surviving body and its execution" [1 .. root] $
                        IntSet.toList (fst (relaxedBackwardSlice sql parsed graph root))
            check [table, view, bad, write, readView]
            check [table, "CREATE VIEW v AS SELECT badcol;", view, write, readView]
            check
                [ "CREATE SEQUENCE s START 17;"
                , "CREATE VIEW v AS SELECT nextval('s') AS i;"
                , bad
                , readView
                , "SELECT coalesce(last_value,-1) FROM duckdb_sequences() WHERE sequence_name='s';"
                ]
        , testCase "a failed first CREATE does not occupy the macro slot" do
            let sql = BSC.unlines ["CREATE MACRO f() AS missing_column;", "CREATE MACRO f() AS 41;", "SELECT f();"]
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql 3
            assertEqual "the second body may be the only successful definition" [1 .. 3] $
                IntSet.toList (fst (relaxedBackwardSlice sql parsed graph 3))
        , testCase "macro sequence effects belong to the invocation, not the declaration" do
            let seqStmt = "CREATE SEQUENCE s START 41;"
                tick = "CREATE MACRO tick() AS nextval('s');"
                nested = "CREATE MACRO nested() AS tick();"
                obs = "SELECT currval('s');"
                call = "CREATE TABLE observed AS SELECT tick() AS i;"
            checkSlice [seqStmt, tick, call, nested, obs] [1, 2, 3, 5] [[Number 41]]
            checkSlice
                [seqStmt, tick, nested, "CREATE TABLE observed AS SELECT nested() AS i;", obs]
                [1 .. 5]
                [[Number 41]]
        , testCase "ALTER COLUMN TYPE USING rewrites rows and evaluates sequences and macros" do
            let seqStmt = "CREATE SEQUENCE s START 40;"
                table = "CREATE TABLE t(x INTEGER);"
                insert = "INSERT INTO t VALUES (7),(8),(9);"
                using = "ALTER TABLE t ALTER COLUMN x SET DATA TYPE BIGINT USING nextval('s');"
                obs = "SELECT currval('s');"
                rows = "SELECT x FROM t ORDER BY x;"
            checkSlice [seqStmt, table, insert, using, obs] [1 .. 5] [[Number 42]]
            checkSlice [seqStmt, table, insert, using, rows] [1 .. 5] [[Number 40], [Number 41], [Number 42]]
            checkSlice
                [ seqStmt
                , table
                , insert
                , "CREATE MACRO tick() AS nextval('s');"
                , "ALTER TABLE t ALTER x TYPE BIGINT USING tick();"
                , obs
                ]
                [1 .. 6]
                [[Number 42]]
            checkSlice
                [ table
                , insert
                , "CREATE TABLE unrelated(y INT);"
                , "ALTER TABLE t ALTER COLUMN x SET TYPE BIGINT USING x + 1;"
                , rows
                ]
                [1, 2, 4, 5]
                [[Number 8], [Number 9], [Number 10]]
        , testCase "live catalogs retain deferred sequence writes but not pure or schema-only reads" do
            let seqStmt = "CREATE SEQUENCE s START 17;"
                tick = "CREATE MACRO tick() AS nextval('s');"
                pureFn = "CREATE MACRO pure_fn() AS 1;"
                obs = "SELECT coalesce(last_value, -1) FROM duckdb_sequences() WHERE sequence_name='s';"
                viewDef = "CREATE VIEW v AS SELECT nextval('s') AS x;"
            checkSlice
                [seqStmt, tick, pureFn, "SELECT tick();", "SELECT pure_fn();", obs]
                [1, 2, 3, 4, 6]
                [[Number 17]]
            checkSlice [seqStmt, tick, "SELECT tick();", "SELECT tick();", obs] [1 .. 5] [[Number 18]]
            checkSlice [seqStmt, viewDef, "DESCRIBE v;", obs] [1, 2, 4] [[Number (-1)]]
            checkSlice [seqStmt, viewDef, "SELECT x FROM v;", obs] [1 .. 4] [[Number 17]]
            checkSlice [seqStmt, viewDef, "SELECT x FROM v;", "SELECT currval('s');"] [1 .. 4] [[Number 17]]
        , testCase "stored views expand macros in the owner scope, not the definition or reader session" do
            let prefix =
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE SEQUENCE a.s START 17;"
                    , "CREATE SEQUENCE b.s START 91;"
                    , "SET schema='a';"
                    , "CREATE MACRO tick() AS nextval('s');"
                    , "CREATE VIEW a.v AS SELECT tick() AS x;"
                    , "SET schema='b';"
                    , "CREATE MACRO tick() AS nextval('s');"
                    ]
                statements = prefix ++ ["SELECT * FROM a.v;", "SELECT currval('a.s');"]
                sql = BSC.unlines statements
                root = length statements
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql root
            let (kept, sliced) = relaxedBackwardSlice sql parsed graph root
            assertBool "the read of a.v can advance a.s" (IntSet.member 10 kept)
            forM_ replay $ \execute -> forM_ [sql, sliced] $ \source ->
                assertEqual (BSC.unpack source) [[Number 17]] =<< execute source
        , testCase "attached macro creation binds its inputs before direct calls use the reader namespace" do
            checkSlice
                [ "ATTACH ':memory:' AS other;"
                , "CREATE SCHEMA q;"
                , "CREATE SCHEMA other.q;"
                , "CREATE SEQUENCE q.s START 17;"
                , "CREATE SEQUENCE other.q.s START 91;"
                , "CREATE MACRO q.tick() AS nextval('q.s');"
                , "USE other.q;"
                , "CREATE MACRO tick() AS nextval('q.s');"
                , "USE memory.main;"
                , "SELECT other.q.tick();"
                , "SELECT currval('memory.q.s');"
                ]
                ([1 .. 5] ++ [7 .. 11])
                [[Number 17]]
        , testCase "a macro in a column DEFAULT writes only when the insert requests it" do
            let seqStmt = "CREATE SEQUENCE s START 41;"
                tick = "CREATE MACRO tick() AS nextval('s');"
                obs = "SELECT currval('s');"
            checkSlice
                [seqStmt, tick, "CREATE TABLE t(i BIGINT DEFAULT tick());", "INSERT INTO t DEFAULT VALUES;", obs]
                [1 .. 5]
                [[Number 41]]
            checkSlice
                [ seqStmt
                , tick
                , "CREATE MACRO nested() AS tick();"
                , "CREATE TABLE t(i BIGINT DEFAULT nested()+1);"
                , "INSERT INTO t DEFAULT VALUES;"
                , "INSERT INTO t(i) VALUES(2);"
                , obs
                ]
                [1, 2, 3, 4, 5, 7]
                [[Number 41]]
        , testCase "ALTER SET DEFAULT defers the macro until an omitted value and DROP DEFAULT clears it" do
            let setup =
                    [ "CREATE SEQUENCE s START 41;"
                    , "CREATE MACRO tick() AS nextval('s');"
                    , "CREATE TABLE t(i BIGINT);"
                    , "ALTER TABLE t ALTER COLUMN i SET DEFAULT tick();"
                    ]
                insert = "INSERT INTO t DEFAULT VALUES;"
                obs = "SELECT currval('s');"
            checkSlice (setup ++ [insert, obs]) [1 .. 6] [[Number 41]]
            let sql = BSC.unlines (setup ++ [insert, "ALTER TABLE t ALTER COLUMN i DROP DEFAULT;", insert, obs])
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql 8
            let (kept, _) = relaxedBackwardSlice sql parsed graph 8
            assertBool
                "only the first omitted value invokes tick"
                (IntSet.member 5 kept && not (IntSet.member 7 kept))
        , testCase "macro lookups follow schema and transaction lifetimes" do
            let create = "CREATE MACRO inc(x) AS x + 1;"
                call = "SELECT inc(4);"
            checkSlice [create, "BEGIN;", "DROP MACRO inc;", "ROLLBACK;", call] [1, 2, 4, 5] [[Number 5]]
            checkSlice
                [ "CREATE SCHEMA s;"
                , "CREATE MACRO s.inc(x) AS x + 1;"
                , "DROP SCHEMA s CASCADE;"
                , "CREATE SCHEMA s;"
                , "CREATE MACRO s.inc(x) AS x + 8;"
                , "SELECT s.inc(4);"
                ]
                [1 .. 6]
                [[Number 12]]
            forM_
                [ ("CREATE MACRO m() AS (SELECT sum(i) FROM t);", "SELECT m();")
                , ("CREATE MACRO m() AS TABLE SELECT i FROM t;", "SELECT * FROM m();")
                , ("CREATE MACRO m() AS TABLE SELECT * FROM query_table('t');", "SELECT * FROM m();")
                ]
                $ \(definition, invoke) ->
                    checkSlice
                        [ "CREATE TABLE t(i INT);"
                        , "INSERT INTO t VALUES(1);"
                        , definition
                        , "DROP TABLE t;"
                        , "CREATE TABLE t(i INT);"
                        , "INSERT INTO t VALUES(2);"
                        , invoke
                        ]
                        [1 .. 7]
                        [[Number 2]]
            checkSlice
                [ "CREATE TABLE t(i INT);"
                , "INSERT INTO t VALUES(1);"
                , "CREATE MACRO m() AS (SELECT sum(i) FROM t);"
                ]
                [1, 3]
                []
            checkSlice
                [ "CREATE TABLE t(b BOOLEAN);"
                , "INSERT INTO t VALUES(false);"
                , "CREATE MACRO contains(xs,y) AS (SELECT b FROM t);"
                , "DROP TABLE t;"
                , "CREATE TABLE t(b BOOLEAN);"
                , "INSERT INTO t VALUES(true);"
                , "SELECT 2 IN [1,2];"
                ]
                [1 .. 7]
                [[Bool True]]
            let dropPure =
                    [ "CREATE TABLE rates(i INT);"
                    , "INSERT INTO rates VALUES(4);"
                    , "CREATE MACRO rate() AS (SELECT sum(i) FROM rates);"
                    , "CREATE MACRO other(x) AS x + 1;"
                    , "DROP MACRO other;"
                    , "CREATE TABLE unrelated(i INT);"
                    , "SELECT rate();"
                    ]
            checkSlice dropPure [1, 2, 3, 7] [[Number 4]]
            (_, dropPureGraph, _, _) <- parseAndSlice DuckDB (BSC.unlines dropPure) (length dropPure)
            assertBool
                "DROP MACRO does not fence macro body builtins"
                (not (graphHasGlobalBarrier dropPureGraph))
        , testCase "a stored view reads live scalar and table macro inputs" do
            let check definition query =
                    checkSlice
                        [ "CREATE TABLE t(i INT);"
                        , "INSERT INTO t VALUES(5);"
                        , definition
                        , "CREATE VIEW v AS " <> query <> ";"
                        , "INSERT INTO t VALUES(7);"
                        , "SELECT sum(i) FROM v;"
                        ]
                        [1 .. 6]
                        [[Number 12]]
            check "CREATE MACRO val() AS (SELECT sum(i) FROM t);" "SELECT val() AS i"
            check "CREATE MACRO val() AS TABLE SELECT i FROM t;" "SELECT * FROM val()"
        , testCase "ASOF FULL, SEMI and ANTI keep matching inputs without exposing match-only columns" do
            let setup =
                    [ "CREATE TABLE trades(ts INT,v INT);"
                    , "INSERT INTO trades VALUES(0,10),(1,11),(2,12);"
                    , "CREATE TABLE prices(ts INT,v INT);"
                    , "INSERT INTO prices VALUES(1,101),(3,103);"
                    , "UPDATE prices SET ts=2 WHERE ts=1;"
                    , "CREATE TABLE unused(i INT);"
                    ]
                check query = checkSlice (setup ++ [query]) [1, 2, 3, 4, 5, 7]
            check
                "SELECT t.v,r.v FROM trades t ASOF FULL OUTER JOIN prices r ON t.ts>=r.ts ORDER BY t.v NULLS LAST,r.v;"
                [[Number 10, Null], [Number 11, Null], [Number 12, Number 101], [Null, Number 103]]
            check
                "SELECT v FROM trades t ASOF SEMI JOIN prices r ON t.ts>=r.ts ORDER BY v;"
                [[Number 12]]
            check
                "SELECT v FROM trades t ASOF ANTI JOIN prices r ON t.ts>=r.ts ORDER BY v;"
                [[Number 10], [Number 11]]
        , testCase "container IN keeps columns, NULL semantics and the contains macro" do
            checkSlice
                [ "CREATE TABLE allowed(ids INTEGER[]);"
                , "INSERT INTO allowed VALUES ([1,2]);"
                , "CREATE TABLE unused(i INT);"
                , "SELECT 2 IN ids FROM allowed;"
                ]
                [1, 2, 4]
                [[Bool True]]
            checkSlice
                ["SELECT 2 IN [1,NULL], 2 NOT IN [1,NULL], 2 IN (1,NULL), 2 IN MAP {2:'x'}, 'a' IN 'abc';"]
                [1]
                [[Bool False, Bool True, Null, Bool True, Bool True]]
            let shadow = "CREATE MACRO contains(xs,y) AS false;"
            checkSlice
                [shadow, "SELECT 2 IN [1,2], 2 NOT IN [1,2], system.main.contains([1,2],2);"]
                [1, 2]
                [[Bool False, Bool True, Bool True]]
            checkSlice [shadow, "SELECT 2 IN (1,2);"] [2] [[Bool True]]
        , testCase "query_table binds only literal inputs, including quoted names and CTEs" do
            let setup = ["CREATE TABLE t(i INT);", "INSERT INTO t VALUES(5);", "CREATE TABLE unused(a INT);"]
                run from = checkSlice (setup ++ ["SELECT * FROM " <> from <> ";"]) [1, 2, 4] [[Number 5]]
            let schema = "CREATE SCHEMA system;"
                ambiguous = "SELECT * FROM system.query_table('t');"
                sql = BSC.unlines (setup ++ [schema, ambiguous])
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql 5
            assertBool "a two-part function name needs the conflicting schema" $
                IntSet.member 4 (fst (relaxedBackwardSlice sql parsed graph 5))
            checkSlice (setup ++ [schema, "SELECT * FROM system.main.query_table('t');"]) [1, 2, 5] [[Number 5]]
            run "query_table('t')"
            run "system.main.query_table('memory.main.t')"
            checkSlice
                (setup ++ ["WITH t AS (SELECT 8 i) SELECT * FROM query_table('t');"])
                [4]
                [[Number 8]]
            checkSlice
                (setup ++ ["CREATE TABLE \"x.y\" AS SELECT 4 i;", "SELECT sum(i) FROM query_table(['t','\"x.y\"']);"])
                [1, 2, 4, 5]
                [[Number 9]]
            checkSlice
                [ "CREATE TABLE t1(a INT, b INT);"
                , "INSERT INTO t1 VALUES (1, 2);"
                , "CREATE TABLE t2(b INT, a INT);"
                , "INSERT INTO t2 VALUES (20, 10);"
                , "CREATE TABLE unused(i INT);"
                , "SELECT sum(a) FROM query_table(['t1','t2'], true);"
                ]
                [1, 2, 3, 4, 6]
                [[Number 11]]
            let shadow = "CREATE MACRO query_table(n) AS TABLE SELECT 9 i;"
                call = "SELECT * FROM query_table('t');"
            checkSlice (setup ++ [shadow, call]) [4, 5] [[Number 9]]
            checkSlice (setup ++ [shadow, "SELECT * FROM system.main.query_table('t');"]) [1, 2, 5] [[Number 5]]
            checkSlice (setup ++ [shadow, "DROP MACRO TABLE query_table;", call]) [1, 2, 4, 5, 6] [[Number 5]]
            (_, computedGraph, _, _) <- parseAndSlice DuckDB "SELECT * FROM query_table('t' || '');" 1
            assertBool "computed name stays opaque" (graphHasGlobalBarrier computedGraph)
        ]
    where
        checkSlice :: [ByteString] -> [Int] -> [[Value]] -> Assertion
        checkSlice statements expected rows = do
            let sql = BSC.unlines statements
                root = length statements
            (parsed, graph, _, _) <- parseAndSlice DuckDB sql root
            assertEqual (BSC.unpack sql) (replicate root Nothing) (map unitParseError (parsedUnits parsed))
            let (kept, sliced) = relaxedBackwardSlice sql parsed graph root
            assertEqual (BSC.unpack sql) expected (IntSet.toList kept)
            forM_ replay $ \execute -> forM_ [sql, sliced] $ \source -> assertEqual (BSC.unpack source) rows =<< execute source
