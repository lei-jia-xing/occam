module DependencyChecks.ViewAndBarrierChecks (checks) where

import Control.Monad (forM_, unless)
import Data.ByteString.Char8 qualified as BSC
import Data.Maybe (isJust)
import DependencyChecks.Support (
    analyze,
    analyzeParsed,
    definedColumns,
    dependenciesFor,
    factsFor,
    has,
    hasStatementRead,
    isNamedIndex,
    opsFor,
    readsFor,
    ref,
    tableDefinition,
    writesFor,
 )
import Occam.Core (
    BarrierReason (..),
    BarrierScope (..),
    Ident (..),
    ReadFact (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    StatementId (..),
    TableDef (..),
 )
import Occam.Dependency (graphHasGlobalBarrier)
import Occam.Parser (SQLDialect (..))
import Occam.Slicer (backwardSlice)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

checks :: [TestTree]
checks =
    [ testCase "TABLE query bodies retain external sources without capturing CTE shadows" $
        mapM_
            ( \(query, expectedWrites) -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE t (a INT);"
                            , "CREATE TABLE u (a INT);"
                            , "INSERT INTO t VALUES (1);"
                            , "INSERT INTO u VALUES (2);"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertBool
                    ("TABLE query reaches exactly its source writes: " ++ BSC.unpack query)
                    (all (\sid -> has (StatementId sid) deps == (sid `elem` expectedWrites)) [3, 4])
            )
            [ ("(TABLE t);", [3])
            , ("SELECT * FROM (TABLE t) AS q;", [3])
            , ("(TABLE t) UNION ALL TABLE u;", [3, 4])
            , ("WITH u AS (TABLE t) TABLE u;", [3])
            , ("CREATE TABLE copied AS TABLE t;", [3])
            ]
    , testCase "DuckDB COLUMNS reads are not narrowed to explicit columns or zipped to view aliases" do
        let check statements expected = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines $
                            [ "CREATE TABLE t(a INT, b INT);"
                            , "INSERT INTO t VALUES (1, 2);"
                            , "UPDATE t SET b=42;"
                            , "CREATE TABLE noise(n INT);"
                            ]
                                ++ statements
                let deps = backwardSlice (StatementId (4 + length statements)) graph
                assertEqual (show statements) expected (has (StatementId 3) deps)
                assertBool "no global barrier" (not (has (StatementId 4) deps))
        check ["SELECT a, COLUMNS(*) FROM t;"] True
        check ["SELECT a, COLUMNS(['b']) FROM t;"] True
        check ["SELECT a, COLUMNS(t.* RENAME (b AS renamed)) FROM t;"] True
        check ["CREATE VIEW v(x,y) AS SELECT COLUMNS(*),a FROM t;", "SELECT y FROM v;"] True
        check ["CREATE VIEW v AS SELECT a FROM t WHERE COLUMNS(*)<10;", "SELECT a FROM v;"] True
        check ["SELECT a, count(*) FROM t GROUP BY a;"] False
    , testCase "DuckDB wrapped stars retain source writes without turning ordinary LIKE into a star" do
        let check suffix expected = do
                graph <-
                    analyzeParsed DuckDB $
                        "CREATE TABLE t(a INT, b INT); INSERT INTO t VALUES (1,2); UPDATE t SET b=42; CREATE TABLE noise(n INT); "
                            <> suffix
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack suffix) expected (has (StatementId 3) deps)
                assertBool "no global barrier" (not (has (StatementId 4) deps))
        check "SELECT a, (t.* EXCLUDE a) FROM t;" True
        check "SELECT a, * NOT SIMILAR TO 'a' FROM t;" True
        check "SELECT a FROM t WHERE * LIKE 'b';" True
        check "SELECT a FROM t WHERE (* GLOB 'b') AND true ORDER BY a;" True
        check "SELECT a FROM t WHERE a>0 AND (t.* ILIKE 'B');" True
        check "SELECT a FROM t ORDER BY t.* GLOB 'b' LIMIT 1;" True
        check "SELECT a, (a::VARCHAR LIKE '1') FROM t;" False
        graph <-
            analyzeParsed DuckDB $
                "CREATE TABLE t(a INT, s STRUCT(b INT)); INSERT INTO t VALUES (1,{'b':2}); "
                    <> "UPDATE t SET s={'b':42}; SELECT a, s.* LIKE 'b' FROM t;"
        assertBool
            "the star may name a struct column"
            (has (StatementId 3) (backwardSlice (StatementId 4) graph))
    , testCase "DuckDB dotted fields read their STRUCT column, not an unrelated update" do
        let check statements expected = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines $
                            [ "CREATE TABLE t(a INT, s STRUCT(b INT), spare INT);"
                            , "INSERT INTO t VALUES (1,{'b':2},3);"
                            , "UPDATE t SET s={'b':42};"
                            , "UPDATE t SET spare=4;"
                            ]
                                ++ statements
                let deps = backwardSlice (StatementId (4 + length statements)) graph
                assertEqual (show statements) expected (has (StatementId 3) deps)
                assertBool "still narrows the same input" (not (has (StatementId 4) deps))
        check ["SELECT a,s.b FROM t;"] True
        check ["SELECT q.a,q.s.b FROM t AS q;"] True
        check ["SELECT a FROM t WHERE main.t.s.b=42;"] True
        check ["UPDATE t SET a=s.b;", "SELECT a FROM t;"] True
        check ["CREATE VIEW v AS SELECT a,s.b AS p FROM t;", "SELECT p FROM v;"] True
        check ["CREATE VIEW v AS SELECT a,s.b AS p FROM t;", "SELECT a FROM v;"] False
        check ["SELECT t.a FROM t;"] False
        check ["SELECT s.b FROM t AS s;"] True
        check ["CREATE VIEW v AS SELECT a,s,spare FROM t;", "SELECT q.a FROM v AS q;"] False
        check
            [ "CREATE VIEW v AS SELECT a,s,spare FROM t;"
            , "CREATE VIEW w AS SELECT q.a FROM v AS q;"
            , "SELECT a FROM w;"
            ]
            False
        check ["UPDATE t AS s SET a=s.b;", "SELECT a FROM t;"] True
        check
            [ "CREATE VIEW v AS SELECT a,spare FROM t;"
            , "CREATE VIEW w AS SELECT DISTINCT q.a FROM v AS q;"
            , "SELECT a FROM w;"
            ]
            False
        check ["CREATE VIEW w AS SELECT DISTINCT s.b AS x FROM t AS s;", "SELECT x FROM w;"] True
        check ["CREATE VIEW v AS SELECT a,s.b AS p FROM t AS s;", "SELECT p FROM v;"] True
        check ["CREATE VIEW v AS SELECT a,s.b AS p FROM t AS s;", "SELECT a FROM v;"] False
        check
            [ "CREATE TABLE u(k INT);"
            , "INSERT INTO u VALUES(1);"
            , "SELECT t.a FROM u AS s CROSS JOIN t WHERE s.b=42;"
            ]
            True
    , testCase "main.t sees a DuckDB temporary shadow but a SQLite permanent table" do
        let check dialect suffix expected = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(a INT);"
                            , "INSERT INTO t VALUES(1);"
                            , "CREATE TEMP TABLE t(a INT);"
                            , "INSERT INTO temp.t VALUES(2);"
                            , "CREATE TABLE noise(z INT);"
                            , suffix
                            ]
                let deps = backwardSlice (StatementId 6) graph
                assertEqual
                    (show dialect ++ ": " ++ BSC.unpack suffix)
                    expected
                    [i | i <- [2, 4, 5], has (StatementId i) deps]
        check SQLite "SELECT a FROM main.t;" [2]
        check DuckDB "SELECT a FROM main.t;" [4]
        check DuckDB "SELECT a FROM temp.main.t;" [4]
        check DuckDB "SELECT a FROM memory.main.t;" [2]
        check DuckDB "SELECT a FROM memory.t;" [2]
        check DuckDB "SELECT a FROM t;" [4]
    , testCase "DuckDB USE memory.schema keeps the schema and selects the right relation" do
        let check query expected = do
                graph <-
                    analyzeParsed DuckDB $
                        "CREATE TABLE t(a INT); INSERT INTO t VALUES(1); CREATE SCHEMA s; CREATE TABLE s.t(a INT); INSERT INTO s.t VALUES(2); USE memory.s; CREATE TABLE noise(k INT); "
                            <> query
                let deps = backwardSlice (StatementId 8) graph
                assertEqual (BSC.unpack query) expected [i | i <- [2, 3, 5, 6, 7], has (StatementId i) deps]
        check "SELECT a FROM t;" [3, 5, 6]
        check "SELECT a FROM memory.t;" [3, 5, 6]
        check "SELECT a FROM memory.main.t;" [2, 3, 6]
    , testCase "permanent DuckDB views drop their own catalog but retain their schema" do
        let check ddl expected = do
                graph <-
                    analyzeParsed DuckDB $
                        "CREATE TABLE t(k INT); INSERT INTO t VALUES(1); CREATE SCHEMA s; CREATE TABLE s.t(k INT); INSERT INTO s.t VALUES(2); "
                            <> ddl
                            <> " USE memory.main; SELECT k FROM s.v;"
                assertBool (BSC.unpack ddl) (has (StatementId expected) (backwardSlice (StatementId 8) graph))
        check "CREATE VIEW s.v AS SELECT k FROM t;" 5
        check "CREATE VIEW s.v AS SELECT k FROM memory.t;" 5
        check "CREATE VIEW s.v AS SELECT k FROM memory.main.t;" 2
    , testCase "DuckDB temporary views inherit a permanent caller's schema, not its catalog" do
        let check source projection expected = do
                let sql =
                        [ "CREATE SCHEMA b;"
                        , "CREATE TABLE t(k INT,spare INT);"
                        , "INSERT INTO t VALUES(1,0);"
                        , "CREATE TEMP VIEW v AS SELECT " <> projection <> " FROM " <> source <> ";"
                        , "CREATE TABLE b.t(k INT,spare INT);"
                        , "INSERT INTO b.t VALUES(2,0),(3,0);"
                        , "CREATE VIEW b.w AS SELECT k FROM v;"
                        , "UPDATE b.t SET k=8;"
                        , "UPDATE b.t SET spare=9;"
                        , "SELECT k FROM b.w;"
                        ]
                graph <- analyzeParsed DuckDB (BSC.unlines sql)
                let deps = backwardSlice (StatementId 10) graph
                assertBool "definition requires the visible source" (has (StatementId expected) deps)
                assertEqual
                    "keep only visible k updates"
                    (expected == 6 && projection /= "1 AS k")
                    (has (StatementId 8) deps)
                assertBool "not an unrelated update" (not (has (StatementId 9) deps))
        check "t" "k" 6
        check "t" "DISTINCT k" 6
        check "t" "1 AS k" 6
        check "memory.t" "k" 6
        check "memory.main.t" "k" 3
    , testCase "DuckDB nested views check physical sampling in the same schema as data reads" do
        let check sample expected = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE SCHEMA b;"
                            , "CREATE TABLE t(k INT);"
                            , "CREATE TEMP VIEW v AS SELECT k FROM t;"
                            , "CREATE VIEW b.w AS SELECT k FROM v;"
                            , "CREATE TABLE base(k INT,j INT PRIMARY KEY);"
                            , "INSERT INTO base SELECT range,range FROM range(10);"
                            , "CREATE VIEW b.t AS SELECT k FROM base " <> sample <> ";"
                            , "UPDATE base SET j=j+200 WHERE k<3;"
                            , "SELECT k FROM b.w ORDER BY k;"
                            ]
                assertEqual "physical move" expected (has (StatementId 8) (backwardSlice (StatementId 9) graph))
        check "TABLESAMPLE reservoir(3 ROWS) REPEATABLE(42)" True
        check "" False
    , testCase "DuckDB nested bindings keep releases exposing a fallback or a new generation" do
        let check changes = do
                let sql =
                        [ "CREATE SCHEMA b;"
                        , "CREATE TABLE t(k INT);"
                        , "INSERT INTO t VALUES(1);"
                        , "CREATE TEMP VIEW v AS SELECT k FROM t;"
                        , "CREATE TABLE b.t(k INT);"
                        , "INSERT INTO b.t VALUES(2);"
                        , "CREATE VIEW b.w AS SELECT k FROM v;"
                        ]
                            ++ changes
                            ++ ["SELECT k FROM b.w;"]
                graph <- analyzeParsed DuckDB (BSC.unlines sql)
                let deps = backwardSlice (StatementId (length sql)) graph
                assertBool "release of b.t" (has (StatementId 8) deps)
        check ["ALTER TABLE b.t RENAME TO prior;"]
        check ["DROP TABLE b.t;", "CREATE TABLE b.t(k INT);", "INSERT INTO b.t VALUES(3);"]
        unrelated <-
            analyzeParsed
                DuckDB
                "CREATE TABLE t(k INT); CREATE VIEW v AS SELECT k FROM t; DROP TABLE t; CREATE TABLE t(k INT); SELECT k FROM t;"
        assertBool
            "unused view does not pin a prior generation"
            (not (has (StatementId 3) (backwardSlice (StatementId 5) unrelated)))
    , testCase "DuckDB physical reads follow the scoped source, not the temporary view's initial table" do
        let check source projection output expected = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE SCHEMA b;"
                            , "CREATE TABLE t(k INT,j INT PRIMARY KEY);"
                            , "CREATE TEMP VIEW v AS SELECT " <> projection <> " FROM " <> source <> ";"
                            , "CREATE TABLE b.t(k INT,j INT PRIMARY KEY);"
                            , "INSERT INTO b.t SELECT range,range FROM range(10);"
                            , "CREATE VIEW b.w AS SELECT " <> output <> " FROM v;"
                            , "UPDATE b.t SET j=j+200 WHERE k<3;"
                            , "SELECT " <> output <> " FROM b.w ORDER BY k;"
                            ]
                assertEqual "physical history" expected (has (StatementId 7) (backwardSlice (StatementId 8) graph))
        check "t" "k,rowid AS p" "k,p" True
        check "memory.t" "k,rowid AS p" "k,p" True
        check "t" "k,rowid AS p" "k" False
        check "t l POSITIONAL JOIN (SELECT 1 AS x) r WHERE r.x=1" "l.k" "k" True
    , testCase "DuckDB POSITIONAL JOIN retains physical input writes, not an unrelated table" do
        let check query expected = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE l(k INT,j INT PRIMARY KEY);"
                            , "CREATE TABLE r(k INT,j INT PRIMARY KEY);"
                            , "CREATE TABLE unrelated(k INT);"
                            , "INSERT INTO l SELECT range,range FROM range(10);"
                            , "INSERT INTO r SELECT range,range FROM range(10);"
                            , "UPDATE l SET j=j+200 WHERE k<3;"
                            , "UPDATE r SET j=j+100 WHERE k>5;"
                            , "INSERT INTO unrelated VALUES(1);"
                            , query
                            ]
                let deps = backwardSlice (StatementId 9) graph
                forM_ [6, 7] $ \i -> assertEqual "retains physical writes" expected (has (StatementId i) deps)
                assertBool "scope limited to participants" (not (has (StatementId 8) deps))
        check "SELECT l.k,r.k FROM l POSITIONAL JOIN r;" True
        check "SELECT a.k,b.k FROM (SELECT k FROM l) a POSITIONAL JOIN (SELECT k FROM r) b;" True
        check "WITH a AS (SELECT k FROM l) SELECT a.k,r.k FROM a POSITIONAL JOIN r;" True
        check "SELECT l.k,r.k FROM l CROSS JOIN r;" False
    , testCase "view sources follow relation identities, rewritten names or replacement names" do
        forM_ [DuckDB, SQLite, PostgreSQL, MySQL, MariaDB, ClickHouse] $ \dialect -> do
            let create
                    | dialect == ClickHouse = "CREATE TABLE t(k Int32) ENGINE=Memory;"
                    | otherwise = "CREATE TABLE t(k INT);"
                rename
                    | dialect `elem` [MySQL, MariaDB, ClickHouse] = "RENAME TABLE t TO u;"
                    | otherwise = "ALTER TABLE t RENAME TO u;"
                check followsName changes = do
                    graph <-
                        analyzeParsed dialect $
                            BSC.unlines $
                                [create, "INSERT INTO t VALUES(1);", "CREATE VIEW v AS SELECT k AS y FROM t;"]
                                    ++ changes
                                    ++ ["SELECT y FROM v;"]
                    let deps = backwardSlice (StatementId 7) graph
                    assertBool (show dialect ++ ": preserve name release") (has (StatementId 4) deps)
                    assertEqual
                        (show (dialect, changes))
                        followsName
                        (has (StatementId 6) deps)
                keepsName = dialect /= SQLite && dialect /= PostgreSQL
            check keepsName [rename, create, "INSERT INTO t VALUES(2);"]
            unless (dialect == PostgreSQL) $
                check True ["DROP TABLE t;", create, "INSERT INTO t VALUES(2);"]
            check
                keepsName
                [ "ALTER TABLE t RENAME COLUMN k TO j;"
                , if dialect == ClickHouse
                    then "ALTER TABLE t ADD COLUMN k Int32;"
                    else "ALTER TABLE t ADD COLUMN k INT;"
                , if dialect == ClickHouse
                    then "ALTER TABLE t UPDATE k=42 WHERE 1 SETTINGS mutations_sync=2;"
                    else "UPDATE t SET k=9;"
                ]
    , testCase "a rename exposes only spellings that formerly selected the temporary table" do
        let check dialect source expected = do
                let temp
                        | dialect == MySQL || dialect == MariaDB = "CREATE TEMPORARY TABLE t(k INT);"
                        | otherwise = "CREATE TEMP TABLE t(k INT);"
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT);"
                            , "INSERT INTO t VALUES(1);"
                            , temp
                            , "INSERT INTO t VALUES(2);"
                            , "CREATE TABLE snap AS SELECT k FROM t;"
                            , "ALTER TABLE t RENAME TO u;"
                            , "CREATE TABLE noise(k INT);"
                            , "SELECT snap.k,t.k FROM snap," <> source <> ";"
                            ]
                let deps = backwardSlice (StatementId 8) graph
                assertEqual (show (dialect, source)) expected (has (StatementId 6) deps)
                assertBool "no unrelated DDL" (not (has (StatementId 7) deps))
        forM_ [SQLite, DuckDB, MySQL, MariaDB, PostgreSQL] $ \dialect -> check dialect "t" True
        check DuckDB "main.t" True
        check DuckDB "memory.main.t" False
        check SQLite "main.t" False
        forM_
            [ "CREATE UNIQUE INDEX idx ON t(k);"
            , "CREATE TRIGGER tr AFTER INSERT ON t BEGIN UPDATE t SET k=42; END;"
            ]
            $ \ddl -> do
                graph <-
                    analyzeParsed SQLite $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT); INSERT INTO t VALUES(1);"
                            , "CREATE TEMP TABLE t(k INT); INSERT INTO t VALUES(2);"
                            , "CREATE TABLE snap AS SELECT k FROM t; ALTER TABLE t RENAME TO u;"
                            , ddl
                            , "INSERT OR IGNORE INTO main.t VALUES(1); SELECT snap.k,t.k FROM snap,main.t;"
                            ]
                assertBool (BSC.unpack ddl) (has (StatementId 6) (dependenciesFor (StatementId 7) graph))
    , testCase "a nested writer binds siblings, not an identically named table" do
        let scriptWith table dialect statement =
                analyzeParsed dialect $
                    BSC.unlines
                        [ "CREATE TABLE u(x INT);"
                        , "CREATE TABLE " <> table <> "(x INT);"
                        , "INSERT INTO " <> table <> " VALUES (12);"
                        , "CREATE TABLE src(x INT);"
                        , "INSERT INTO src VALUES (7);"
                        , statement
                        ]
            script = scriptWith "q"
            writer = "i AS (INSERT INTO u SELECT x FROM q RETURNING x)"
            root = StatementId 6
            check dialect sql physical = do
                graph <- script dialect sql
                let label = show (dialect, sql)
                assertEqual label physical (hasStatementRead ["q"] root graph)
                assertEqual label physical (has (StatementId 3) (backwardSlice root graph))
        forM_ [DuckDB, PostgreSQL] \dialect -> do
            let source = "WITH q AS (SELECT x FROM src), " <> writer <> " SELECT * FROM i;"
            check dialect source False
            graph <- script dialect source
            assertBool "keep the sibling's own source" (has (StatementId 5) (backwardSlice root graph))
            check dialect ("WITH " <> writer <> ", q AS (SELECT 7 AS x) SELECT * FROM i;") True
            check dialect "WITH q AS (INSERT INTO u SELECT x FROM q RETURNING x) SELECT * FROM q;" True
            check
                dialect
                ("WITH \"Q\" AS (SELECT 7 AS x), " <> writer <> " SELECT * FROM i;")
                (dialect == PostgreSQL)
            check
                dialect
                "WITH q AS (SELECT 7 AS x), i AS (UPDATE u SET x=q.x FROM q RETURNING u.x) SELECT * FROM i;"
                False
            check
                dialect
                "WITH q AS (SELECT 7 AS x), i AS (DELETE FROM u USING q WHERE q.x=7 RETURNING u.x) SELECT * FROM i;"
                False
            let schema = if dialect == DuckDB then "main" else "public"
            qualifiedGraph <-
                scriptWith
                    (schema <> ".q")
                    dialect
                    ( "WITH q AS (SELECT 7 AS x), i AS (INSERT INTO u SELECT x FROM "
                        <> schema
                        <> ".q RETURNING x) SELECT * FROM i;"
                    )
            assertBool "qualified physical read" (has (StatementId 3) (backwardSlice root qualifiedGraph))
        check PostgreSQL ("WITH RECURSIVE " <> writer <> ", q AS (SELECT 7 AS x) SELECT * FROM i;") False
        forM_ ["DELETE FROM q WHERE x>0", "UPDATE q SET x=x+1"] \verb -> do
            let sql = "WITH q AS (SELECT 7 AS x), i AS (" <> verb <> " RETURNING x) SELECT * FROM i;"
            check PostgreSQL sql True
            rejected <- script DuckDB sql
            assertEqual "no fabricated table write" [] (writesFor root rejected)
            assertEqual
                "CTE is not an updatable base table"
                [UnknownDMLBarrier]
                (map barrierReason (factBarriers (factsFor root rejected)))
    , testCase "whole-row projections retain nonpredicate columns without broadening other sources" $
        mapM_
            ( \(query, readsWholeRow) -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE TEMP TABLE t (a INT, b INT);"
                            , "CREATE TABLE u (a INT, b INT);"
                            , "INSERT INTO t VALUES (1, 0);"
                            , "INSERT INTO u VALUES (1, 0);"
                            , "UPDATE t SET b = 1;"
                            , "UPDATE u SET b = 2;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 7) graph
                assertEqual
                    ("whole-row projection retains updates outside its predicate: " ++ BSC.unpack query)
                    readsWholeRow
                    (has (StatementId 5) deps)
                assertBool
                    "an unrelated or join-key-only source does not contribute its other-column update"
                    (not (has (StatementId 6) deps))
            )
            [ ("(TABLE t) ORDER BY a;", True)
            , ("SELECT * FROM t WHERE a = 1;", True)
            , ("SELECT t.* FROM t JOIN u ON t.a = u.a WHERE t.a = 1;", True)
            , ("SELECT t.a FROM t JOIN u ON t.a = u.a WHERE t.a = 1;", False)
            , ("SELECT q.* FROM pg_temp.t AS q WHERE a = 1;", True)
            ]
    , testCase "SELECT INTO creates a data snapshot only in table-target dialects" $
        mapM_
            ( \dialect -> do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE src (a INT);"
                            , "CREATE TABLE unrelated (a INT);"
                            , "INSERT INTO src VALUES (1);"
                            , "SELECT a INTO copied FROM src;"
                            , "INSERT INTO src VALUES (2);"
                            , "INSERT INTO unrelated VALUES (3);"
                            , "SELECT a FROM copied;"
                            ]
                let deps = backwardSlice (StatementId 7) graph
                assertBool
                    "copied rows retain their source definition and initial data"
                    (all (\sid -> has (StatementId sid) deps) [1, 3, 4])
                assertBool
                    "copied rows do not become a live view or a global fence"
                    (all (\sid -> not (has (StatementId sid) deps)) [2, 5, 6])
            )
            [PostgreSQL]
    , testCase "CTAS NO DATA binds schema while data copies remain isolated snapshots" $
        mapM_
            ( \(suffix, keepsInitialData) -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE src (a INT);"
                            , "INSERT INTO src VALUES (1);"
                            , "CREATE TABLE copied AS SELECT a FROM src" <> suffix <> ";"
                            , "INSERT INTO src VALUES (2);"
                            , "SELECT a FROM copied;"
                            , "INSERT INTO copied VALUES (3);"
                            , "SELECT a FROM copied;"
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertBool
                    "copy retains its own creation and source schema"
                    (has (StatementId 1) deps && has (StatementId 3) deps)
                assertEqual
                    "only populated creation consumes initial source rows"
                    keepsInitialData
                    (has (StatementId 2) deps)
                assertBool
                    "later source rows do not enter the copy"
                    (not (has (StatementId 4) deps))
                let modifiedDeps = backwardSlice (StatementId 7) graph
                assertBool
                    "writing the snapshot retains its own rows without reopening live source data"
                    (has (StatementId 6) modifiedDeps && not (has (StatementId 4) modifiedDeps))
            )
            [("", True), (" WITH NO DATA", False)]
    , testCase "SQLite view bare values depend on an unrequested aggregate extremum" $ do
        let check aggregate expected = do
                graph <-
                    analyzeParsed SQLite $
                        BSC.unlines
                            [ "CREATE TABLE t(a INT, b INT, spare INT);"
                            , "INSERT INTO t VALUES(1,11,0),(2,70,0);"
                            , "UPDATE t SET b=99 WHERE a=1;"
                            , "UPDATE t SET spare=42;"
                            , "CREATE VIEW v AS SELECT a, " <> aggregate <> " AS sort_key FROM t;"
                            , "SELECT a FROM v ORDER BY a;"
                            ]
                let deps = backwardSlice (StatementId 6) graph
                assertEqual (BSC.unpack aggregate) expected (has (StatementId 3) deps)
                assertBool "a truly unrelated column is still removable" (not (has (StatementId 4) deps))
                assertBool "no global barrier is needed" (not (graphHasGlobalBarrier graph))
        check "MAX(b)" True
        check "COALESCE(MIN(b),0)" True
        check "MAX(b,0)" False
        check "MAX(b) OVER ()" False
        check "SUM(b)" False
    , testCase "SQLite view window layouts survive an unrequested window value" $ do
        let check definition expected = do
                graph <-
                    analyzeParsed SQLite $
                        BSC.unlines
                            [ "CREATE TABLE t(a INT, b INT, payload INT);"
                            , "INSERT INTO t VALUES(1,10,0),(2,0,0);"
                            , "UPDATE t SET b=-10 WHERE a=1;"
                            , "UPDATE t SET payload=42;"
                            , definition
                            , "SELECT a FROM v LIMIT 1;"
                            ]
                let deps = backwardSlice (StatementId 6) graph
                assertEqual (BSC.unpack definition) expected (has (StatementId 3) deps)
                assertBool "the unrequested window payload is removable" (not (has (StatementId 4) deps))
                assertBool "no global barrier is needed" (not (graphHasGlobalBarrier graph))
        check "CREATE VIEW v AS SELECT a,SUM(payload) OVER (ORDER BY b,a) r FROM t;" True
        check "CREATE VIEW v AS SELECT a,SUM(payload) OVER (PARTITION BY b) r FROM t;" True
        check "CREATE VIEW v AS SELECT a,SUM(payload) OVER w r FROM t WINDOW w AS (ORDER BY b,a);" True
        check
            "CREATE VIEW v AS SELECT a,SUM(payload) OVER (w ORDER BY a) r FROM t WINDOW w AS (PARTITION BY b);"
            True
        check "CREATE VIEW v AS SELECT a,SUM(payload) OVER () r FROM t;" False
        check
            "CREATE VIEW v AS SELECT a,SUM(payload) OVER (ORDER BY a) r FROM t WINDOW unused AS (ORDER BY b);"
            False
    , testCase "materialized refresh captures source rows at refresh time only" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE src (a INT);"
                    , "CREATE MATERIALIZED VIEW mv AS SELECT a FROM src;"
                    , "INSERT INTO src VALUES (1);"
                    , "REFRESH MATERIALIZED VIEW mv WITH DATA;"
                    , "INSERT INTO src VALUES (2);"
                    , "SELECT a FROM mv;"
                    , "REFRESH MATERIALIZED VIEW mv WITH NO DATA;"
                    , "SELECT a FROM mv;"
                    ]
        let populatedDeps = backwardSlice (StatementId 6) graph
            noDataRefreshDeps = backwardSlice (StatementId 7) graph
            unscannableDeps = backwardSlice (StatementId 8) graph
        assertBool
            "populated refresh retains the refresh-time source write"
            (has (StatementId 3) populatedDeps && has (StatementId 4) populatedDeps)
        assertBool
            "materialized rows do not follow later source writes"
            (not (has (StatementId 5) populatedDeps))
        assertBool
            "the scan retains the transition that made the view unscannable"
            (all (\sid -> has (StatementId sid) unscannableDeps) [1, 2, 7])
        assertBool
            "the NO DATA refresh itself does not read earlier refresh data"
            (all (\sid -> not (has (StatementId sid) noDataRefreshDeps)) [3, 4, 5])
    , testCase "rejecting materialized refresh survives an unrelated result root" $ do
        let materialized = "CREATE MATERIALIZED VIEW v AS SELECT 7 AS k;"
            refresh = "REFRESH MATERIALIZED VIEW v;"
            concurrently = "REFRESH MATERIALIZED VIEW CONCURRENTLY v;"
            noData = "REFRESH MATERIALIZED VIEW v WITH NO DATA;"
            conflicts = "REFRESH MATERIALIZED VIEW CONCURRENTLY v WITH NO DATA;"
            key = "CREATE UNIQUE INDEX v_k ON v(k);"
            check (setup, statement) = do
                graph <- analyzeParsed PostgreSQL (BSC.unlines (setup ++ [statement, "SELECT 42;"]))
                let sid = length setup + 1
                assertBool (show (setup, statement)) (graphHasGlobalBarrier graph)
                assertBool "unrelated result retains the rejecting refresh" $
                    has (StatementId sid) (backwardSlice (StatementId (sid + 1)) graph)
        mapM_
            check
            [ (["CREATE TABLE v(k INT);"], refresh)
            , (["CREATE VIEW v AS SELECT 7 AS k;"], noData)
            , ([materialized, "CREATE TEMP TABLE v(k INT);"], refresh)
            , (["CREATE MATERIALIZED VIEW v AS SELECT 7 AS k WITH NO DATA;", key], concurrently)
            , ([materialized, key, noData], concurrently)
            , ([materialized, key], conflicts)
            , ([], conflicts)
            ]
    , testCase "materialized refresh does not guess validity of external targets" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "INSERT INTO external_view VALUES (7);"
                    , "REFRESH MATERIALIZED VIEW external_view;"
                    , "SELECT 42;"
                    ]
        assertBool "external placeholder is not a proved non-view" (not (graphHasGlobalBarrier graph))
    , testCase "concurrent materialized refresh retains a preceding unique-index release" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE src(k INT);"
                    , "INSERT INTO src VALUES (1);"
                    , "CREATE MATERIALIZED VIEW v AS SELECT k FROM src;"
                    , "CREATE UNIQUE INDEX v_k ON v(k);"
                    , "SELECT k FROM v;"
                    , "DROP INDEX v_k;"
                    , "INSERT INTO src VALUES (7);"
                    , "REFRESH MATERIALIZED VIEW CONCURRENTLY v;"
                    , "SELECT k FROM v;"
                    ]
        let deps = backwardSlice (StatementId 9) graph
        assertBool "missing index rejects refresh" (graphHasGlobalBarrier graph)
        assertBool "later scan retains release and rejected refresh" $
            all (\sid -> has (StatementId sid) deps) [6, 8]
    , testCase "valid concurrent refresh after rollback retains the new snapshot" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE src(k INT);"
                    , "CREATE MATERIALIZED VIEW v AS SELECT k FROM src;"
                    , "CREATE UNIQUE INDEX v_k ON v(k);"
                    , "INSERT INTO src VALUES (7);"
                    , "BEGIN;"
                    , "REFRESH MATERIALIZED VIEW v WITH NO DATA;"
                    , "ROLLBACK;"
                    , "REFRESH MATERIALIZED VIEW CONCURRENTLY v;"
                    , "SELECT k FROM v;"
                    ]
        let deps = backwardSlice (StatementId 9) graph
        assertBool "valid concurrent refresh remains precise" (not (graphHasGlobalBarrier graph))
        assertBool
            "the new source rows and refresh remain"
            (all (\sid -> has (StatementId sid) deps) [4, 8])
        assertBool "rolled-back empty snapshot is not required" (not (has (StatementId 6) deps))
    , testCase "proved view write rejections survive an unrelated result root" $ do
        let check dialect setup statement = do
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [statement, "SELECT 42;"]))
                let sid = length setup + 1
                assertBool (show (dialect, setup, statement)) (graphHasGlobalBarrier graph)
                assertBool "the unrelated result keeps the rejected write" $
                    has (StatementId sid) (backwardSlice (StatementId (sid + 1)) graph)
            writes =
                [ "INSERT INTO v VALUES(8);"
                , "UPDATE v SET k=8;"
                , "DELETE FROM v;"
                , "TRUNCATE TABLE v;"
                , "MERGE INTO v USING (VALUES (7)) AS s(k) ON v.k=s.k WHEN MATCHED THEN UPDATE SET k=8;"
                ]
        mapM_ (check DuckDB ["CREATE VIEW v AS SELECT 7 AS k;"]) writes
        mapM_ (check PostgreSQL ["CREATE MATERIALIZED VIEW v AS SELECT 7 AS k;"]) writes
        check
            PostgreSQL
            ["CREATE TABLE src(k INT);", "CREATE VIEW v AS SELECT k FROM src;"]
            "TRUNCATE TABLE src,v;"
        check
            PostgreSQL
            ["CREATE TABLE src(k INT);", "CREATE VIEW v AS SELECT k FROM src;"]
            "TRUNCATE TABLE v,src;"
        check DuckDB ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"] "TRUNCATE TABLE v;"
    , testCase "view write rejection uses the resolved target, not its spelling" $ do
        let check dialect setup statement root = do
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [statement, root]))
                let sid = length setup + 1
                assertBool (show (dialect, setup, statement)) (not (graphHasGlobalBarrier graph))
                assertBool "a real write dependency is kept" $
                    has (StatementId sid) (backwardSlice (StatementId (sid + 1)) graph)
        check
            PostgreSQL
            ["CREATE TABLE src(k INT);", "INSERT INTO src VALUES(7);", "CREATE VIEW v AS SELECT k FROM src;"]
            "UPDATE v SET k=8;"
            "SELECT k FROM src;"
        check
            DuckDB
            ["CREATE VIEW v AS SELECT 7 AS k;", "CREATE TEMP TABLE v(k INT);"]
            "INSERT INTO v VALUES(8);"
            "SELECT k FROM v;"
        check
            DuckDB
            ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"]
            "INSERT INTO memory.main.v VALUES(8);"
            "SELECT k FROM memory.main.v;"
    , testCase "ambiguous destructive targets preserve possible state across later writes" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE TABLE a.t (x INT);"
                    , "CREATE TABLE b.t (x INT);"
                    , "INSERT INTO a.t VALUES (1);"
                    , "INSERT INTO b.t VALUES (2);"
                    , "SET search_path TO a, b;"
                    , "DROP TABLE t;"
                    , "INSERT INTO b.t VALUES (3);"
                    , "SELECT x FROM b.t;"
                    ]
        let deps = backwardSlice (StatementId 10) graph
        assertBool
            "an unresolved destructive choice cannot erase either candidate or later writes"
            (all (\sid -> has (StatementId sid) deps) [3, 4, 5, 6, 8, 9])
    , testCase "unmodeled dialect DML effects fence hidden target consumers" $
        mapM_
            ( \(dialect, operation) -> do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE src (a INT);"
                            , "CREATE TABLE sink (a INT);"
                            , "INSERT INTO src VALUES (1);"
                            , operation
                            , "SELECT a FROM sink;"
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertBool
                    "hidden effects retain operation and its preceding state"
                    (all (\sid -> has (StatementId sid) deps) [1, 2, 3, 4])
            )
            [ (MySQL, "INSERT INTO src PARTITION (p0) SELECT a FROM sink;")
            ]
    , testCase "SQLite virtual table barrier lowering isolates unrelated virtual tables" $ do
        let sql =
                BSC.unlines
                    [ "CREATE VIRTUAL TABLE vt0 USING fts5(c0);"
                    , "CREATE VIRTUAL TABLE vt1 USING fts4(c0);"
                    , "INSERT INTO vt1(c0) VALUES(0);"
                    , "BEGIN;"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "INSERT INTO vt1(c0) VALUES (0), (0);"
                    , "UPDATE vt0 SET c0 = 0;"
                    , "INSERT INTO vt1(c0) VALUES (0);"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "INSERT INTO vt1(vt1) VALUES('automerge=1');"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "DROP TABLE vt1;"
                    ]
        graph <- analyzeParsed SQLite sql
        -- Statement 1: CREATE VIRTUAL TABLE vt0
        let facts1 = factsFor (StatementId 1) graph
        assertBool "statement 1 defines table vt0" (isJust (tableDefinition ["vt0"] (factOps facts1)))
        assertBool
            "statement 1 scopes barrier to relation vt0 instead of global"
            (any (\b -> barrierScope b == RelationScope (ref ["vt0"])) (factBarriers facts1))
        assertBool
            "statement 1 has no global barrier"
            (not (any (\b -> barrierScope b == GlobalScope) (factBarriers facts1)))

        -- Statement 2: CREATE VIRTUAL TABLE vt1
        let facts2 = factsFor (StatementId 2) graph
        assertBool "statement 2 defines table vt1" (isJust (tableDefinition ["vt1"] (factOps facts2)))
        assertBool
            "statement 2 scopes barrier to relation vt1 instead of global"
            (any (\b -> barrierScope b == RelationScope (ref ["vt1"])) (factBarriers facts2))

        -- Slicing Statement 12 (DROP TABLE vt1) should retain vt1 operations and exclude vt0 (statements 1 and 7)
        let deps12 = backwardSlice (StatementId 12) graph
        assertBool "vt1 drop reaches vt1 creation" (has (StatementId 2) deps12)
        assertBool "vt1 drop reaches vt1 initial insert" (has (StatementId 3) deps12)
        assertBool
            "vt1 drop does not depend on unrelated vt0 virtual table creation"
            (not (has (StatementId 1) deps12))
        assertBool "vt1 drop does not depend on unrelated vt0 update" (not (has (StatementId 7) deps12))

        -- Slicing Statement 7 (UPDATE vt0) should reach vt0 creation and not reach vt1 operations
        let deps7 = backwardSlice (StatementId 7) graph
        assertBool "vt0 update reaches vt0 creation" (has (StatementId 1) deps7)
        assertBool "vt0 update does not depend on vt1 creation" (not (has (StatementId 2) deps7))
        assertBool "vt0 update does not depend on vt1 initial write" (not (has (StatementId 3) deps7))
        assertBool "vt0 update does not depend on preceding vt1 update" (not (has (StatementId 5) deps7))
        assertBool "vt0 update does not depend on preceding vt1 insert" (not (has (StatementId 6) deps7))
        assertBool
            "vt0 update does not depend on any vt1 operations"
            (not (any (\s -> has (StatementId s) deps7) [2, 3, 5, 6, 8, 9, 10, 11, 12]))
    , testCase "plain view definitions bind schema while later reads follow data" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT);"
                    , "INSERT INTO t VALUES (1);"
                    , "CREATE VIEW v AS SELECT a FROM t;"
                    , "SELECT a FROM v;"
                    , "CREATE MATERIALIZED VIEW mv AS SELECT a FROM t;"
                    , "CREATE TABLE copy AS SELECT a FROM t;"
                    ]
        graph <- analyze PostgreSQL sql
        let viewDefinitionDeps = dependenciesFor (StatementId 3) graph
            viewReadDeps = dependenciesFor (StatementId 4) graph
            materializedDeps = dependenciesFor (StatementId 5) graph
            tableCopyDeps = dependenciesFor (StatementId 6) graph
        assertBool
            "the view definition depends on the table definition"
            (has (StatementId 1) viewDefinitionDeps)
        assertBool
            "the view definition does not depend on earlier row data"
            (not (has (StatementId 2) viewDefinitionDeps))
        assertBool
            "reading the view depends on the view definition"
            (has (StatementId 3) viewReadDeps)
        assertBool
            "reading the view follows its source data"
            (has (StatementId 2) viewReadDeps)
        assertBool
            "a materialized view definition reads source data"
            (has (StatementId 2) materializedDeps)
        assertBool
            "CREATE TABLE AS reads source data"
            (has (StatementId 2) tableCopyDeps)
        assertEqual
            "CREATE TABLE AS derives columns from the projection"
            ["a"]
            (definedColumns ["copy"] (opsFor (StatementId 6) graph))
    , testCase "sequence reads depend on the sequence definition" $ do
        let postgresSql =
                BSC.unlines
                    [ "CREATE SEQUENCE s;"
                    , "SELECT nextval('s');"
                    ]
        postgresGraph <- analyze PostgreSQL postgresSql
        assertBool
            "nextval depends on the sequence definition"
            (has (StatementId 1) (dependenciesFor (StatementId 2) postgresGraph))
    , testCase "constraint-coupled columns share write dependencies" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT, b INT, c INT, PRIMARY KEY (a, b));"
                    , "INSERT INTO t VALUES (1, 2, 3);"
                    , "UPDATE t SET a = 4;"
                    , "SELECT b FROM t;"
                    , "SELECT c FROM t;"
                    ]
        graph <- analyze PostgreSQL sql
        assertBool
            "a read of another primary-key column depends on the update"
            (has (StatementId 3) (dependenciesFor (StatementId 4) graph))
        assertBool
            "a read of an unrelated column does not depend on the update"
            (not (has (StatementId 3) (dependenciesFor (StatementId 5) graph)))
    , testCase "sqlite abs projections keep reads without a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT abs(a) FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the pure-builtin projection depends on its table definition"
            (has (StatementId 2) deps)
        assertBool
            "no global fence chains the unrelated table"
            (not (has (StatementId 1) deps))
        assertEqual
            "argument reads survive the lifted fence"
            ["a"]
            [identText column | readFact <- readsFor (StatementId 3) graph, column <- readColumns readFact]
    , testCase "unknown function calls still fence with a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT frobnicate(a) FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the unknown call still chains every prior statement"
            (has (StatementId 1) deps && has (StatementId 2) deps)
    , testCase "coalesce group projections keep reads without a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT a, coalesce(b, 0) FROM t GROUP BY a;"
                    ]
        graph <- analyze PostgreSQL sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the builtin projection depends on its table definition"
            (has (StatementId 2) deps)
        assertBool
            "no global fence chains the unrelated table"
            (not (has (StatementId 1) deps))
        assertEqual
            "grouping and argument reads survive the lifted fence"
            ["a", "b"]
            [identText column | readFact <- readsFor (StatementId 3) graph, column <- readColumns readFact]
    , testCase "filtered aggregate projections keep reads without a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT sum(a) FILTER (WHERE b > 0) FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the filtered projection depends on its table definition"
            (has (StatementId 2) deps)
        assertBool
            "no global fence chains the unrelated table"
            (not (has (StatementId 1) deps))
        assertEqual
            "argument and condition reads survive the lifted fence"
            ["a", "b"]
            [identText column | readFact <- readsFor (StatementId 3) graph, column <- readColumns readFact]
    , testCase "scalar FILTER still fences with a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT abs(a) FILTER (WHERE b > 0) FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the scalar FILTER still chains every prior statement"
            (has (StatementId 1) deps && has (StatementId 2) deps)
    , testCase "keyword COALESCE keeps reads without a global barrier" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (id INT);"
                    , "CREATE TABLE t (a INT, b INT);"
                    , "SELECT COALESCE(a, b) FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 3) graph
        assertBool
            "the builtin projection depends on its table definition"
            (has (StatementId 2) deps)
        assertBool
            "no global fence chains the unrelated table"
            (not (has (StatementId 1) deps))
        assertEqual
            "argument reads survive the lifted fence"
            ["a", "b"]
            [identText column | readFact <- readsFor (StatementId 3) graph, column <- readColumns readFact]
    , testCase "mysql index prefixes carry no routine fence and keep the index" $ do
        let sql =
                BSC.unlines
                    ["CREATE TEMPORARY TABLE t1 (i INT, b BLOB, PRIMARY KEY pk (i), INDEX sk (b(1)));"]
        graph <- analyze MySQL sql
        assertBool
            "the index prefix carries no routine fence"
            (null (factBarriers (factsFor (StatementId 1) graph)))
        let constraints =
                maybe [] tableConstraints (tableDefinition ["t1"] (opsFor (StatementId 1) graph))
        assertBool
            "the index definition survives the lifted fence"
            (any (isNamedIndex "sk") constraints)
    , testCase "mysql user variable expressions chain without polluting table reads or unrelated tables" $ do
        let sql =
                BSC.unlines
                    [ "SET @f = _utf32 'a';"
                    , "CREATE TABLE unrelated (x INT);"
                    , "CREATE TABLE t1 (a INT);"
                    , "SELECT 1 FROM t1 WHERE @f<>'3761-03-28' XOR (@f:='5570-12-30') > a;"
                    ]
        graph <- analyze MySQL sql
        let queryDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "user variable reader depends on SET @f and table definition"
            (has (StatementId 1) queryDeps && has (StatementId 3) queryDeps)
        assertBool
            "user variable fence does not chain unrelated tables"
            (not (has (StatementId 2) queryDeps))
        assertEqual
            "user variable is excluded from table column reads"
            ["a"]
            [identText column | readFact <- readsFor (StatementId 4) graph, column <- readColumns readFact]
    , testCase "postgresql bare ANALYZE carries a global fence" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT);"
                    , "ANALYZE;"
                    , "SELECT a FROM t;"
                    ]
        graph <- analyze PostgreSQL sql
        let analyzeDeps = dependenciesFor (StatementId 2) graph
            readDeps = dependenciesFor (StatementId 3) graph
            barriers = factBarriers (factsFor (StatementId 2) graph)
        assertBool
            "bare ANALYZE emits GlobalScope barrier"
            (any (\b -> barrierScope b == GlobalScope) barriers)
        assertBool
            "global barrier fences preceding and following statements"
            (has (StatementId 1) analyzeDeps && has (StatementId 2) readDeps)
    , testCase "mysql SET user variable subquery retains referenced table without unrelated fence" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unrelated (x INT);"
                    , "CREATE TABLE t (a INT);"
                    , "INSERT INTO t VALUES (1);"
                    , "SET @x = (SELECT a FROM t);"
                    , "SELECT @x;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 4) graph
            readDeps = dependenciesFor (StatementId 5) graph
        assertBool
            "SET @x = (SELECT a FROM t) depends on t DDL and DML"
            (has (StatementId 2) setDeps && has (StatementId 3) setDeps)
        assertBool
            "SET @x = (SELECT a FROM t) does not depend on unrelated table"
            (not (has (StatementId 1) setDeps))
        assertBool
            "SELECT @x depends on SET @x"
            (has (StatementId 4) readDeps)
    ]
