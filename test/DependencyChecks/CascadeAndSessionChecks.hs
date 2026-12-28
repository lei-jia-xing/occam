module DependencyChecks.CascadeAndSessionChecks (checks) where

import Control.Monad (forM_)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import DependencyChecks.Support (
    analyze,
    analyzeParsed,
    analyzeWith,
    dependenciesFor,
    factsFor,
    has,
 )
import Occam.Core (
    BarrierScope (..),
    DataWrite (..),
    DeleteScope (..),
    Ident (..),
    NameRef (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    StatementId (..),
    TxEffect (TxSetConstraints),
    UpdateScope (..),
    WriteKind (..),
    nameText,
 )
import Occam.Dependency (cascadeWrites, graphBarrierActions, graphHasGlobalBarrier)
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    ServerConfig (..),
    StatementUnit (unitParseError),
    defaultParseOptions,
    parseSQL,
 )
import Occam.Slicer (backwardSliceFast)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

checks :: [TestTree]
checks =
    [ testCase "cascading foreign keys propagate delete writes to child tables" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (id INT, p_id INT REFERENCES parent(id) ON DELETE CASCADE);"
                    , "CREATE TABLE unrelated (x INT);"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT id FROM child;"
                    , "SELECT x FROM unrelated;"
                    ]
        graph <- analyze PostgreSQL sql
        let childQueryDeps = dependenciesFor (StatementId 5) graph
            unrelatedQueryDeps = dependenciesFor (StatementId 6) graph
        assertBool "Child query depends on parent deletion via cascade" (has (StatementId 4) childQueryDeps)
        assertBool "Child query depends on child definition" (has (StatementId 2) childQueryDeps)
        assertBool
            "Unrelated query does not depend on parent deletion"
            (not (has (StatementId 4) unrelatedQueryDeps))
        assertBool "Unrelated query depends on unrelated table" (has (StatementId 3) unrelatedQueryDeps)
    , testCase "multi-level cascading foreign keys propagate to grandchildren" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE grand_parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE parent (id INT PRIMARY KEY, gp_id INT REFERENCES grand_parent(id) ON DELETE CASCADE);"
                    , "CREATE TABLE child (id INT, p_id INT REFERENCES parent(id) ON DELETE CASCADE);"
                    , "DELETE FROM grand_parent WHERE id = 10;"
                    , "SELECT id FROM child;"
                    ]
        graph <- analyze PostgreSQL sql
        let childQueryDeps = dependenciesFor (StatementId 5) graph
        assertBool
            "Child query depends on grand_parent deletion via transitive cascade"
            (has (StatementId 4) childQueryDeps)
        assertBool "Child query depends on child definition" (has (StatementId 3) childQueryDeps)
    , testCase "non-cascading foreign keys do not propagate writes to child tables" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (id INT, p_id INT REFERENCES parent(id));"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT id FROM child;"
                    ]
        graph <- analyze PostgreSQL sql
        let childQueryDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "Child query does not depend on parent deletion without cascade"
            (not (has (StatementId 3) childQueryDeps))
        assertBool "Child query depends on child definition" (has (StatementId 2) childQueryDeps)
    , testCase "DROP COLUMN CASCADE preserves name-based views across column replacement" $ do
        let check dialect = do
                graph <-
                    analyze dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT, j INT);"
                            , "INSERT INTO t VALUES(1, 2);"
                            , "CREATE VIEW v AS SELECT k FROM t;"
                            , "CREATE VIEW w AS SELECT k FROM v;"
                            , "ALTER TABLE t DROP COLUMN k CASCADE;"
                            , "ALTER TABLE t ADD COLUMN k INT DEFAULT 91;"
                            , "UPDATE t SET k=96;"
                            , "UPDATE t SET j=17;"
                            , "SELECT k FROM w;"
                            ]
                let kept = backwardSliceFast 9 graph
                assertBool
                    (show (dialect, kept))
                    (all (`IntSet.member` kept) [1 .. 7] && IntSet.notMember 8 kept)
        mapM_ check [DuckDB, MySQL, MariaDB]
    , testCase "row-only reads respect SQLite boolean column bindings" $ do
        let check query = do
                let sql =
                        [ "CREATE TABLE t(true INT, j INT);"
                        , "INSERT INTO t VALUES(1, 2);"
                        , "UPDATE t SET true=NULL;"
                        , "UPDATE t SET j=3;"
                        ]
                            ++ query
                graph <- analyze SQLite (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertBool (show (query, kept)) (IntSet.member 3 kept && IntSet.notMember 4 kept)
        mapM_
            check
            [ ["SELECT COUNT(true) FROM t;"]
            , ["SELECT true FROM t LIMIT 1;"]
            , ["CREATE VIEW v AS SELECT COUNT(true) AS n FROM t;", "SELECT n FROM v;"]
            ]
    , testCase "DROP COLUMN CASCADE distinguishes row counts from column reads" $ do
        let check projection survives = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT, j INT);"
                            , "INSERT INTO t VALUES(1, 2);"
                            , "CREATE VIEW v AS SELECT " <> projection <> " FROM t;"
                            , "CREATE VIEW w AS SELECT * FROM v;"
                            , "ALTER TABLE t DROP COLUMN k CASCADE;"
                            , "SELECT * FROM w;"
                            ]
                let kept = backwardSliceFast 6 graph
                assertEqual (show (projection, kept)) survives (IntSet.member 3 kept)
                assertEqual "parent view and source rows" survives (all (`IntSet.member` kept) [2, 4])
        mapM_
            (uncurry check)
            [ ("COUNT(*)", True)
            , ("COUNT(*) AS n", True)
            , ("(pg_catalog.count(*))", True)
            , ("COUNT(k)", False)
            , ("*", False)
            ]
    , testCase "DROP COLUMN CASCADE drops views that read the column" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT, b INT);"
                    , "CREATE VIEW v AS SELECT a FROM t;"
                    , "ALTER TABLE t DROP COLUMN a CASCADE;"
                    , "SELECT * FROM v;"
                    ]
        graph <- analyze PostgreSQL sql
        assertBool
            "the dependent view is dropped with the column"
            (not (has (StatementId 2) (dependenciesFor (StatementId 4) graph)))
    , testCase
        "transitive view column lineage distinguishes referenced from unreferenced base table columns on UPDATE"
        $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t (a INT, b INT);"
                        , "CREATE VIEW v1 AS SELECT a, b FROM t;"
                        , "CREATE VIEW v2 AS SELECT a FROM v1;"
                        , "UPDATE t SET b = 1;"
                        , "UPDATE t SET a = 1;"
                        , "SELECT a FROM v2;"
                        ]
            graph <- analyze PostgreSQL sql
            let v2QueryDeps = dependenciesFor (StatementId 6) graph
            assertBool
                "query on v2.a does not depend on UPDATE to unused column b"
                (not (has (StatementId 4) v2QueryDeps))
            assertBool "query on v2.a depends on UPDATE to used column a" (has (StatementId 5) v2QueryDeps)
    , testCase
        "transitive view column lineage prevents false dependency on DROP COLUMN of unreferenced column"
        $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t (a INT, b INT, c INT);"
                        , "CREATE VIEW v1 AS SELECT a, b FROM t;"
                        , "CREATE VIEW v2 AS SELECT a FROM v1;"
                        , "ALTER TABLE t DROP COLUMN c CASCADE;"
                        , "SELECT * FROM v2;"
                        ]
            graph <- analyze PostgreSQL sql
            let alterDeps = dependenciesFor (StatementId 4) graph
                v2QueryDeps = dependenciesFor (StatementId 5) graph
            assertBool "DROP COLUMN c does not depend on v1 definition" (not (has (StatementId 2) alterDeps))
            assertBool "DROP COLUMN c does not depend on v2 definition" (not (has (StatementId 3) alterDeps))
            assertBool "unaffected view v2 is not dropped by CASCADE" (has (StatementId 3) v2QueryDeps)
    , testCase "transitive column aliasing across views correctly tracks source column" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT, b INT);"
                    , "CREATE VIEW v1 AS SELECT a AS x, b AS y FROM t;"
                    , "CREATE VIEW v2 AS SELECT x AS z FROM v1;"
                    , "UPDATE t SET b = 10;"
                    , "UPDATE t SET a = 20;"
                    , "SELECT z FROM v2;"
                    ]
        graph <- analyze PostgreSQL sql
        let v2QueryDeps = dependenciesFor (StatementId 6) graph
        assertBool
            "query on aliased column z does not depend on UPDATE to unaliased unused column b"
            (not (has (StatementId 4) v2QueryDeps))
        assertBool
            "query on aliased column z depends on UPDATE to underlying column a"
            (has (StatementId 5) v2QueryDeps)
    , testCase "view condition column in WHERE clause creates dependency on filtered column" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT, b INT, c INT);"
                    , "CREATE VIEW v1 AS SELECT a FROM t WHERE b > 0;"
                    , "CREATE VIEW v2 AS SELECT a FROM v1;"
                    , "UPDATE t SET c = 10;"
                    , "UPDATE t SET b = 20;"
                    , "SELECT a FROM v2;"
                    ]
        graph <- analyze PostgreSQL sql
        let v2QueryDeps = dependenciesFor (StatementId 6) graph
        assertBool
            "query on v2 does not depend on unrelated column c"
            (not (has (StatementId 4) v2QueryDeps))
        assertBool
            "query on v2 depends on condition column b in intermediate view"
            (has (StatementId 5) v2QueryDeps)
    , testCase "view with unexpanded SELECT * falls back to conservative dependencies" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (a INT, b INT);"
                    , "CREATE VIEW v1 AS SELECT * FROM t;"
                    , "CREATE VIEW v2 AS SELECT a FROM v1;"
                    , "UPDATE t SET b = 10;"
                    , "SELECT a FROM v2;"
                    ]
        graph <- analyze PostgreSQL sql
        let v2QueryDeps = dependenciesFor (StatementId 5) graph
        assertBool
            "query through SELECT * view conservatively depends on column b update"
            (has (StatementId 4) v2QueryDeps)
    , testCase "multi-table join in view isolates column updates by table source" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t1 (id INT, a INT, b INT);"
                    , "CREATE TABLE t2 (id INT, c INT, d INT);"
                    , "CREATE VIEW v1 AS SELECT t1.a AS col_a, t2.c AS col_c FROM t1 JOIN t2 ON t1.id = t2.id;"
                    , "CREATE VIEW v2 AS SELECT col_a FROM v1;"
                    , "UPDATE t2 SET d = 1;"
                    , "UPDATE t1 SET b = 1;"
                    , "UPDATE t2 SET id = 1;"
                    , "UPDATE t1 SET a = 1;"
                    , "SELECT col_a FROM v2;"
                    ]
        graph <- analyze PostgreSQL sql
        let v2QueryDeps = dependenciesFor (StatementId 9) graph
        assertBool "v2 does not depend on t2.d update" (not (has (StatementId 5) v2QueryDeps))
        assertBool "v2 does not depend on t1.b update" (not (has (StatementId 6) v2QueryDeps))
        assertBool "v2 depends on join condition column t2.id update" (has (StatementId 7) v2QueryDeps)
        assertBool "v2 depends on projected column t1.a update" (has (StatementId 8) v2QueryDeps)
    , testCase "PostgreSQL restrictive column changes retain releases of bound views" $ do
        let check expr alteration required = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT, j INT);"
                            , "INSERT INTO t VALUES(1, 2);"
                            , "CREATE VIEW v AS SELECT " <> expr <> " AS x FROM t;"
                            , "CREATE TABLE history AS SELECT x FROM v;"
                            , "DROP VIEW v;"
                            , "ALTER TABLE t " <> alteration <> ";"
                            , "SELECT history.x, t.j FROM history, t;"
                            ]
                let kept = backwardSliceFast 7 graph
                assertEqual (show (expr, alteration, kept)) required (IntSet.member 5 kept)
        check "k" "DROP COLUMN k" True
        check "k" "ALTER COLUMN k TYPE BIGINT" True
        check "k" "DROP COLUMN k CASCADE" False
        check "j" "DROP COLUMN k" False
        check "COUNT(*)" "ALTER COLUMN k TYPE BIGINT" False
    , testCase "PostgreSQL column changes keep replacements that release old view inputs" $ do
        let check old new steps alteration required = do
                let sql =
                        [ "CREATE TABLE t(k INT, j INT);"
                        , "CREATE TABLE u(k INT);"
                        , "INSERT INTO t VALUES(1, 2);"
                        , "CREATE VIEW v AS SELECT " <> old <> ";"
                        , "CREATE TABLE history AS SELECT x FROM v;"
                        , "CREATE OR REPLACE VIEW v AS SELECT " <> new <> ";"
                        ]
                            ++ steps
                            ++ ["ALTER TABLE t " <> alteration <> ";", "SELECT history.x, t.j FROM history, t;"]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertEqual (show (old, new, steps, alteration, kept)) required (IntSet.member 6 kept)
        check "k AS x FROM t" "j AS x FROM t" [] "DROP COLUMN k" True
        check "k AS x FROM t" "k AS x FROM u" [] "ALTER COLUMN k TYPE BIGINT" True
        check "k AS x FROM t" "j AS x FROM t" ["ALTER TABLE t RENAME COLUMN k TO z;"] "DROP COLUMN z" True
        check "j AS x FROM t" "k AS x FROM u" [] "ALTER COLUMN k TYPE BIGINT" False
        -- CASCADE releases a non-updatable view without needing its replacement.
        check "min(k) AS x FROM t" "min(j) AS x FROM t" [] "DROP COLUMN k CASCADE" False
        -- Replacing an automatically updatable view retains a possible prior
        -- INSERT route; dropping k can remove the old view but not the new one.
        check "k AS x FROM t" "j AS x FROM t" [] "DROP COLUMN k CASCADE" True
    , testCase "relation name reuse keeps the drop after replacing a copied definition" $ do
        let check dialect kind snapshot expected = do
                let sql =
                        BSC.unlines
                            [ "CREATE " <> kind <> " v AS SELECT 1 AS x;"
                            , snapshot
                            , "CREATE OR REPLACE " <> kind <> " v AS SELECT 2 AS x;"
                            , "CREATE OR REPLACE " <> kind <> " v AS SELECT 3 AS x;"
                            , "DROP " <> kind <> " v;"
                            , "CREATE " <> kind <> " v AS SELECT 17 AS x;"
                            , "SELECT history.x, v.x FROM history, v;"
                            ]
                graph <- analyze dialect sql
                let kept = backwardSliceFast 7 graph
                assertEqual (show (dialect, kind, snapshot, kept)) expected (IntSet.member 5 kept)
        mapM_
            ( \(dialect, kind) -> do
                check dialect kind "CREATE TABLE history AS SELECT x FROM v;" True
                check dialect kind "CREATE TABLE history AS SELECT 1 AS x;" False
            )
            [(PostgreSQL, "VIEW"), (DuckDB, "VIEW"), (DuckDB, "TABLE")]
    , testCase "PostgreSQL retains type releases from view casts before reusing a type name" $ do
        let check def cast release dropType reuse out = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ def
                            , "CREATE VIEW v AS SELECT " <> cast <> " AS x;"
                            , "CREATE TABLE history AS SELECT x FROM v;"
                            , release
                            , dropType
                            , reuse
                            , "SELECT history.x, " <> out <> " FROM history;"
                            ]
                assertBool (show (def, release)) (IntSet.member 4 (backwardSliceFast 7 graph))
                assertBool "known release does not fence the later drop" (not (graphHasGlobalBarrier graph))
        check
            "CREATE TYPE e AS ENUM ('a', 'b');"
            "('a'::e)::TEXT"
            "CREATE OR REPLACE VIEW v AS SELECT 'b'::TEXT AS x;"
            "DROP TYPE e;"
            "CREATE TYPE e AS ENUM ('b', 'a');"
            "'a'::e < 'b'::e"
        check
            "CREATE DOMAIN e AS INT CHECK (VALUE > 0);"
            "(42::e)::INT"
            "DROP VIEW v;"
            "DROP DOMAIN e;"
            "CREATE DOMAIN e AS INT CHECK (VALUE > 3);"
            "70::e"
    , testCase "PostgreSQL view row-type casts keep a row owner release" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE e(k INT);"
                    , "CREATE VIEW v AS SELECT (ROW(42)::e).k AS x;"
                    , "CREATE TABLE history AS SELECT x FROM v;"
                    , "CREATE OR REPLACE VIEW v AS SELECT 17 AS x;"
                    , "DROP TABLE e CASCADE;"
                    , "CREATE TABLE e(k INT);"
                    , "SELECT history.x, e.k FROM history, e;"
                    ]
        assertBool "the older history can keep the first e" (IntSet.member 5 (backwardSliceFast 7 graph))
        assertBool "known replacement clears possible row-type binding" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL possible view cast bindings fence only matching drops" $ do
        let check name expected = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE e AS ENUM ('a');"
                            , "CREATE TYPE unrelated AS ENUM ('b');"
                            , "CREATE VIEW v AS SELECT ('a'::e)::TEXT AS x;"
                            , "DROP TYPE " <> name <> " CASCADE;"
                            , "SELECT 42;"
                            ]
                assertEqual "only a matching cast candidate may fence" expected (graphHasGlobalBarrier graph)
        check "e" True
        check "unrelated" False
    , testCase "PostgreSQL parent reads keep a child drop when a snapshot retains the child" $ do
        let check parent child = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ parent
                            , child
                            , "INSERT INTO c VALUES(7);"
                            , "CREATE TABLE history AS SELECT k FROM p;"
                            , "DROP TABLE c;"
                            , "SELECT history.k, (SELECT COUNT(*) FROM p) AS n FROM history;"
                            ]
                assertBool (show child) (IntSet.member 5 (backwardSliceFast 6 graph))
        check "CREATE TABLE p(k INT);" "CREATE TABLE c() INHERITS (p);"
        check
            "CREATE TABLE p(k INT) PARTITION BY RANGE(k);"
            "CREATE TABLE c PARTITION OF p FOR VALUES FROM (0) TO (100);"
    , testCase "PostgreSQL hierarchy links do not rebind to a same-named parent after SET search_path" $ do
        let check parentKind childSQL = do
                let prefix =
                        [ "CREATE SCHEMA s;"
                        , "CREATE SCHEMA alt;"
                        , "CREATE TABLE s.p(k INT)" <> parentKind <> ";"
                        , "CREATE TABLE alt.p(k INT)" <> parentKind <> ";"
                        , "SET search_path TO s,alt,pg_catalog;"
                        ]
                            ++ childSQL
                    write = length prefix + 1
                    analyzeReader schema = do
                        let sql =
                                prefix
                                    ++ [ "INSERT INTO s.c VALUES(7);"
                                       , "SET search_path TO alt,s,pg_catalog;"
                                       , "SELECT COUNT(*) FROM " <> schema <> ".p;"
                                       ]
                        backwardSliceFast (length sql) <$> analyze PostgreSQL (BSC.unlines sql)
                owned <- analyzeReader "s"
                other <- analyzeReader "alt"
                assertBool (show childSQL) (IntSet.member write owned)
                assertBool
                    "the alternate same-named parent did not acquire the child"
                    (not (IntSet.member write other))
        check "" ["CREATE TABLE s.c() INHERITS (p);"]
        check "" ["CREATE TABLE s.c(k INT);", "ALTER TABLE s.c INHERIT p;"]
        check " PARTITION BY RANGE(k)" ["CREATE TABLE s.c PARTITION OF p FOR VALUES FROM (0) TO (100);"]
        check
            " PARTITION BY RANGE(k)"
            ["CREATE TABLE s.c(k INT);", "ALTER TABLE p ATTACH PARTITION s.c FOR VALUES FROM (0) TO (100);"]
    , testCase "PostgreSQL parent drops release the names of removed descendants" $ do
        let check parent child dropParent = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ parent
                            , child
                            , "INSERT INTO c VALUES(7);"
                            , "CREATE TABLE history AS SELECT k FROM p;"
                            , dropParent
                            , "CREATE TABLE c(k INT);"
                            , "INSERT INTO c VALUES(17);"
                            , "SELECT history.k, c.k AS current FROM history, c;"
                            ]
                assertBool (show (child, dropParent)) (IntSet.member 5 (backwardSliceFast 8 graph))
                assertBool "owned or cascaded removal is modeled" (not (graphHasGlobalBarrier graph))
        check
            "CREATE TABLE p(k INT) PARTITION BY RANGE(k);"
            "CREATE TABLE c PARTITION OF p FOR VALUES FROM (0) TO (100);"
            "DROP TABLE p;"
        check
            "CREATE TABLE p(k INT) PARTITION BY RANGE(k);"
            "CREATE TABLE c PARTITION OF p FOR VALUES FROM (0) TO (100);"
            "DROP TABLE p CASCADE;"
        check "CREATE TABLE p(k INT);" "CREATE TABLE c() INHERITS (p);" "DROP TABLE p CASCADE;"
    , testCase "PostgreSQL cascading child removal releases a copied index name" $ do
        let check snapshot expected = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT) PARTITION BY RANGE(k);"
                            , "CREATE TABLE c PARTITION OF p FOR VALUES FROM (0) TO (100);"
                            , "CREATE UNIQUE INDEX ix ON c(k);"
                            , "INSERT INTO c VALUES (7);"
                            , snapshot
                            , "DROP TABLE p;"
                            , "CREATE TABLE d(k INT);"
                            , "CREATE UNIQUE INDEX ix ON d(k);"
                            , "SELECT h.k,d.k FROM h,d;"
                            ]
                assertEqual (show snapshot) expected (IntSet.member 6 (backwardSliceFast 9 graph))
        check "CREATE TABLE h AS SELECT k FROM c;" True
        check "CREATE TABLE h AS SELECT 7 AS k;" False
    , testCase "PostgreSQL blocked parent drops preserve their dependency error" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT) PARTITION BY RANGE(k);"
                    , "CREATE TABLE c PARTITION OF p FOR VALUES FROM (0) TO (100);"
                    , "CREATE VIEW v AS SELECT k FROM c;"
                    , "DROP TABLE p;"
                    , "SELECT 42;"
                    ]
        assertBool "a view on an owned partition blocks the parent drop" (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL untracked hierarchy parents stay conservative" $ do
        let check statements = do
                graph <- analyze PostgreSQL (BSC.unlines (statements ++ ["SELECT 42;"]))
                assertBool (show statements) (graphHasGlobalBarrier graph)
        check ["CREATE TABLE c() INHERITS (external.p);"]
        check ["CREATE TABLE c(k INT);", "ALTER TABLE c INHERIT external.p;"]
        check ["CREATE TABLE c PARTITION OF external.p FOR VALUES FROM (0) TO (100);"]
        check
            [ "CREATE TABLE c(k INT);"
            , "ALTER TABLE external.p ATTACH PARTITION c FOR VALUES FROM (0) TO (100);"
            ]
    , testCase "PostgreSQL keeps atomic multi-table hierarchy drops conservative" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT);"
                    , "CREATE TABLE c() INHERITS (p);"
                    , "DROP TABLE p, c;"
                    , "SELECT 42;"
                    ]
        assertBool "sequential restriction checks cannot decide this drop" (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL restrictive relation drops retain bound-view releases" $ do
        let check stmt postdrop needsRelease = do
                let sql =
                        [ "CREATE TABLE t(k INT);"
                        , "CREATE TABLE u(k INT);"
                        , "CREATE SCHEMA vspace;"
                        , "CREATE VIEW vspace.v AS SELECT COUNT(*) AS n FROM t;"
                        , "CREATE TABLE history AS SELECT n FROM vspace.v;"
                        , stmt
                        , postdrop
                        , "CREATE TABLE t(k INT);"
                        , "SELECT history.n, t.k FROM history, t;"
                        ]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertEqual (show (stmt, postdrop, kept)) needsRelease (IntSet.member 6 kept)
        check "CREATE OR REPLACE VIEW vspace.v AS SELECT COUNT(*) AS n FROM u;" "DROP TABLE t;" True
        check "DROP SCHEMA vspace CASCADE;" "DROP TABLE t;" True
        check
            "CREATE OR REPLACE VIEW vspace.v AS SELECT COUNT(*) AS n FROM u;"
            "DROP TABLE t CASCADE;"
            False
    , testCase "PostgreSQL replacing a view retains prior releases of its dependents" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE t(k INT, j INT);"
                    , "CREATE VIEW v AS SELECT k FROM t;"
                    , "CREATE VIEW w AS SELECT k FROM v;"
                    , "CREATE TABLE old_data AS SELECT k FROM w;"
                    , "DROP VIEW w;"
                    , "CREATE OR REPLACE VIEW v AS SELECT j AS k FROM t;"
                    , "CREATE TABLE new_data AS SELECT k FROM v;"
                    , "DROP VIEW v;"
                    , "CREATE VIEW v AS SELECT 17 AS k;"
                    , "SELECT old_data.k, new_data.k, v.k FROM old_data, new_data, v;"
                    ]
        let kept = backwardSliceFast 10 graph
        assertBool "replacement keeps the old view's dependency releases" (IntSet.member 5 kept)
    , testCase "PostgreSQL records a bound view release from a schema cascade" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE t(k INT, j INT);"
                    , "CREATE SCHEMA s;"
                    , "CREATE VIEW s.v AS SELECT k FROM t;"
                    , "CREATE TABLE history AS SELECT k FROM s.v;"
                    , "DROP SCHEMA s CASCADE;"
                    , "ALTER TABLE t DROP COLUMN k;"
                    , "SELECT history.k, t.j FROM history, t;"
                    ]
        assertBool "the old view would block the column drop" (IntSet.member 5 (backwardSliceFast 7 graph))
    , testCase "PostgreSQL records a view release from another table's column cascade" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(a INT, b INT);"
                    , "CREATE TABLE t(k INT, j INT);"
                    , "CREATE VIEW v AS SELECT p.a + t.k AS x FROM p, t;"
                    , "CREATE TABLE history AS SELECT x FROM v;"
                    , "ALTER TABLE p DROP COLUMN a CASCADE;"
                    , "ALTER TABLE t DROP COLUMN k;"
                    , "SELECT history.x, t.j FROM history, t;"
                    ]
        assertBool
            "the earlier cascade released the bound view"
            (IntSet.member 5 (backwardSliceFast 7 graph))
    , testCase "SQLite drops only need releases of indexes that read the column" $ do
        let check index renamed required = do
                let sql =
                        [ "CREATE TABLE t(k INT, j INT);"
                        , "CREATE INDEX ix ON t" <> index <> ";"
                        , "INSERT INTO t VALUES(1, 2);"
                        , "DROP INDEX ix;"
                        ]
                            ++ ["ALTER TABLE t RENAME COLUMN k TO z;" | renamed]
                    script =
                        sql
                            ++ [ "ALTER TABLE t DROP COLUMN " <> (if renamed then "z" else "k") <> ";"
                               , "SELECT j FROM t;"
                               ]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual (show (index, renamed, kept)) required (IntSet.member 4 kept)
        mapM_
            ( \renamed -> do
                check "(k)" renamed True
                check "(j)" renamed False
                check "((k+j))" renamed True
                check "(j) WHERE k>0" renamed True
            )
            [False, True]
    , testCase "SQLite column drops retain releases of direct named view references" $ do
        let mainTable =
                [ "CREATE TABLE main.t(a INT,b INT);"
                , "INSERT INTO main.t VALUES(1,2);"
                ]
            shadow =
                [ "CREATE TEMP TABLE t(a INT,b INT);"
                , "INSERT INTO temp.t VALUES(9,8);"
                ]
            check prefix view output target expected = do
                let beforeDrop =
                        prefix
                            ++ [ "CREATE TABLE result(q INT);"
                               , view
                               , "INSERT INTO result SELECT " <> output <> " FROM v;"
                               ]
                    script =
                        beforeDrop
                            ++ [ "DROP VIEW v;"
                               , "ALTER TABLE " <> target <> " DROP COLUMN b;"
                               , "SELECT src.*,result.q FROM " <> target <> " AS src,result;"
                               ]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual (show (view, target, kept)) expected (IntSet.member (length beforeDrop + 1) kept)
            main = check mainTable
            withShadow = check (mainTable ++ shadow)
        main "CREATE VIEW v AS SELECT b AS q FROM t;" "q" "main.t" True
        main "CREATE VIEW v AS SELECT a AS q FROM t WHERE b>0;" "q" "main.t" True
        main "CREATE VIEW v AS SELECT a AS q FROM t;" "q" "main.t" False
        main "CREATE VIEW v AS SELECT COUNT(*) AS q FROM t;" "q" "main.t" False
        main "CREATE VIEW v AS SELECT * FROM t;" "a" "main.t" False
        main "CREATE VIEW v AS SELECT * FROM t WHERE b>0;" "a" "main.t" True
        main "CREATE VIEW v AS SELECT *,b AS q FROM t;" "q" "main.t" True
        main "CREATE VIEW v AS SELECT src.* FROM t AS src ORDER BY src.b;" "a" "main.t" True
        main "CREATE VIEW v AS SELECT * FROM t WHERE a>0;" "a" "main.t" False
        main "CREATE VIEW v AS WITH t(b) AS (VALUES(11)) SELECT b AS q FROM t;" "q" "main.t" False
        withShadow "CREATE VIEW v AS SELECT b AS q FROM t;" "q" "main.t" True
        withShadow "CREATE TEMP VIEW v AS SELECT b AS q FROM main.t;" "q" "main.t" True
        withShadow "CREATE TEMP VIEW v AS SELECT b AS q FROM t;" "q" "main.t" False
        withShadow "CREATE TEMP VIEW v AS SELECT b AS q FROM t;" "q" "temp.t" True
        withShadow "CREATE TEMP VIEW v AS SELECT * FROM t WHERE b>0;" "a" "temp.t" True
        withShadow "CREATE TEMP VIEW v AS SELECT * FROM t WHERE b>0;" "a" "main.t" False
    , testCase "SQLite column drops retain releases of nested view validations" $ do
        let check middle outer releases = do
                let script =
                        [ "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE TABLE result(q INT);"
                        , "CREATE VIEW mid AS " <> middle <> ";"
                        , "CREATE VIEW v AS " <> outer <> ";"
                        , "INSERT INTO result SELECT q FROM v;"
                        , "DROP VIEW v;"
                        , "DROP VIEW mid;"
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "SELECT t.*,result.q FROM t,result;"
                        ]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual (show (middle, outer, kept)) releases [IntSet.member n kept | n <- [7, 8]]
        let middle = "SELECT b AS x,a AS y FROM t"
        check middle "SELECT x AS q FROM mid" [True, True]
        check middle "SELECT y AS q FROM mid" [True, True]
        check middle "SELECT COUNT(*) AS q FROM mid" [True, True]
        check middle "SELECT 1 AS q WHERE EXISTS (SELECT 1 FROM mid)" [True, True]
        check middle "WITH mid(y) AS (VALUES(11)) SELECT y AS q FROM mid" [False, True]
        check "SELECT a AS y FROM t" "SELECT y AS q FROM mid" [False, False]
        check "SELECT a AS y FROM t" "SELECT COUNT(*) AS q FROM mid" [False, False]
        check "SELECT * FROM t" "SELECT COUNT(*) AS q FROM mid" [False, False]
    , testCase "SQLite column drops retain releases of view readers removed after the source" $ do
        let check column order expected = do
                let prefix =
                        [ "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE TABLE result(q INT);"
                        , "CREATE VIEW leaf AS SELECT " <> column <> " AS x,a AS y FROM t;"
                        , "CREATE VIEW mid AS SELECT y FROM leaf;"
                        , "CREATE VIEW v AS SELECT COUNT(*) AS q FROM mid;"
                        , "INSERT INTO result SELECT q FROM v;"
                        ]
                    script =
                        prefix
                            ++ map (\name -> "DROP VIEW " <> name <> ";") order
                            ++ ["ALTER TABLE t DROP COLUMN b;", "SELECT t.*,result.q FROM t,result;"]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual
                    (show (column, order, kept))
                    (replicate 3 expected)
                    [IntSet.member n kept | n <- [8 .. 10]]
        mapM_
            (\order -> check "b" order True >> check "a" order False)
            [["leaf", "mid", "v"], ["mid", "leaf", "v"], ["leaf", "v", "mid"]]
    , testCase "SQLite retains the old view reader drop even with a replacement source" $ do
        let check outer = do
                let script =
                        [ "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE TABLE result(q INT);"
                        , "CREATE VIEW src AS SELECT a,b FROM t;"
                        , "CREATE VIEW v AS SELECT " <> outer <> " AS q FROM src;"
                        , "INSERT INTO result SELECT q FROM v;"
                        , "DROP VIEW src;"
                        , "CREATE VIEW src AS SELECT a FROM t;"
                        , "DROP VIEW v;"
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "SELECT t.*,result.q FROM t,result;"
                        ]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertBool (show (outer, kept)) (all (`IntSet.member` kept) [7, 9])
        mapM_ check ["a", "b"]
    , testCase "SQLite column drops retain releases of triggers that read other tables" $ do
        let check create condition body removed expected = do
                let script =
                        [ "CREATE TABLE x(k INT);"
                        , "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE TABLE result(q INT);"
                        , create
                            <> " tr AFTER INSERT ON x "
                            <> condition
                            <> " BEGIN "
                            <> body
                            <> "; INSERT INTO result VALUES(9); END;"
                        , "INSERT INTO x VALUES(1);"
                        , removed
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "SELECT t.*,result.q FROM t,result;"
                        ]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual (show (create, condition, body, removed, kept)) expected (IntSet.member 7 kept)
        mapM_
            ( \removed -> do
                check "CREATE TRIGGER" "" "INSERT INTO result SELECT b FROM t" removed True
                check "CREATE TRIGGER" "" "SELECT * FROM t WHERE b>0" removed True
                check "CREATE TEMP TRIGGER" "WHEN EXISTS (SELECT 1 FROM t WHERE b>0)" "SELECT 1" removed True
                check "CREATE TRIGGER" "" "INSERT INTO result SELECT a FROM t" removed False
                check "CREATE TRIGGER" "" "SELECT * FROM t WHERE a>0" removed False
                check "CREATE TRIGGER" "" "UPDATE t SET b=9 WHERE a<0" removed False
            )
            ["DROP TRIGGER tr;", "DROP TABLE x;"]
    , testCase "SQLite column drops retain idle triggers that would reject validation" $ do
        let check body expected = do
                graph <-
                    analyze SQLite $
                        BSC.unlines
                            [ "CREATE TABLE x(i INT);"
                            , "CREATE TABLE t(a INT,b INT);"
                            , "INSERT INTO t VALUES(1,2);"
                            , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN " <> body <> "; END;"
                            , "ALTER TABLE t DROP COLUMN b;"
                            , "SELECT a FROM t;"
                            ]
                let kept = backwardSliceFast 6 graph
                assertEqual (show (body, kept)) expected (IntSet.member 4 kept)
        check "SELECT b FROM t" True
        check "SELECT * FROM t WHERE b>0" True
        check "UPDATE t SET a=b" True
        check "SELECT * FROM t WHERE a>0" False
        check "UPDATE t SET b=9" False
    , testCase "SQLite column drops retain releases of triggers through ordinary views" $ do
        let check inner outer order expected = do
                let script =
                        [ "CREATE TABLE x(k INT);"
                        , "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE TABLE result(q INT);"
                        , "CREATE VIEW v AS " <> inner <> ";"
                        , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN INSERT INTO result " <> outer <> "; END;"
                        , "INSERT INTO x VALUES(1);"
                        ]
                            ++ order
                            ++ ["ALTER TABLE t DROP COLUMN b;", "SELECT t.*,result.q FROM t,result;"]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual (show (inner, outer, order, kept)) expected [IntSet.member n kept | n <- [8, 9]]
        mapM_
            ( \order -> do
                check "SELECT b AS q FROM t" "SELECT q FROM v" order [True, True]
                check "SELECT a AS q FROM t WHERE b>0" "SELECT COUNT(*) FROM v" order [True, True]
                check "SELECT a AS q FROM t" "SELECT COUNT(*) FROM v" order [False, False]
                check "SELECT * FROM t" "SELECT COUNT(*) FROM v" order [False, False]
            )
            [ ["DROP TRIGGER tr;", "DROP VIEW v;"]
            , ["DROP VIEW v;", "DROP TRIGGER tr;"]
            , ["DROP TABLE x;", "DROP VIEW v;"]
            , ["DROP VIEW v;", "DROP TABLE x;"]
            ]
    , testCase "SQLite column drops validate surviving readers after a source release" $ do
        let check reader replacement = do
                let prefix =
                        [ "CREATE TABLE x(k INT);"
                        , "CREATE TABLE t(a INT,b INT);"
                        , "INSERT INTO t VALUES(1,2);"
                        , "CREATE VIEW src AS SELECT b AS q,a AS spare FROM t;"
                        , reader
                        , "DROP VIEW src;"
                        ]
                    script =
                        prefix
                            ++ ["CREATE VIEW src AS " <> expr <> ";" | Just expr <- [replacement]]
                            ++ ["ALTER TABLE t DROP COLUMN b;", "SELECT a FROM t;"]
                graph <- analyze SQLite (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                    needed = [5, 6] ++ [7 | Just _ <- [replacement]]
                assertBool (show (reader, replacement, kept)) (all (`IntSet.member` kept) needed)
        mapM_
            (\reader -> mapM_ (check reader) [Nothing, Just "SELECT a AS q FROM t", Just "SELECT a FROM t"])
            [ "CREATE VIEW v AS SELECT q FROM src;"
            , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN SELECT q FROM src; END;"
            ]
    , testCase "DuckDB schema changes retain index releases on their own table" $ do
        let check unique key alteration target expected = do
                graph <-
                    analyze DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE unrelated(k INT, j INT);"
                            , "CREATE INDEX other_ix ON unrelated(j);"
                            , "INSERT INTO unrelated VALUES(3, 4);"
                            , "DROP INDEX other_ix;"
                            , "CREATE TABLE t(k INT NOT NULL, j INT);"
                            , "CREATE " <> unique <> "INDEX ix ON t(" <> key <> ");"
                            , "INSERT INTO t VALUES(1, 2);"
                            , "DROP INDEX ix;"
                            , "ALTER TABLE t " <> alteration <> ";"
                            , "SELECT j FROM " <> target <> ";"
                            ]
                let kept = backwardSliceFast 10 graph
                assertEqual (show (unique, key, alteration)) expected (IntSet.member 8 kept)
                assertBool "no unrelated table history" (all (`IntSet.notMember` kept) [1 .. 4])
        check "" "k" "DROP COLUMN k" "t" True
        check "" "j" "DROP COLUMN k CASCADE" "t" True
        check "UNIQUE " "j" "DROP COLUMN k" "t" True
        check "" "k" "RENAME TO renamed" "renamed" True
        mapM_
            (\action -> check "" "j" action "t" True)
            [ "RENAME COLUMN k TO x"
            , "ALTER COLUMN k TYPE BIGINT"
            , "ALTER COLUMN j SET NOT NULL"
            , "ALTER COLUMN k DROP NOT NULL"
            , "ADD COLUMN z INT NOT NULL DEFAULT 0"
            , "ADD PRIMARY KEY(k)"
            , "ADD UNIQUE(k)"
            ]
        mapM_
            (\action -> check "" "j" action "t" False)
            [ "ADD COLUMN z INT DEFAULT 0"
            , "ALTER COLUMN k SET DEFAULT 0"
            , "ALTER COLUMN k DROP DEFAULT"
            ]
    , testCase "DROP COLUMN drops indexes on that column but a rejected RESTRICT keeps them" $ do
        let cascadeSql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT, v INT);"
                    , "CREATE INDEX t_id_idx ON t (id);"
                    , "ALTER TABLE t DROP COLUMN id CASCADE;"
                    , "SELECT * FROM t;"
                    ]
            renamedSql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT, v INT);"
                    , "CREATE INDEX t_id_idx ON t (id);"
                    , "ALTER TABLE t RENAME COLUMN id TO id2;"
                    , "ALTER TABLE t DROP COLUMN id2 CASCADE;"
                    , "SELECT * FROM t;"
                    ]
            restrictSql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT, v INT);"
                    , "CREATE INDEX parent_id_idx ON parent (id);"
                    , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE);"
                    , "ALTER TABLE parent DROP COLUMN id;"
                    , "SELECT * FROM parent;"
                    ]
        cascadeGraph <- analyze PostgreSQL cascadeSql
        renamedGraph <- analyze PostgreSQL renamedSql
        restrictGraph <- analyze PostgreSQL restrictSql
        let cascadeDeps = dependenciesFor (StatementId 4) cascadeGraph
            renamedDeps = dependenciesFor (StatementId 5) renamedGraph
            restrictDeps = dependenciesFor (StatementId 5) restrictGraph
        assertBool
            "the index on the dropped column is gone"
            (not (has (StatementId 2) cascadeDeps))
        assertBool
            "an index follows a column rename before the drop"
            (not (has (StatementId 2) renamedDeps))
        assertBool
            "a rejected RESTRICT leaves the index and table intact"
            (has (StatementId 2) restrictDeps)
    , testCase "USE database constrains unqualified names to the current database" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE db1.t (x INT);"
                    , "CREATE TABLE db2.t (x INT);"
                    , "USE db1;"
                    , "SELECT * FROM t;"
                    ]
        graph <- analyze MySQL sql
        let readDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "unqualified read resolves only in the current database"
            (has (StatementId 1) readDeps && not (has (StatementId 2) readDeps))
    , testCase "a view source created later is resolved when the view is read" $ do
        let sql =
                BSC.unlines
                    [ "CREATE VIEW v AS SELECT * FROM later;"
                    , "CREATE TABLE later (x INT);"
                    , "SELECT * FROM v;"
                    ]
        graph <- analyze PostgreSQL sql
        let viewReadDeps = dependenciesFor (StatementId 3) graph
        assertBool
            "view read depends on the view definition"
            (has (StatementId 1) viewReadDeps)
        assertBool
            "view read follows the unresolved source to its later definition"
            (has (StatementId 2) viewReadDeps)
    , testCase "Recreating an external schema retains its release, not unrelated drops" $ do
        let check release dialect = do
                let sql =
                        BSC.unlines
                            [ "DROP SCHEMA IF EXISTS spare;"
                            , release
                            , "CREATE SCHEMA s;"
                            , "CREATE TABLE s.t(k INT);"
                            , "SELECT k FROM s.t;"
                            ]
                graph <- analyzeParsed dialect sql
                assertEqual "required release only" [2, 3, 4, 5] (IntSet.toList (backwardSliceFast 5 graph))
        mapM_ (check "DROP SCHEMA s;") [PostgreSQL, DuckDB, MySQL, MariaDB]
        mapM_ (check "DROP SCHEMA s CASCADE;") [PostgreSQL, DuckDB]
    , testCase "PostgreSQL a repeated conditional schema drop keeps the first cascade" $ do
        let sql =
                BSC.unlines
                    [ "CREATE SCHEMA sink;"
                    , "CREATE TABLE public.t(k INT);"
                    , "CREATE TABLE sink.copy AS SELECT k FROM public.t;"
                    , "DROP SCHEMA public CASCADE;"
                    , "DROP SCHEMA IF EXISTS public;"
                    , "CREATE SCHEMA public;"
                    , "CREATE TABLE public.t(k INT);"
                    , "SELECT * FROM public.t, sink.copy;"
                    ]
        graph <- analyzeParsed PostgreSQL sql
        assertBool "release survives a skipped DROP" (IntSet.member 4 (backwardSliceFast 8 graph))
    , testCase "PostgreSQL skipped schema depends on the DROP that removed it" $ do
        let check prefix = do
                let sql =
                        prefix
                            ++ [ "DROP SCHEMA s CASCADE;"
                               , "CREATE TABLE t(k INT);"
                               , "INSERT INTO t VALUES(7);"
                               , "SELECT k FROM public.t;"
                               ]
                graph <- analyzeParsed PostgreSQL (BSC.unlines sql)
                assertBool
                    "retain skipped schema release"
                    (IntSet.member (length prefix + 1) (backwardSliceFast (length sql) graph))
        check ["SET search_path TO s,public;"]
        check ["CREATE SCHEMA s;", "SET search_path TO s,public;"]
        check ["CREATE SCHEMA s;", "SET search_path TO missing,s,public;"]
        check ["CREATE SCHEMA s;", "SET search_path TO \"$user\",public;"]
    , testCase "MySQL DROP SCHEMA cascades through its contents" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE db.t (x INT);"
                    , "DROP SCHEMA db;"
                    , "SELECT * FROM db.t;"
                    ]
        graph <- analyze MySQL sql
        assertBool
            "the table is gone with the schema"
            (not (has (StatementId 1) (dependenciesFor (StatementId 3) graph)))
    , testCase "MySQL prefix index does not trip unknown statement barrier" $ do
        let sql = "CREATE TEMPORARY TABLE t1(i INT, b BLOB, PRIMARY KEY pk(i), INDEX sk(b(1)));"
        graph <- analyze MySQL sql
        let barriers = factBarriers (factsFor (StatementId 1) graph)
        assertEqual "MySQL index prefix has no barriers" [] barriers
    , testCase "DROP CONSTRAINT CASCADE removes foreign keys that depend on it" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT, CONSTRAINT parent_pk PRIMARY KEY (id));"
                    , "CREATE TABLE child (pid INT);"
                    , "ALTER TABLE child ADD CONSTRAINT child_fk FOREIGN KEY (pid) REFERENCES parent(id);"
                    , "INSERT INTO parent VALUES (1);"
                    , "ALTER TABLE parent DROP CONSTRAINT parent_pk CASCADE;"
                    , "INSERT INTO child VALUES (1);"
                    ]
        graph <- analyze PostgreSQL sql
        assertBool
            "the cascaded drop also removes the dependent foreign-key parent check"
            (not (has (StatementId 4) (dependenciesFor (StatementId 6) graph)))
    , testCase "SQLite foreign keys default to disabled" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE);"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
            enabledSql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE);"
                    , "PRAGMA foreign_keys = 1;"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
        defaultGraph <- analyze SQLite sql
        enabledGraph <- analyze SQLite enabledSql
        let defaultDeps = dependenciesFor (StatementId 4) defaultGraph
            enabledDeps' = dependenciesFor (StatementId 5) enabledGraph
        assertBool
            "the SQLite default does not cascade the parent delete"
            (not (has (StatementId 3) defaultDeps))
        assertBool
            "an explicit PRAGMA foreign_keys = 1 restores cascading"
            (has (StatementId 4) enabledDeps')
    , testCase "SQLite FK cascade chain stays quiet when enforcement is off (03 shapes)" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE dept (did INTEGER PRIMARY KEY, dname TEXT NOT NULL);"
                    , "CREATE TABLE emp (eid INTEGER PRIMARY KEY, did INTEGER NOT NULL REFERENCES dept(did) ON DELETE CASCADE ON UPDATE CASCADE, ename TEXT NOT NULL);"
                    , "CREATE TABLE task (tid INTEGER PRIMARY KEY, eid INTEGER NOT NULL REFERENCES emp(eid) ON DELETE CASCADE, title TEXT NOT NULL);"
                    , "INSERT INTO dept VALUES (1, 'eng'), (2, 'ops');"
                    , "INSERT INTO emp VALUES (10, 1, 'amy'), (20, 2, 'bob');"
                    , "INSERT INTO task VALUES (100, 10, 'build'), (200, 20, 'deploy');"
                    , "UPDATE dept SET did = 7 WHERE did = 2;"
                    , "SELECT * FROM emp;"
                    , "DELETE FROM dept WHERE did = 1;"
                    , "SELECT * FROM emp;"
                    , "SELECT * FROM task;"
                    ]
        graph <- analyze SQLite sql
        let afterUpdate = dependenciesFor (StatementId 8) graph
            afterDeleteEmp = dependenciesFor (StatementId 10) graph
            afterDeleteTask = dependenciesFor (StatementId 11) graph
        assertBool
            "ordinary child reads still resolve without enforcement"
            (has (StatementId 5) afterUpdate)
        assertBool
            "the SQLite default does not cascade the parent update"
            (not (has (StatementId 7) afterUpdate))
        assertBool
            "the SQLite default does not cascade the parent delete to the child"
            (not (has (StatementId 9) afterDeleteEmp))
        assertBool
            "the SQLite default does not cascade the parent delete transitively"
            (not (has (StatementId 9) afterDeleteTask))
    , testCase "SQLite FK cascade chain fires when enforcement is on (03 shapes)" $ do
        let schema =
                [ "CREATE TABLE dept (did INTEGER PRIMARY KEY, dname TEXT NOT NULL);"
                , "CREATE TABLE emp (eid INTEGER PRIMARY KEY, did INTEGER NOT NULL REFERENCES dept(did) ON DELETE CASCADE ON UPDATE CASCADE, ename TEXT NOT NULL);"
                , "CREATE TABLE task (tid INTEGER PRIMARY KEY, eid INTEGER NOT NULL REFERENCES emp(eid) ON DELETE CASCADE, title TEXT NOT NULL);"
                ]
            body =
                [ "INSERT INTO dept VALUES (1, 'eng'), (2, 'ops');"
                , "INSERT INTO emp VALUES (10, 1, 'amy'), (20, 2, 'bob');"
                , "INSERT INTO task VALUES (100, 10, 'build'), (200, 20, 'deploy');"
                , "UPDATE dept SET did = 7 WHERE did = 2;"
                , "SELECT * FROM emp;"
                , "SELECT * FROM task;"
                , "DELETE FROM dept WHERE did = 1;"
                , "SELECT * FROM emp;"
                , "SELECT * FROM task;"
                ]
            pragmaSql = BSC.unlines (schema ++ ["PRAGMA foreign_keys = 1;"] ++ body)
            plainSql = BSC.unlines (schema ++ body)
            enforcedOptions =
                (defaultParseOptions SQLite)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions SQLite))
                            { serverForeignKeyChecks = Just True
                            }
                    }
        pragmaGraph <- analyze SQLite pragmaSql
        enforcedGraph <- analyzeWith enforcedOptions plainSql
        -- With the PRAGMA at statement 4, UPDATE is 8 and DELETE is 11;
        -- without it (server-enforced initial state), UPDATE is 7 and DELETE is 10.
        let check graph update delete empAfterUpdate taskAfterUpdate empAfterDelete taskAfterDelete = do
                assertBool
                    "the parent update cascades to the direct child"
                    (has update (dependenciesFor empAfterUpdate graph))
                assertBool
                    "the update cascade stops where the child key is untouched"
                    (not (has update (dependenciesFor taskAfterUpdate graph)))
                assertBool
                    "the parent delete cascades to the direct child"
                    (has delete (dependenciesFor empAfterDelete graph))
                assertBool
                    "the parent delete cascades transitively down the chain"
                    (has delete (dependenciesFor taskAfterDelete graph))
        check
            pragmaGraph
            (StatementId 8)
            (StatementId 11)
            (StatementId 9)
            (StatementId 10)
            (StatementId 12)
            (StatementId 13)
        check
            enforcedGraph
            (StatementId 7)
            (StatementId 10)
            (StatementId 8)
            (StatementId 9)
            (StatementId 11)
            (StatementId 12)
    , testCase "--dump-facts cascade expansion follows SQLite main aliases and enforcement" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE dept (did INTEGER PRIMARY KEY, dname TEXT NOT NULL);"
                    , "CREATE TABLE emp (eid INTEGER PRIMARY KEY, did INTEGER NOT NULL REFERENCES dept(did) ON DELETE CASCADE ON UPDATE CASCADE, ename TEXT NOT NULL);"
                    , "CREATE TABLE task (tid INTEGER PRIMARY KEY, eid INTEGER NOT NULL REFERENCES emp(eid) ON DELETE CASCADE, title TEXT NOT NULL);"
                    , "INSERT INTO dept VALUES (1, 'eng'), (2, 'ops');"
                    , "INSERT INTO emp VALUES (10, 1, 'amy'), (20, 2, 'bob');"
                    , "INSERT INTO task VALUES (100, 10, 'build'), (200, 20, 'deploy');"
                    , "CREATE TABLE IF NOT EXISTS main.emp (unrelated INT);"
                    , "UPDATE main.dept SET did = 7 WHERE did = 2;"
                    , "SELECT * FROM emp;"
                    , "SELECT * FROM task;"
                    , "DELETE FROM main.dept WHERE did = 1;"
                    , "SELECT * FROM emp;"
                    , "SELECT * FROM task;"
                    ]
            enforcedOptions =
                (defaultParseOptions SQLite)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions SQLite))
                            { serverForeignKeyChecks = Just True
                            }
                    }
            parse options = do
                result <- parseSQL options sql
                case result of
                    Left err -> assertFailure ("SQL parser transport error: " ++ show err)
                    Right parsed -> pure parsed
        defaultParsed <- parse (defaultParseOptions SQLite)
        enforcedParsed <- parse enforcedOptions
        let defaultExtras = cascadeWrites (parsedInitialSession defaultParsed) (parsedUnits defaultParsed)
            enforcedExtras = cascadeWrites (parsedInitialSession enforcedParsed) (parsedUnits enforcedParsed)
            targets sid =
                [ nameText (nameRefName (dataWriteTarget write))
                | write <- Map.findWithDefault [] sid enforcedExtras
                ]
        assertBool
            "the SQLite default expands no cascade writes"
            (Map.null defaultExtras)
        assertEqual
            "only the parent UPDATE and DELETE expand"
            [StatementId 8, StatementId 11]
            (Map.keys enforcedExtras)
        assertEqual
            "the parent update cascades to the direct child"
            ["main.emp"]
            (targets (StatementId 8))
        case Map.findWithDefault [] (StatementId 8) enforcedExtras of
            [write] -> do
                assertEqual
                    "the cascaded update keeps its kind"
                    (UpdateWrite UpdateFilteredRows)
                    (dataWriteKind write)
                assertEqual
                    "the cascaded update writes the child key"
                    ["did"]
                    (map identText (dataWriteColumns write))
            writes -> assertFailure ("expected one cascaded update, got " ++ show (length writes))
        assertEqual
            "the parent delete cascades down the chain"
            ["main.emp", "main.task"]
            (targets (StatementId 11))
        assertBool
            "cascaded deletes are limited to matching child rows"
            ( all
                (\write -> dataWriteKind write == DeleteWrite DeleteFilteredRows)
                (Map.findWithDefault [] (StatementId 11) enforcedExtras)
            )
    , testCase "schema-qualified tables with the same base name cascade independently" $ do
        let sql =
                BSC.unlines
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE TABLE a.p (id INT PRIMARY KEY);"
                    , "CREATE TABLE b.p (id INT PRIMARY KEY);"
                    , "CREATE TABLE a.c (pid INT REFERENCES a.p(id) ON UPDATE CASCADE);"
                    , "CREATE TABLE b.c (pid INT REFERENCES b.p(id) ON UPDATE CASCADE);"
                    , "UPDATE a.p SET id = 7 WHERE id = 1;"
                    , "UPDATE b.p SET id = 8 WHERE id = 1;"
                    ]
            options =
                (defaultParseOptions PostgreSQL)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions PostgreSQL))
                            { serverForeignKeyChecks = Just True
                            }
                    }
        parseRes <- parseSQL options sql
        parsed <- case parseRes of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right value -> pure value
        let extras = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            targets sid =
                [ nameText (nameRefName (dataWriteTarget write))
                | write <- Map.findWithDefault [] sid extras
                ]
        assertEqual "a.p cascades only to a.c" ["a.c"] (targets (StatementId 7))
        assertEqual "b.p cascades only to b.c" ["b.c"] (targets (StatementId 8))
    , testCase "DROP SCHEMA CASCADE removes the dropped schema's cascade edges" $ do
        let sql =
                BSC.unlines
                    [ "CREATE SCHEMA s;"
                    , "CREATE TABLE s.parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE s.child (pid INT REFERENCES s.parent(id) ON UPDATE CASCADE);"
                    , "DROP SCHEMA s CASCADE;"
                    , "CREATE TABLE s.parent (id INT PRIMARY KEY);"
                    , "UPDATE s.parent SET id = 7 WHERE id = 1;"
                    ]
            options =
                (defaultParseOptions PostgreSQL)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions PostgreSQL))
                            { serverForeignKeyChecks = Just True
                            }
                    }
        parseRes <- parseSQL options sql
        parsed <- case parseRes of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right value -> pure value
        let extras = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            targets =
                [ nameText (nameRefName (dataWriteTarget write))
                | write <- Map.findWithDefault [] (StatementId 6) extras
                ]
        assertEqual
            "the recreated table does not cascade into tables from the dropped schema"
            []
            targets
    , testCase "cascade visits the same child table for distinct update column sets" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE p (id INT PRIMARY KEY, alt INT UNIQUE);"
                    , "CREATE TABLE c (a INT REFERENCES p(id) ON UPDATE CASCADE, b INT REFERENCES p(alt) ON UPDATE CASCADE);"
                    , "CREATE TABLE g (x INT REFERENCES c(b) ON UPDATE CASCADE);"
                    , "UPDATE p SET id = 7, alt = 8 WHERE id = 1;"
                    ]
            options =
                (defaultParseOptions PostgreSQL)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions PostgreSQL))
                            { serverForeignKeyChecks = Just True
                            }
                    }
        parseRes <- parseSQL options sql
        parsed <- case parseRes of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right value -> pure value
        let extras = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            targets =
                [ nameText (nameRefName (dataWriteTarget write))
                | write <- Map.findWithDefault [] (StatementId 4) extras
                ]
        assertBool "the first FK path reaches c" ("public.c" `elem` targets)
        assertBool "the second FK path reaches g through c(b)" ("public.g" `elem` targets)
    , testCase "MySQL SET foreign_key_checks dynamically controls foreign key cascading" $ do
        let baseSql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT, FOREIGN KEY (pid) REFERENCES parent(id) ON DELETE CASCADE);"
                    , "SET foreign_key_checks = 0;"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
            enabledSql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT, FOREIGN KEY (pid) REFERENCES parent(id) ON DELETE CASCADE);"
                    , "SET @@foreign_key_checks = 1;"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
        disabledGraph <- analyze MySQL baseSql
        enabledGraph <- analyze MySQL enabledSql
        let disabledDeps = dependenciesFor (StatementId 5) disabledGraph
            enabledDeps = dependenciesFor (StatementId 5) enabledGraph
        assertBool
            "SET foreign_key_checks = 0 disables cascade dependency"
            (not (has (StatementId 4) disabledDeps))
        assertBool
            "SET @@foreign_key_checks = 1 enables cascade dependency"
            (has (StatementId 4) enabledDeps)
    , testCase "USE survives rollback in MySQL, MariaDB and DuckDB" $ do
        let check (dialect, prefix) = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE SCHEMA a;"
                            , "CREATE SCHEMA b;"
                            , "CREATE TABLE a.t(x INT);"
                            , "CREATE TABLE b.t(x INT);"
                            , "INSERT INTO a.t VALUES(1);"
                            , "INSERT INTO b.t VALUES(2);"
                            , "USE " <> prefix <> "a;"
                            , "BEGIN;"
                            , "USE " <> prefix <> "b;"
                            , "ROLLBACK;"
                            , "SELECT x FROM t;"
                            ]
                let kept = backwardSliceFast 11 graph
                assertBool (show (dialect, kept)) (IntSet.member 6 kept && IntSet.notMember 5 kept)
        mapM_ check [(MySQL, ""), (MariaDB, ""), (DuckDB, "memory.")]
    , testCase "InnoDB session foreign_key_checks survives ROLLBACK TO" $ do
        let check dialect = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT, FOREIGN KEY(k) REFERENCES p(k) ON DELETE CASCADE);"
                            , "SET FOREIGN_KEY_CHECKS=0;"
                            , "BEGIN;"
                            , "SAVEPOINT s;"
                            , "SET FOREIGN_KEY_CHECKS=1;"
                            , "ROLLBACK TO s;"
                            , "COMMIT;"
                            , "DELETE FROM p;"
                            , "SELECT * FROM c;"
                            ]
                assertBool (show dialect) (IntSet.member 9 (backwardSliceFast 10 graph))
        mapM_ check [MySQL, MariaDB]
    , testCase "PostgreSQL search_path may skip an unknown schema when creating a relation" $ do
        let check (first, declaration, source) = do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "SET search_path TO " <> first <> ", dst;"
                            , "CREATE SCHEMA dst;"
                            , "CREATE TABLE spare(x INT);"
                            , "CREATE TABLE t(x INT);"
                            , "INSERT INTO t VALUES(7);"
                            , declaration
                            , "SET search_path TO public;"
                            , "SELECT x FROM dst." <> source <> ";"
                            ]
                let kept = backwardSliceFast 8 graph
                assertBool
                    (show (first, source, kept))
                    (all (`IntSet.member` kept) [2, 4, 5, 6] && IntSet.notMember 3 kept)
        mapM_
            check
            [ (first, declaration, source)
            | first <- ["missing", "\"$user\""]
            , (declaration, source) <- [("UPDATE t SET x=8;", "t"), ("CREATE VIEW v AS SELECT x FROM t;", "v")]
            ]
    , testCase "PostgreSQL uncertain creation retains collisions, releases and earlier path candidates" $ do
        let check (tailSql, needed) = do
                let sql =
                        [ "CREATE SCHEMA a;"
                        , "SET search_path TO missing,public;"
                        , "CREATE TABLE t(k INT);"
                        , "INSERT INTO t VALUES(7);"
                        ]
                            ++ tailSql
                graph <- analyzeParsed PostgreSQL (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertBool (show (tailSql, kept)) (all (`IntSet.member` kept) needed)
        mapM_
            check
            [
                (
                    [ "CREATE TABLE IF NOT EXISTS public.t(k INT);"
                    , "INSERT INTO public.t VALUES(8);"
                    , "SELECT SUM(k) FROM public.t;"
                    ]
                , [3, 4, 6]
                )
            ,
                (
                    [ "CREATE TABLE a.copy AS SELECT * FROM t;"
                    , "DROP TABLE t;"
                    , "CREATE TABLE public.t(k INT);"
                    , "SELECT * FROM a.copy, public.t;"
                    ]
                , [3, 4, 5, 6, 7]
                )
            ,
                (
                    [ "CREATE TABLE a.t(k INT);"
                    , "INSERT INTO a.t VALUES(8);"
                    , "SET search_path TO public,a;"
                    , "SELECT * FROM t;"
                    ]
                , [3, 4, 5, 6]
                )
            ,
                (
                    [ "CREATE TABLE a.t(k INT);"
                    , "INSERT INTO a.t VALUES(8);"
                    , "SET search_path TO public,a;"
                    , "CREATE VIEW v AS SELECT k FROM t;"
                    , "SELECT * FROM v;"
                    ]
                , [3, 4, 8, 9]
                )
            ,
                (
                    [ "CREATE SCHEMA missing;"
                    , "CREATE TABLE missing.t(k INT);"
                    , "INSERT INTO missing.t VALUES(8);"
                    , "SELECT * FROM public.t;"
                    ]
                , [3, 4, 8]
                )
            ]
    , testCase "PostgreSQL creation fallback is fixed at declaration time and exact owners win" $ do
        let check (prefix, setup, needed, excluded) = do
                let sql =
                        prefix
                            ++ ["SET search_path TO a,public;", "CREATE TABLE t(x INT);", "INSERT INTO t VALUES(1);"]
                            ++ setup
                            ++ ["SELECT x FROM public.t;"]
                graph <- analyzeParsed PostgreSQL (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertBool
                    (show (prefix, setup, kept))
                    (all (`IntSet.member` kept) needed && all (`IntSet.notMember` kept) excluded)
        check ([], ["CREATE SCHEMA a;"], [2, 3], [4])
        check
            ( ["CREATE SCHEMA a;"]
            , ["CREATE TABLE public.t(x INT);", "INSERT INTO public.t VALUES(2);"]
            , [5, 6]
            , [3, 4]
            )
    , testCase "PostgreSQL search_path retains the boundary that changes its effective value" $ do
        let check (steps, needed, excluded) = do
                let sql =
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x INT);"
                        , "CREATE TABLE b.t(x INT);"
                        , "SET search_path TO a;"
                        , "BEGIN;"
                        ]
                            ++ steps
                            ++ ["SELECT x FROM t;"]
                graph <- analyzeParsed PostgreSQL (BSC.unlines sql)
                let kept = backwardSliceFast (length sql) graph
                assertBool
                    (show (steps, kept))
                    (all (`IntSet.member` kept) needed && IntSet.notMember excluded kept)
        mapM_
            check
            [ (["SET LOCAL search_path TO b;"], [4, 6], 3)
            , (["SET LOCAL search_path TO b;", "COMMIT;"], [3, 6, 8], 4)
            , (["SET LOCAL search_path TO b;", "SET search_path TO a;"], [3, 6, 8], 4)
            , (["SAVEPOINT s;", "SET search_path TO b;", "ROLLBACK TO s;"], [3, 6, 7, 9], 4)
            ]
    , testCase "initially deferred keys retain late repairs at commit, not unrelated prefixes" $ do
        let check (dialect, timing, opener, close) = do
                let sql =
                        BSC.unlines
                            [ if dialect == SQLite then "PRAGMA foreign_keys=ON;" else "SELECT 1;"
                            , "CREATE TABLE spare(x INT);"
                            , "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT, FOREIGN KEY(k) REFERENCES p(k) " <> timing <> ");"
                            , opener
                            , "INSERT INTO c VALUES(1);"
                            , "SELECT k FROM c;"
                            , "INSERT INTO p VALUES(1);"
                            , close
                            , "SELECT COUNT(*) FROM c;"
                            ]
                graph <- analyzeParsed dialect sql
                let kept = backwardSliceFast 10 graph
                assertBool "inside read needs the opener" (IntSet.member 5 (backwardSliceFast 7 graph))
                assertBool
                    (show (dialect, timing, kept))
                    (all (`IntSet.member` kept) [5, 6, 8, 9] && all (`IntSet.notMember` kept) [2, 7])
        mapM_
            check
            [ (SQLite, "DEFERRABLE INITIALLY DEFERRED", "BEGIN;", "COMMIT;")
            , (SQLite, "DEFERRABLE INITIALLY DEFERRED", "SAVEPOINT a;", "RELEASE a;")
            , (PostgreSQL, "DEFERRABLE INITIALLY DEFERRED", "BEGIN;", "COMMIT;")
            , (PostgreSQL, "INITIALLY DEFERRED", "BEGIN;", "COMMIT;")
            ]
    , testCase "deferred NO ACTION retains the child repair after a parent delete" $ do
        let check dialect = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ if dialect == SQLite then "PRAGMA foreign_keys=ON;" else "SELECT 1;"
                            , "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY DEFERRED);"
                            , "BEGIN;"
                            , "INSERT INTO p VALUES(1);"
                            , "INSERT INTO c VALUES(1);"
                            , "COMMIT;"
                            , "CREATE TABLE spare(x INT);"
                            , "BEGIN;"
                            , "DELETE FROM p;"
                            , "DELETE FROM c;"
                            , "COMMIT;"
                            , "SELECT COUNT(*) FROM p;"
                            ]
                let kept = backwardSliceFast 13 graph
                assertBool
                    (show (dialect, kept))
                    (all (`IntSet.member` kept) [9, 10, 11, 12] && IntSet.notMember 8 kept)
        mapM_ check [SQLite, PostgreSQL]
    , testCase "initially immediate checks do not retain a later parent insert" $ do
        let check dialect = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ if dialect == SQLite then "PRAGMA foreign_keys=ON;" else "SELECT 1;"
                            , "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY IMMEDIATE);"
                            , "BEGIN;"
                            , "INSERT INTO c VALUES(NULL);"
                            , "INSERT INTO p VALUES(1);"
                            , "COMMIT;"
                            , "SELECT COUNT(*) FROM c;"
                            ]
                assertBool (show dialect) (IntSet.notMember 6 (backwardSliceFast 8 graph))
        mapM_ check [SQLite, PostgreSQL]
    , testCase "PostgreSQL SET CONSTRAINTS ALL DEFERRED retains opener, setter, and repair at COMMIT" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY IMMEDIATE);"
                    , "CREATE TABLE spare(x INT);"
                    , "BEGIN;"
                    , "SET CONSTRAINTS ALL DEFERRED;"
                    , "INSERT INTO c VALUES(1);"
                    , "INSERT INTO p VALUES(1);"
                    , "COMMIT;"
                    , "SELECT COUNT(*) FROM c;"
                    ]
        let commitKept = backwardSliceFast 8 graph
            insertKept = backwardSliceFast 6 graph
        assertBool ("insert deps: " <> show insertKept) (all (`IntSet.member` insertKept) [4, 5])
        assertBool
            ("commit deps: " <> show commitKept)
            (all (`IntSet.member` commitKept) [4, 5, 6, 7] && IntSet.notMember 3 commitKept)
    , testCase "PostgreSQL SET CONSTRAINTS ALL IMMEDIATE triggers retroactive check before ROLLBACK" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY IMMEDIATE);"
                    , "BEGIN;"
                    , "SET CONSTRAINTS ALL DEFERRED;"
                    , "INSERT INTO c VALUES(1);"
                    , "SET CONSTRAINTS ALL IMMEDIATE;"
                    , "ROLLBACK;"
                    , "SELECT COUNT(*) FROM c;"
                    ]
        let immediateKept = backwardSliceFast 6 graph
            immediateFacts = factsFor (StatementId 6) graph
        assertBool
            ("immediate deps: " <> show immediateKept)
            (all (`IntSet.member` immediateKept) [3, 4, 5])
        assertBool
            ("expected TxSetConstraints IMMEDIATE on statement 6, got " <> show immediateFacts)
            (TxSetConstraints Nothing False `elem` factPostTx immediateFacts)
        assertBool "graph should have barrier actions" (graphBarrierActions graph > 0)
    , testCase "PostgreSQL retroactive IMMEDIATE preserves possible transaction failure replay tail" $ do
        let prefix timing =
                [ "CREATE TABLE p(k INT PRIMARY KEY);"
                , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY " <> timing <> ");"
                , "BEGIN;"
                ]
            suffix = ["SET CONSTRAINTS ALL IMMEDIATE;", "SELECT 42;", "ROLLBACK;", "SELECT 1;"]
            check script = do
                graph <- analyzeParsed PostgreSQL (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertEqual
                    "possible retroactive failure retains replay tail"
                    [1 .. length script]
                    (IntSet.toAscList kept)
        -- An actual violation and a repaired violation are both possible
        -- without evaluating row values. A savepoint may restore the latter.
        check (prefix "DEFERRED" ++ ["INSERT INTO c VALUES(1);"] ++ suffix)
        check (prefix "DEFERRED" ++ ["INSERT INTO c VALUES(1);", "INSERT INTO p VALUES(1);"] ++ suffix)
        check
            (prefix "DEFERRED" ++ ["SAVEPOINT s;", "INSERT INTO c VALUES(1);", "ROLLBACK TO s;"] ++ suffix)
        -- No possible deferred write: the unrelated read must remain removable.
        forM_
            [ prefix "DEFERRED" ++ suffix
            , prefix "IMMEDIATE" ++ ["INSERT INTO p VALUES(1);", "INSERT INTO c VALUES(1);"] ++ suffix
            ]
            $ \script -> do
                graph <- analyzeParsed PostgreSQL (BSC.unlines script)
                let kept = backwardSliceFast (length script) graph
                assertBool "unrelated read remains removable" (IntSet.notMember (length script - 2) kept)
    , testCase "PostgreSQL unresolved SET CONSTRAINTS retains the closing transaction boundary" $ do
        forM_ ["DEFERRED", "IMMEDIATE"] $ \mode ->
            forM_ ["ROLLBACK;", "COMMIT;"] $ \close -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "BEGIN;"
                            , "SET CONSTRAINTS no_such_fk " <> mode <> ";"
                            , close
                            , "SELECT 1;"
                            ]
                assertEqual
                    "possible aborted transaction retains its close"
                    [1, 2, 3, 4]
                    (IntSet.toAscList (backwardSliceFast 4 graph))
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                    , "CREATE TABLE c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
                    , "BEGIN;"
                    , "SET CONSTRAINTS fk DEFERRED;"
                    , "SELECT 42;"
                    , "ROLLBACK;"
                    , "SELECT 1;"
                    ]
        assertBool
            "proven selector leaves unrelated read removable"
            (IntSet.notMember 5 (backwardSliceFast 7 graph))
    , testCase "PostgreSQL named SET CONSTRAINTS retains its declaration when selected directly" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                    , "CREATE TABLE c(k INT);"
                    , "ALTER TABLE c ADD CONSTRAINT fk_ck FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE;"
                    , "CREATE TABLE spare(x INT);"
                    , "BEGIN;"
                    , "SET CONSTRAINTS fk_ck IMMEDIATE;"
                    ]
        let kept = backwardSliceFast 6 graph
        assertBool
            ("named setter deps: " <> show kept)
            (all (`IntSet.member` kept) [1, 2, 3, 5] && IntSet.notMember 4 kept)
    , testCase
        "PostgreSQL named SET CONSTRAINTS tracks deferrable key and fences ambiguous or unknown names"
        $ do
            namedGraph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                        , "CREATE TABLE c(k INT, CONSTRAINT fk_ck FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE INITIALLY IMMEDIATE);"
                        , "BEGIN;"
                        , "SET CONSTRAINTS fk_ck DEFERRED;"
                        , "INSERT INTO c VALUES(1);"
                        , "INSERT INTO p VALUES(1);"
                        , "COMMIT;"
                        , "SELECT COUNT(*) FROM c;"
                        ]
            let namedCommit = backwardSliceFast 7 namedGraph
                namedInsert = backwardSliceFast 5 namedGraph
            assertBool ("named insert deps: " <> show namedInsert) (all (`IntSet.member` namedInsert) [3, 4])
            assertBool
                ("named commit deps: " <> show namedCommit)
                (all (`IntSet.member` namedCommit) [3, 4, 5, 6])
            -- Both matching constraints in the same schema are selected.
            dupGraph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "CREATE TABLE p1(k INT, CONSTRAINT pk1 PRIMARY KEY(k));"
                        , "CREATE TABLE p2(k INT, CONSTRAINT pk2 PRIMARY KEY(k));"
                        , "CREATE TABLE c1(k INT, CONSTRAINT fk_dup FOREIGN KEY(k) REFERENCES p1(k) DEFERRABLE INITIALLY IMMEDIATE);"
                        , "CREATE TABLE c2(k INT, CONSTRAINT fk_dup FOREIGN KEY(k) REFERENCES p2(k) DEFERRABLE INITIALLY IMMEDIATE);"
                        , "BEGIN;"
                        , "SET CONSTRAINTS fk_dup DEFERRED;"
                        , "INSERT INTO c1 VALUES(1);"
                        , "COMMIT;"
                        ]
            let dupCommit = backwardSliceFast 8 dupGraph
                dupSetter = backwardSliceFast 6 dupGraph
            assertBool
                ("same-schema commit deps: " <> show dupCommit)
                (all (`IntSet.member` dupCommit) [5, 6, 7])
            assertBool
                ("same-schema setter deps: " <> show dupSetter)
                (all (`IntSet.member` dupSetter) [1, 2, 3, 4, 5])
            -- Unknown constraint name also falls back conservatively
            unkGraph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "BEGIN;"
                        , "SET CONSTRAINTS no_such_fk DEFERRED;"
                        , "SELECT 1;"
                        , "COMMIT;"
                        ]
            assertBool "unknown SET CONSTRAINTS should emit barrier" (graphBarrierActions unkGraph > 0)
    , testCase
        "PostgreSQL SET CONSTRAINTS selector respects explicit schema and single-schema search path"
        $ do
            forM_ ["SET CONSTRAINTS a.fk DEFERRED;", "SET CONSTRAINTS fk DEFERRED;"] $ \setter -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE SCHEMA a;"
                            , "CREATE SCHEMA b;"
                            , "CREATE TABLE a.p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                            , "CREATE TABLE a.c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES a.p(k) DEFERRABLE);"
                            , "CREATE TABLE b.p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                            , "CREATE TABLE b.c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES b.p(k) DEFERRABLE);"
                            , "SET search_path TO a;"
                            , "BEGIN;"
                            , setter
                            ]
                let kept = backwardSliceFast 9 graph
                assertBool ("qualified setter: " <> show kept) (all (`IntSet.member` kept) [1, 3, 4, 8])
                assertBool
                    ("other-schema FK must be omitted: " <> show kept)
                    (IntSet.notMember 5 kept && IntSet.notMember 6 kept)
            forM_ ["SET search_path TO a,b;", "SET search_path TO \"$user\";"] $ \path -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE SCHEMA a;"
                            , "CREATE TABLE a.p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                            , "CREATE TABLE a.c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES a.p(k) DEFERRABLE);"
                            , path
                            , "BEGIN;"
                            , "SET CONSTRAINTS fk DEFERRED;"
                            ]
                assertBool "unmodeled path is conservatively fenced" (graphBarrierActions graph > 0)
            graph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                        , "CREATE TABLE c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
                        , "CREATE TABLE d(k INT, CONSTRAINT fk CHECK(k > 0));"
                        , "BEGIN;"
                        , "SET CONSTRAINTS fk DEFERRED;"
                        ]
            assertBool "same-name non-FK prevents a proven selection" (graphBarrierActions graph > 0)
    , testCase "PostgreSQL SET CONSTRAINTS retains unproven generated names and name-changing history" $ do
        let check stmts = do
                graph <- analyzeParsed PostgreSQL (BSC.unlines stmts)
                let kept = backwardSliceFast (length stmts) graph
                assertEqual
                    "unresolved selector retains its preceding catalog history"
                    [1 .. length stmts]
                    (IntSet.toAscList kept)
        check
            [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
            , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE);"
            , "CREATE TABLE d(k INT, CONSTRAINT c_k_fkey FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
            , "BEGIN;"
            , "SET CONSTRAINTS c_k_fkey DEFERRED;"
            ]
        forM_ ["ALTER TABLE c DROP CONSTRAINT fk;", "DROP TABLE c;"] $ \transition ->
            check
                [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                , "CREATE TABLE c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
                , transition
                , "CREATE TABLE d(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
                , "BEGIN;"
                , "SET CONSTRAINTS fk DEFERRED;"
                ]
        forM_
            [ "CREATE DOMAIN pos AS INT CONSTRAINT fk CHECK(VALUE > 0);"
            , "CREATE TABLE copied AS SELECT k FROM p;"
            , "CREATE TABLE copied (LIKE p INCLUDING ALL);"
            ]
            $ \incompleteInventory ->
                check
                    [ "CREATE TABLE p(k INT, CONSTRAINT pk PRIMARY KEY(k));"
                    , "CREATE TABLE c(k INT, CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k) DEFERRABLE);"
                    , incompleteInventory
                    , "BEGIN;"
                    , "SET CONSTRAINTS fk DEFERRED;"
                    ]
    , testCase "PostgreSQL SAVEPOINT rollback restores prior SET CONSTRAINTS mode" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "CREATE TABLE c(k INT REFERENCES p(k) DEFERRABLE INITIALLY IMMEDIATE);"
                    , "BEGIN;"
                    , "SET CONSTRAINTS ALL DEFERRED;"
                    , "SAVEPOINT sp;"
                    , "SET CONSTRAINTS ALL IMMEDIATE;"
                    , "ROLLBACK TO SAVEPOINT sp;"
                    , "INSERT INTO c VALUES(1);"
                    , "INSERT INTO p VALUES(1);"
                    , "COMMIT;"
                    ]
        let insertKept = backwardSliceFast 8 graph
            commitKept = backwardSliceFast 10 graph
        assertBool
            ("insert should keep outer DEFERRED setter: " <> show insertKept)
            (IntSet.member 4 insertKept)
        assertBool
            ("commit should keep repair after rollback to sp: " <> show commitKept)
            (all (`IntSet.member` commitKept) [3, 4, 8, 9])
    , testCase "SET CONSTRAINTS is rejected in non-PostgreSQL dialects" $ do
        let rejected dialect = do
                res <- parseSQL (defaultParseOptions dialect) "SET CONSTRAINTS ALL DEFERRED;"
                case res of
                    Left _ -> pure ()
                    Right parsed ->
                        assertBool
                            (show dialect <> " should reject SET CONSTRAINTS")
                            (any (isJust . unitParseError) (parsedUnits parsed))
        mapM_ rejected [MySQL, MariaDB, SQLite, DuckDB, ClickHouse]
        pgRes <- parseSQL (defaultParseOptions PostgreSQL) "SET SESSION CONSTRAINTS ALL DEFERRED;"
        case pgRes of
            Left _ -> pure ()
            Right parsed ->
                assertBool
                    "PostgreSQL should reject scoped SET CONSTRAINTS"
                    (any (isJust . unitParseError) (parsedUnits parsed))
    , testCase "InnoDB empty child REFERENCES can retain the first parent declaration" $ do
        let check dialect = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT, FOREIGN KEY(k) REFERENCES p(k));"
                            , "SET SESSION FOREIGN_KEY_CHECKS=0;"
                            , "DROP TABLE p;"
                            , "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "SET SESSION FOREIGN_KEY_CHECKS=1;"
                            , "SELECT (SELECT COUNT(*) FROM p), COUNT(*) FROM c;"
                            ]
                assertBool (show dialect) (IntSet.member 4 (backwardSliceFast 7 graph))
        mapM_ check [MySQL, MariaDB]
    , testCase "InnoDB unchecked DROP releases the parent name but leaves the child key intact" $ do
        let check (dialect, suffix) = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT, FOREIGN KEY(k) REFERENCES p(k) ON DELETE CASCADE);"
                            , "INSERT INTO p VALUES(1);"
                            , "INSERT INTO c VALUES(1);"
                            , "SET FOREIGN_KEY_CHECKS=0;"
                            , "DROP TABLE p" <> suffix <> ";"
                            , "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "INSERT INTO p VALUES(1);"
                            , "SET FOREIGN_KEY_CHECKS=1;"
                            , "CREATE TABLE spare(x INT);"
                            , "DELETE FROM p;"
                            , "SELECT COUNT(*) FROM c;"
                            ]
                let kept = backwardSliceFast 12 graph
                assertBool
                    (show (dialect, suffix, kept))
                    (all (`IntSet.member` kept) [6, 7, 11] && IntSet.notMember 10 kept)
        mapM_
            check
            [(dialect, suffix) | dialect <- [MySQL, MariaDB], suffix <- ["", " RESTRICT", " CASCADE"]]
    , testCase "MySQL SET @@global.foreign_key_checks leaves the session cascade intact" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT, FOREIGN KEY (pid) REFERENCES parent(id) ON DELETE CASCADE);"
                    , "SET @@global.foreign_key_checks = 0;"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 3) graph
            readDeps = dependenciesFor (StatementId 5) graph
        assertBool
            "the global setting does not disable the session cascade"
            (has (StatementId 4) readDeps)
        assertBool
            "the global setting carries no fence"
            (not (has (StatementId 1) setDeps || has (StatementId 2) setDeps))
    , testCase "MySQL SET @foreign_key_checks stays fenced as a user variable" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE parent (id INT PRIMARY KEY);"
                    , "CREATE TABLE child (pid INT, FOREIGN KEY (pid) REFERENCES parent(id) ON DELETE CASCADE);"
                    , "SET @foreign_key_checks = 0;"
                    , "DELETE FROM parent WHERE id = 1;"
                    , "SELECT * FROM child;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 3) graph
            readDeps = dependenciesFor (StatementId 5) graph
            barriers = factBarriers (factsFor (StatementId 3) graph)
        assertBool
            "the user variable does not disable the session cascade"
            (has (StatementId 4) readDeps)
        assertBool
            "the user variable carries UserVariableScope"
            (any (\b -> barrierScope b == UserVariableScope (Ident "@foreign_key_checks")) barriers)
        assertBool
            "the user variable does not chain unrelated tables"
            (not (has (StatementId 1) setDeps) && not (has (StatementId 2) setDeps))
    , testCase "MySQL SET @autocommit stays fenced as a user variable" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT PRIMARY KEY);"
                    , "SET @autocommit = 0;"
                    , "INSERT INTO t VALUES (1);"
                    , "SELECT * FROM t;"
                    , "SELECT @autocommit;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 2) graph
            readDeps = dependenciesFor (StatementId 4) graph
            varReadDeps = dependenciesFor (StatementId 5) graph
            barriers = factBarriers (factsFor (StatementId 2) graph)
        assertBool
            "the user variable records no session effect"
            (null (factSession (factsFor (StatementId 2) graph)))
        assertBool
            "the user variable carries UserVariableScope"
            (any (\b -> barrierScope b == UserVariableScope (Ident "@autocommit")) barriers)
        assertBool
            "the user variable does not chain unrelated table definitions"
            (not (has (StatementId 1) setDeps) && not (has (StatementId 2) readDeps))
        assertBool
            "ordinary dependencies still resolve"
            (has (StatementId 3) readDeps)
        assertBool
            "later reader of @autocommit depends on SET @autocommit"
            (has (StatementId 2) varReadDeps)
    , testCase "MySQL SET @@autocommit maps without a fence" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT PRIMARY KEY);"
                    , "SET @@autocommit = 0;"
                    , "INSERT INTO t VALUES (1);"
                    , "SELECT * FROM t;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 2) graph
            writeDeps = dependenciesFor (StatementId 3) graph
        assertBool
            "the system spelling carries no fence"
            (not (has (StatementId 1) setDeps))
        assertBool
            "later statements keep the setting in the session chain"
            (has (StatementId 2) writeDeps)
    , testCase "SET @search_path stays fenced as a user variable" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT);"
                    , "SET @search_path = 'public';"
                    , "SELECT * FROM t;"
                    , "SELECT @search_path;"
                    ]
        graph <- analyze MySQL sql
        let setDeps = dependenciesFor (StatementId 2) graph
            readDeps = dependenciesFor (StatementId 3) graph
            varReadDeps = dependenciesFor (StatementId 4) graph
            barriers = factBarriers (factsFor (StatementId 2) graph)
        assertBool
            "the user variable records no session effect"
            (null (factSession (factsFor (StatementId 2) graph)))
        assertBool
            "the user variable carries UserVariableScope"
            (any (\b -> barrierScope b == UserVariableScope (Ident "@search_path")) barriers)
        assertBool
            "the user variable does not chain unrelated statements"
            (not (has (StatementId 1) setDeps) && not (has (StatementId 2) readDeps))
        assertBool
            "later reader of @search_path depends on SET @search_path"
            (has (StatementId 2) varReadDeps)
    , testCase "RESET @@global stays fenced" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT PRIMARY KEY);"
                    , "RESET @@global.foreign_key_checks;"
                    , "SELECT * FROM t;"
                    ]
        graph <- analyze MySQL sql
        let resetDeps = dependenciesFor (StatementId 2) graph
        assertBool
            "the @@ RESET records no session effect"
            (null (factSession (factsFor (StatementId 2) graph)))
        assertBool
            "the @@ RESET keeps its fence"
            (has (StatementId 1) resetDeps)
    , testCase "SQLite storage pragmas record without fencing" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (x INT);"
                    , "PRAGMA page_size = 4096;"
                    , "INSERT INTO t VALUES (1);"
                    , "SELECT * FROM t;"
                    ]
        graph <- analyze SQLite sql
        let pragmaDeps = dependenciesFor (StatementId 2) graph
            writeDeps = dependenciesFor (StatementId 3) graph
            readDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "the inert pragma carries no fence"
            (not (has (StatementId 1) pragmaDeps))
        assertBool
            "later statements keep the pragma in the session chain"
            (has (StatementId 2) writeDeps)
        assertBool
            "ordinary dependencies still resolve"
            (has (StatementId 3) readDeps)
    , testCase "bare PRAGMA flag reads lift without a fence" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (x INT);"
                    , "PRAGMA recursive_triggers;"
                    , "INSERT INTO t VALUES (1);"
                    , "SELECT * FROM t;"
                    ]
            fencedSql =
                BSC.unlines
                    [ "CREATE TABLE t (x INT);"
                    , "PRAGMA recursive_triggers = 0;"
                    , "INSERT INTO t VALUES (1);"
                    ]
        graph <- analyze SQLite sql
        fencedGraph <- analyze SQLite fencedSql
        let pragmaDeps = dependenciesFor (StatementId 2) graph
            writeDeps = dependenciesFor (StatementId 3) graph
            readDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "the bare read carries no fence"
            (not (has (StatementId 1) pragmaDeps))
        assertBool
            "the bare read records no session effect"
            (null (factSession (factsFor (StatementId 2) graph)))
        assertBool
            "the bare read stays out of the session chain"
            (not (has (StatementId 2) writeDeps))
        assertBool
            "ordinary dependencies still resolve"
            (has (StatementId 3) readDeps)
        assertBool
            "the assignment keeps its fence"
            (has (StatementId 1) (dependenciesFor (StatementId 2) fencedGraph))
    , testCase "PostgreSQL COPY FROM writes to relation and COPY TO reads from relation" $ do
        let copyFromSql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT PRIMARY KEY);"
                    , "COPY t FROM '/tmp/data.csv';"
                    , "SELECT * FROM t;"
                    ]
            copyToSql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT PRIMARY KEY);"
                    , "INSERT INTO t VALUES (1);"
                    , "COPY t TO '/tmp/data.csv';"
                    ]
        fromGraph <- analyzeParsed PostgreSQL copyFromSql
        toGraph <- analyzeParsed PostgreSQL copyToSql
        let fromDeps = dependenciesFor (StatementId 3) fromGraph
            toDeps = dependenciesFor (StatementId 3) toGraph
        assertBool
            "SELECT reads from COPY FROM"
            (has (StatementId 2) fromDeps)
        assertBool
            "COPY TO reads from INSERT"
            (has (StatementId 2) toDeps)
    , testCase "Shared type and domain paths retain late mutations but not unrelated objects" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TYPE mood AS ENUM ('a', 'b');"
                    , "CREATE DOMAIN measured AS mood;"
                    , "CREATE TYPE first_t AS (m measured);"
                    , "CREATE TYPE second_t AS (m measured);"
                    , "CREATE TYPE pair_t AS (a first_t, b second_t);"
                    , "CREATE DOMAIN bundle AS pair_t;"
                    , "CREATE TABLE demo (x bundle, y pair_t);"
                    , "ALTER TYPE mood ADD VALUE 'c';"
                    , "CREATE TYPE isolated AS (x INT);"
                    , "SELECT * FROM demo;"
                    , "SELECT NULL::bundle;"
                    , "SELECT NULL::pair_t;"
                    ]
        graph <- analyzeParsed PostgreSQL sql
        let deps i = dependenciesFor (StatementId i) graph
            ids = Set.fromList . map StatementId
        assertEqual "table roots" (ids [1 .. 8]) (deps 10)
        assertEqual "domain root" (ids ([1 .. 6] ++ [8])) (deps 11)
        assertEqual "type root" (ids ([1 .. 5] ++ [8])) (deps 12)
    , testCase "A cycle in a fuzz input terminates from either catalog root" $ do
        -- The analyzer also handles statements that the engine would reject.
        let sql =
                BSC.unlines
                    [ "CREATE TYPE node_t AS (x INT);"
                    , "CREATE DOMAIN wrapped AS node_t;"
                    , "ALTER TYPE node_t ADD ATTRIBUTE parent wrapped;"
                    , "SELECT NULL::wrapped;"
                    , "SELECT NULL::node_t;"
                    ]
            expected = Set.fromList (map StatementId [1 .. 3])
        graph <- analyzeParsed PostgreSQL sql
        assertEqual "domain root" expected (dependenciesFor (StatementId 4) graph)
        assertEqual "type root" expected (dependenciesFor (StatementId 5) graph)
    , testCase
        "Type, Domain, and Statistics model dependencies, ALTER/DROP cascade, and isolate unrelated tables"
        $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE unrelated (x INT);"
                        , "INSERT INTO unrelated VALUES (42);"
                        , "CREATE TYPE mood AS ENUM ('a', 'b');"
                        , "CREATE TYPE box_t AS (m mood, k INT);"
                        , "CREATE DOMAIN posint AS INT CHECK (VALUE > 0);"
                        , "CREATE TABLE t (id INT, b box_t, p posint);"
                        , "ALTER TYPE mood ADD VALUE 'c';"
                        , "ALTER TYPE box_t ADD ATTRIBUTE note TEXT;"
                        , "ALTER DOMAIN posint ADD CONSTRAINT small_chk CHECK (VALUE < 100);"
                        , "CREATE STATISTICS st_t ON id, p FROM t;"
                        , "ALTER STATISTICS st_t SET STATISTICS 200;"
                        , "COMMENT ON TYPE mood IS 'mood comment';"
                        , "COMMENT ON DOMAIN posint IS 'domain comment';"
                        , "COMMENT ON STATISTICS st_t IS 'stats comment';"
                        , "INSERT INTO t VALUES (1, ROW('a', 2, 'ok'), 5);"
                        , "SELECT x FROM unrelated;"
                        , "SELECT 'a'::mood;"
                        , "SELECT p FROM t;"
                        ]
            graph <- analyzeParsed PostgreSQL sql
            let unrelatedDeps = dependenciesFor (StatementId 16) graph
                castDeps = dependenciesFor (StatementId 17) graph
                queryTDeps = dependenciesFor (StatementId 18) graph
            -- Unrelated query must not retain any Type/Domain/Statistics/t statements or COMMENT ON barriers.
            mapM_
                ( \sid ->
                    assertBool
                        ("unrelated query unexpectedly depends on statement " <> show sid)
                        (not (has (StatementId sid) unrelatedDeps))
                )
                [3 .. 15]
            -- Type cast query retains CREATE TYPE mood + ALTER TYPE mood ADD VALUE + COMMENT ON TYPE mood,
            -- while excluding unrelated tables and Domain/Statistics statements.
            assertBool "cast retains CREATE TYPE mood" (has (StatementId 3) castDeps)
            assertBool "cast retains ALTER TYPE mood" (has (StatementId 7) castDeps)
            assertBool "cast retains COMMENT ON TYPE mood" (has (StatementId 12) castDeps)
            assertBool "cast excludes CREATE DOMAIN posint" (not (has (StatementId 5) castDeps))
            assertBool "cast excludes CREATE STATISTICS st_t" (not (has (StatementId 10) castDeps))
            -- Table query retains table, composite type, enum type, domain, and domain/type alters, plus INSERT.
            mapM_
                ( \sid ->
                    assertBool
                        ("table query missing expected dependency " <> show sid)
                        (has (StatementId sid) queryTDeps)
                )
                [3, 4, 5, 6, 7, 8, 9, 15]
            -- No global barriers anywhere across statements 1..18.
            mapM_
                ( \sid ->
                    let bs = factBarriers (factsFor (StatementId sid) graph)
                     in assertBool
                            ("unexpected global barrier on statement " <> show sid <> ": " <> show bs)
                            (all ((/= GlobalScope) . barrierScope) bs)
                )
                [1 .. 18]
    , testCase "single-target UPDATE writes inherited columns despite an incomplete local shape" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT,b INT);"
                    , "CREATE TABLE ch(x INT) INHERITS(p);"
                    , "INSERT INTO ch(x,k,b) VALUES(9,3,1);"
                    , "CREATE TABLE source(k INT,b INT);"
                    , "INSERT INTO source VALUES(3,7);"
                    , "UPDATE ch SET b=source.b FROM source WHERE ch.k=source.k;"
                    , "SELECT b FROM ch;"
                    ]
        let slice = backwardSliceFast 7 graph
        assertBool "the UPDATE writes the child, not the source's same-named column" (IntSet.member 6 slice)
        assertBool "the target update still uses its FROM input" (IntSet.member 5 slice)
        assertBool
            "an incomplete catalog shape does not require a fence"
            (not (graphHasGlobalBarrier graph))
    , testCase "single-target UPDATE writes CTAS columns after a known ALTER adds a column" $ do
        mapM_
            ( \dialect -> do
                graph <-
                    analyze dialect $
                        BSC.unlines
                            [ "CREATE TABLE base(k INT);"
                            , "INSERT INTO base VALUES(1);"
                            , "CREATE TABLE h AS SELECT * FROM base;"
                            , "ALTER TABLE h ADD COLUMN x INT;"
                            , "UPDATE h SET k=7;"
                            , "SELECT k FROM h;"
                            ]
                assertBool (show dialect) (IntSet.member 5 (backwardSliceFast 6 graph))
                assertBool "syntactically single target needs no scope fence" (not (graphHasGlobalBarrier graph))
            )
            [PostgreSQL, DuckDB]
    , testCase "PostgreSQL parent renames update child columns and stored view sources" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT,b INT);"
                    , "CREATE TABLE ch() INHERITS(p);"
                    , "INSERT INTO ch VALUES(3,1);"
                    , "UPDATE ch SET k=4;"
                    , "CREATE VIEW v AS SELECT k FROM ch;"
                    , "ALTER TABLE p RENAME COLUMN k TO moved;"
                    , "UPDATE ch SET b=2 WHERE moved=4;"
                    , "UPDATE ch SET moved=moved+1;"
                    , "SELECT v.k, ch.b FROM v,ch;"
                    ]
        let slice = backwardSliceFast 9 graph
        mapM_ (\sid -> assertBool (show sid) (IntSet.member sid slice)) [4, 6, 7, 8]
        assertBool
            "the view keeps its old output name and follows the renamed child input"
            (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL parent renames follow shared descendants without renaming unrelated parents" $ do
        let check setup = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            ( setup
                                ++ [ "ALTER TABLE p RENAME COLUMN k TO moved;"
                                   , "INSERT INTO ch(moved,b) VALUES(7,8);"
                                   , "SELECT moved,b FROM ch;"
                                   ]
                            )
                assertBool
                    ("rename retained: " <> show setup)
                    (IntSet.member (length setup + 1) (backwardSliceFast (length setup + 3) graph))
                assertBool "an unconflicted rename is not fenced" (not (graphHasGlobalBarrier graph))
        check
            [ "CREATE TABLE p(k INT,b INT);"
            , "CREATE TABLE alt(x INT);"
            , "CREATE TABLE ch() INHERITS(p,alt);"
            ]
        check
            [ "CREATE TABLE p(k INT,b INT);"
            , "CREATE TABLE l() INHERITS(p);"
            , "CREATE TABLE r() INHERITS(p);"
            , "CREATE TABLE ch() INHERITS(l,r);"
            ]
    , testCase "PostgreSQL rejected hierarchy renames are not simulated or discarded" $ do
        let check setup ddl = do
                graph <- analyze PostgreSQL $ BSC.unlines (setup ++ [ddl, "SELECT 42;"])
                assertBool (show ddl) (graphHasGlobalBarrier graph)
                assertBool
                    "the native rejection remains observable"
                    (IntSet.member (length setup + 1) (backwardSliceFast (length setup + 2) graph))
        check
            ["CREATE TABLE p(k INT);", "CREATE TABLE ch() INHERITS(p);"]
            "ALTER TABLE ONLY p RENAME COLUMN k TO moved;"
        check
            ["CREATE TABLE p(k INT);", "CREATE TABLE ch() INHERITS(p);"]
            "ALTER TABLE ch RENAME COLUMN k TO moved;"
        check
            ["CREATE TABLE p(k INT);", "CREATE TABLE ch(moved INT) INHERITS(p);"]
            "ALTER TABLE p RENAME COLUMN k TO moved;"
        check
            ["CREATE TABLE p(k INT);", "CREATE TABLE alt(k INT);", "CREATE TABLE ch() INHERITS(p,alt);"]
            "ALTER TABLE p RENAME COLUMN k TO moved;"
    , testCase "PostgreSQL recursive column changes remain visible to direct child queries" $ do
        let check ddl more = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            ( [ "CREATE TABLE p(k INT, b INT);"
                              , "CREATE TABLE ch() INHERITS(p);"
                              , "INSERT INTO ch VALUES (3,1);"
                              , ddl
                              ]
                                ++ more
                            )
                assertBool (show ddl) (IntSet.member 4 (backwardSliceFast (4 + length more) graph))
                assertBool
                    "simple inherited column changes are modeled without a barrier"
                    (not (graphHasGlobalBarrier graph))
        check "ALTER TABLE p ADD COLUMN v INT DEFAULT 7;" ["SELECT v FROM ch;"]
        check "ALTER TABLE p DROP COLUMN b;" ["SELECT * FROM ch;"]
        check "ALTER TABLE p ALTER COLUMN k TYPE BIGINT USING k+10;" ["SELECT k FROM ch;"]
        check
            "ALTER TABLE p ALTER COLUMN k SET DEFAULT 8;"
            ["INSERT INTO ch(b) VALUES (2);", "SELECT k FROM ch;"]
    , testCase "PostgreSQL inherited columns keep stored type candidates, not USING inputs" $ do
        let check decl change readSql keep = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            ( [ "CREATE TYPE mood AS ENUM ('a','c');"
                              , decl
                              , "CREATE TABLE ch() INHERITS(p);"
                              , "INSERT INTO ch VALUES ('a');"
                              ]
                                ++ change
                                ++ ["ALTER TYPE mood RENAME VALUE 'a' TO 'b';", readSql]
                            )
                let root = 6 + length change
                assertEqual (show change) keep (IntSet.member (root - 1) (backwardSliceFast root graph))
                assertBool "normal type mutations remain unfenced" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE p(k mood);" [] "SELECT k::TEXT FROM ch;" True
        check
            "CREATE TABLE p(k TEXT);"
            ["ALTER TABLE p ALTER COLUMN k TYPE mood USING k::mood;"]
            "SELECT k::TEXT FROM ch;"
            True
        check
            "CREATE TABLE p(k TEXT);"
            ["ALTER TABLE p ADD COLUMN x mood DEFAULT 'a';"]
            "SELECT x::TEXT FROM ch;"
            True
        check
            "CREATE TABLE p(k TEXT);"
            ["ALTER TABLE p ALTER COLUMN k TYPE TEXT USING (k::mood)::TEXT;"]
            "SELECT k::TEXT FROM ch;"
            False
    , testCase "PostgreSQL inherited column ALTER preserves descendant catalog failures and releases" $ do
        let check childObject ddl = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT,b INT);"
                            , "CREATE TABLE ch() INHERITS(p);"
                            , childObject
                            , ddl
                            , "SELECT 42;"
                            ]
                assertBool (show (childObject, ddl)) (graphHasGlobalBarrier graph)
                assertBool "opaque inherited change cannot disappear" (IntSet.member 4 (backwardSliceFast 5 graph))
        check "CREATE VIEW v AS SELECT k FROM ch;" "ALTER TABLE p DROP COLUMN k;"
        check "CREATE VIEW v AS SELECT k FROM ch;" "ALTER TABLE p ALTER COLUMN k TYPE BIGINT USING k+10;"
        check "CREATE INDEX ix ON ch(k);" "ALTER TABLE p DROP COLUMN k;"
    , testCase "PostgreSQL ONLY inherited column changes distinguish rejected and local cases" $ do
        let check ddl fenced = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT DEFAULT 7);"
                            , "CREATE TABLE ch() INHERITS(p);"
                            , ddl
                            , "SELECT * FROM ch;"
                            ]
                assertEqual (show ddl) fenced (graphHasGlobalBarrier graph)
                assertEqual (show ddl) fenced (IntSet.member 3 (backwardSliceFast 4 graph))
        check "ALTER TABLE ONLY p ADD COLUMN v INT DEFAULT 7;" True
        check "ALTER TABLE ONLY p ALTER COLUMN k TYPE BIGINT USING k+10;" True
        check "ALTER TABLE ONLY p DROP COLUMN k;" False
        check "ALTER TABLE ONLY p ALTER COLUMN k DROP DEFAULT;" False
    , testCase "PostgreSQL parent constraints affect direct writes to attached descendants" $ do
        let check parent child ddl insert = do
                graph <- analyze PostgreSQL (BSC.unlines [parent, child, ddl, insert, "SELECT k FROM ch;"])
                assertBool (show (parent, child, ddl)) (IntSet.member 3 (backwardSliceFast 5 graph))
                assertBool "modeled descendant dependency has no fence" (not (graphHasGlobalBarrier graph))
        check
            "CREATE TABLE p(k INT, CONSTRAINT c CHECK (k > 0));"
            "CREATE TABLE ch() INHERITS(p);"
            "ALTER TABLE p DROP CONSTRAINT c;"
            "INSERT INTO ch VALUES(-1);"
        check
            "CREATE TABLE p(k INT);"
            "CREATE TABLE ch() INHERITS(p);"
            "ALTER TABLE p ADD CONSTRAINT c CHECK (k > 0);"
            "INSERT INTO ch VALUES(-1);"
        check
            "CREATE TABLE p(k INT, CONSTRAINT c UNIQUE(k)) PARTITION BY RANGE(k);"
            "CREATE TABLE ch PARTITION OF p FOR VALUES FROM (-100) TO (100);"
            "ALTER TABLE p DROP CONSTRAINT c;"
            "INSERT INTO ch VALUES(1),(1);"
        check
            "CREATE TABLE p(k INT, b INT, CONSTRAINT c UNIQUE(k,b)) PARTITION BY RANGE(b);"
            "CREATE TABLE ch PARTITION OF p FOR VALUES FROM (-100) TO (100);"
            "ALTER TABLE ONLY p DROP CONSTRAINT c;"
            "INSERT INTO ch VALUES(1,1),(1,1);"
        check
            "CREATE TABLE p(k INT NOT NULL);"
            "CREATE TABLE ch() INHERITS(p);"
            "ALTER TABLE p ALTER COLUMN k DROP NOT NULL;"
            "INSERT INTO ch VALUES (NULL);"
    , testCase "PostgreSQL writes to partition leaves use ancestor FK bindings and later releases" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE lookup(k INT PRIMARY KEY);"
                    , "INSERT INTO lookup VALUES (1),(2);"
                    , "CREATE TABLE p(k INT, b INT, CONSTRAINT c FOREIGN KEY(k) REFERENCES lookup(k)) PARTITION BY RANGE(b);"
                    , "CREATE TABLE m PARTITION OF p FOR VALUES FROM (-100) TO (100) PARTITION BY RANGE(b);"
                    , "CREATE TABLE ch PARTITION OF m FOR VALUES FROM (-99) TO (99);"
                    , "INSERT INTO ch VALUES (1,1),(2,1);"
                    , "ALTER TABLE p DROP CONSTRAINT c;"
                    , "UPDATE ch SET k=-1 WHERE k=2;"
                    , "SELECT k FROM ch ORDER BY k;"
                    ]
        let slice = backwardSliceFast 9 graph
        assertBool "the earlier leaf insert needs rows checked by the original FK" (IntSet.member 2 slice)
        assertBool "the final leaf update needs the ancestor's release" (IntSet.member 7 slice)
        assertBool "a bound ancestor foreign key has no fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL detached partitions may keep their ancestor FK checks" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE lookup(k INT PRIMARY KEY);"
                    , "INSERT INTO lookup VALUES (1);"
                    , "CREATE TABLE p(k INT, b INT, CONSTRAINT c FOREIGN KEY(k) REFERENCES lookup(k)) PARTITION BY RANGE(b);"
                    , "CREATE TABLE ch PARTITION OF p FOR VALUES FROM (-99) TO (99);"
                    , "ALTER TABLE p DETACH PARTITION ch;"
                    , "ALTER TABLE p DROP CONSTRAINT c;"
                    , "INSERT INTO ch VALUES (1,1);"
                    , "SELECT k FROM ch;"
                    ]
        assertBool
            "detached FK ownership cannot be reconstructed from the attached graph"
            (graphHasGlobalBarrier graph)
        assertBool
            "the independent child still needs the referenced row"
            (IntSet.member 2 (backwardSliceFast 8 graph))
    , testCase "PostgreSQL ancestor constraint changes follow the right hierarchy only" $ do
        let statements parent ddl prefix =
                prefix
                    ++ [ parent
                       , "CREATE TABLE ch() INHERITS(p);"
                       , ddl
                       , "INSERT INTO ch VALUES (1),(1);"
                       , "SELECT k FROM ch;"
                       ]
            check parent ddl = do
                graph <- analyze PostgreSQL $ BSC.unlines (statements parent ddl [])
                assertBool
                    "child must not observe this parent-only change"
                    (not (IntSet.member 3 (backwardSliceFast 5 graph)))
                assertBool "the case does not require a fence" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE p(k INT, CONSTRAINT c UNIQUE(k));" "ALTER TABLE p DROP CONSTRAINT c;"
        check "CREATE TABLE p(k INT, CONSTRAINT c CHECK(k>0));" "ALTER TABLE ONLY p DROP CONSTRAINT c;"
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE p(k INT, CONSTRAINT c CHECK(k>0));"
                    , "CREATE TABLE m() INHERITS(p);"
                    , "CREATE TABLE ch() INHERITS(m);"
                    , "ALTER TABLE p DROP CONSTRAINT c;"
                    , "INSERT INTO ch VALUES (-1);"
                    , "SELECT k FROM ch;"
                    ]
        assertBool "live inheritance is transitive" (IntSet.member 4 (backwardSliceFast 6 graph))
        assertBool "a known transitive change has no fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL unresolved constraint drops distinguish IF EXISTS and inherited constraints" $ do
        let check setup ddl mustFence = do
                graph <- analyze PostgreSQL $ BSC.unlines (setup ++ [ddl, "SELECT 42;"])
                assertEqual (show ddl) mustFence (graphHasGlobalBarrier graph)
        check ["CREATE TABLE p(k INT);"] "ALTER TABLE p DROP CONSTRAINT absent;" True
        check ["CREATE TABLE p(k INT);"] "ALTER TABLE p DROP CONSTRAINT IF EXISTS absent;" False
        check
            [ "CREATE TABLE p(k INT, CONSTRAINT inherited CHECK(k>0));"
            , "CREATE TABLE ch() INHERITS(p);"
            ]
            "ALTER TABLE ch DROP CONSTRAINT IF EXISTS inherited;"
            True
        check
            [ "CREATE TABLE p(k INT, CONSTRAINT inherited CHECK(k>0));"
            , "CREATE TABLE ch(CONSTRAINT inherited CHECK(k>0)) INHERITS(p);"
            ]
            "ALTER TABLE ch DROP CONSTRAINT IF EXISTS inherited;"
            True
        check
            [ "CREATE TABLE p(k INT, CONSTRAINT inherited CHECK(k>0));"
            , "CREATE TABLE ch(CONSTRAINT local CHECK(k>1)) INHERITS(p);"
            ]
            "ALTER TABLE ch DROP CONSTRAINT IF EXISTS local;"
            False
        check
            [ "CREATE TABLE p(k INT, b INT) PARTITION BY RANGE(b);"
            , "CREATE TABLE ch PARTITION OF p FOR VALUES FROM(-99) TO (99);"
            ]
            "ALTER TABLE ONLY p ADD CONSTRAINT c CHECK(k>0);"
            True
    , testCase "PostgreSQL projected storage retains source types but not later source data" $ do
        let check ddl = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE mood AS ENUM ('a','c');"
                            , "CREATE TYPE other AS ENUM ('x','y');"
                            , "CREATE TABLE source(x mood, unused other);"
                            , "INSERT INTO source VALUES ('a','x');"
                            , ddl
                            , "UPDATE source SET x='c';"
                            , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                            , "ALTER TYPE other RENAME VALUE 'x' TO 'z';"
                            , "SELECT x::TEXT FROM holder;"
                            ]
                let slice = backwardSliceFast 9 graph
                assertBool (show ddl) (IntSet.member 7 slice && not (IntSet.member 6 slice))
                assertBool "binding uses existing known types" (not (graphHasGlobalBarrier graph))
                pure slice
        direct <- check "CREATE TABLE holder AS SELECT q.x FROM source AS q;"
        assertBool "an unprojected type is not a dependency" (not (IntSet.member 8 direct))
        _ <- check "SELECT x INTO holder FROM source;"
        _ <- check "CREATE TABLE holder AS SELECT * FROM source;"
        _ <- check "CREATE TABLE holder AS TABLE source;"
        pure ()
    , testCase "PostgreSQL projected storage does not infer a type through casts or set operations" $ do
        let check ddl = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE DOMAIN dt AS INT;"
                            , "CREATE TABLE source(x dt);"
                            , "INSERT INTO source VALUES (3);"
                            , ddl
                            , "ALTER DOMAIN dt RENAME TO other;"
                            , "SELECT pg_typeof(x)::TEXT FROM holder;"
                            ]
                assertBool (show ddl) (not (IntSet.member 5 (backwardSliceFast 6 graph)))
        check "CREATE TABLE holder AS SELECT x::INT AS x FROM source;"
        check "CREATE TABLE holder AS SELECT x FROM source UNION ALL SELECT 7;"
    , testCase "PostgreSQL projected row types respect table names shadowed by columns" $ do
        let check source expected = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ source
                            , "CREATE TABLE holder AS SELECT q AS x FROM source AS q;"
                            , "ALTER TABLE source ADD COLUMN spare INT;"
                            , "SELECT x::TEXT FROM holder;"
                            ]
                assertEqual (show source) expected (IntSet.member 3 (backwardSliceFast 4 graph))
                assertBool "row-vs-column binding is not a fence" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE source(k INT);" True
        check "CREATE TABLE source(k INT,q INT);" False
    , testCase "PostgreSQL dropping a projected type remains conservative" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TYPE mood AS ENUM ('a','c');"
                    , "CREATE TABLE source(x mood, k INT);"
                    , "INSERT INTO source VALUES ('a',7);"
                    , "CREATE TABLE holder AS SELECT source.x,source.k FROM source;"
                    , "DROP TYPE mood CASCADE;"
                    , "SELECT * FROM holder;"
                    ]
        assertBool
            "the type can remove a copied column even though the source is no longer read"
            (graphHasGlobalBarrier graph)
        assertBool "the original cascade is retained" (IntSet.member 5 (backwardSliceFast 6 graph))
    , testCase "ALTER TABLE preserves rejected column-list changes on a defined view" $ do
        let check dialect setup action = do
                graph <- analyze dialect (BSC.unlines (setup ++ ["ALTER TABLE v " <> action <> ";", "SELECT 42;"]))
                let root = length setup + 2
                assertBool (show (dialect, setup, action)) (graphHasGlobalBarrier graph)
                assertBool
                    "the original rejecting column change remains"
                    (IntSet.member (root - 1) (backwardSliceFast root graph))
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            check dialect ["CREATE VIEW v AS SELECT 7 AS k,8 AS spare;"] "ADD COLUMN other INT"
            check dialect ["CREATE VIEW v AS SELECT 7 AS k,8 AS spare;"] "DROP COLUMN spare"
            check dialect ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"] "ADD COLUMN x INT"
        check PostgreSQL ["CREATE MATERIALIZED VIEW v AS SELECT 7 AS k;"] "ADD COLUMN IF NOT EXISTS k INT"
        check PostgreSQL ["CREATE MATERIALIZED VIEW v AS SELECT 7 AS k;"] "DROP COLUMN IF EXISTS absent"
    , testCase "ALTER TABLE column-list check leaves valid table and supported view changes alone" $ do
        let check dialect setup cmd = do
                graph <- analyze dialect (BSC.unlines (setup ++ [cmd, "SELECT 42;"]))
                assertBool (show (dialect, setup, cmd)) (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            check dialect ["CREATE TABLE v(k INT);"] "ALTER TABLE v ADD COLUMN other INT;"
            check dialect ["CREATE TABLE v(k INT,spare INT);"] "ALTER TABLE v DROP COLUMN spare;"
            check
                dialect
                ["CREATE VIEW v AS SELECT 7 AS k;", "CREATE TEMP TABLE v(k INT);"]
                "ALTER TABLE v ADD COLUMN x INT;"
        check
            SQLite
            ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"]
            "ALTER TABLE main.v ADD COLUMN other INT;"
        check
            DuckDB
            ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"]
            "ALTER TABLE memory.main.v ADD COLUMN other INT;"
        check
            PostgreSQL
            ["CREATE TABLE v(k INT);", "CREATE TEMP VIEW v AS SELECT 7 AS k;"]
            "ALTER TABLE public.v ADD COLUMN other INT;"
        check DuckDB ["CREATE VIEW v AS SELECT 7 AS k;"] "ALTER TABLE v RENAME TO w;"
        check PostgreSQL ["CREATE VIEW v AS SELECT 7 AS k;"] "ALTER TABLE v RENAME COLUMN k TO m;"
        check PostgreSQL ["CREATE VIEW v AS SELECT 7 AS k;"] "ALTER TABLE v ALTER COLUMN k SET DEFAULT 8;"
        check PostgreSQL ["CREATE MATERIALIZED VIEW v AS SELECT 7 AS k;"] "ALTER TABLE v RENAME TO w;"
    , testCase "CREATE INDEX on a known ordinary view retains the rejection" $ do
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            let check sql = do
                    graph <- analyze dialect (BSC.unlines (sql ++ ["SELECT 42;"]))
                    let end = length sql
                    assertBool (show (dialect, sql)) (graphHasGlobalBarrier graph)
                    assertBool
                        "the rejecting CREATE INDEX is required"
                        (IntSet.member end (backwardSliceFast (end + 1) graph))
            check ["CREATE VIEW v AS SELECT 7 AS k;", "CREATE INDEX idx ON v(k);"]
            check
                [ "CREATE TABLE t(k INT);"
                , "CREATE INDEX idx ON t(k);"
                , "CREATE VIEW v AS SELECT 7 AS k;"
                , "CREATE INDEX IF NOT EXISTS idx ON v(k);"
                ]
            check
                [ "CREATE TABLE v(k INT);"
                , "CREATE TEMP VIEW v AS SELECT 7 AS k;"
                , "CREATE UNIQUE INDEX idx ON v(k);"
                ]
    , testCase "CREATE INDEX does not reject a table or a PostgreSQL materialized view" $ do
        let check dialect sql = do
                graph <- analyze dialect (BSC.unlines (sql ++ ["SELECT 42;"]))
                assertBool (show (dialect, sql)) (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            check dialect ["CREATE TABLE v(k INT);", "CREATE INDEX idx ON v(k);"]
            check
                dialect
                [ "CREATE VIEW v AS SELECT 7 AS k;"
                , "CREATE TEMP TABLE v(k INT);"
                , "CREATE INDEX idx ON v(k);"
                ]
        check
            PostgreSQL
            [ "CREATE MATERIALIZED VIEW v AS SELECT 7 AS k WITH NO DATA;"
            , "CREATE INDEX idx ON v(k);"
            ]
    , testCase "a required qualified DROP retains an immediately repeated missing-object error" $ do
        let check dialect decl name noun = do
                let dropSql = "DROP " <> noun <> " " <> name <> ";"
                    sql = BSC.unlines [decl, dropSql, dropSql, "SELECT 42;"]
                graph <- analyze dialect sql
                assertBool (show (dialect, decl)) (graphHasGlobalBarrier graph)
                let slice = backwardSliceFast 4 graph
                assertBool
                    "the second DROP, preceding release and original definition survive"
                    (IntSet.member 1 slice && IntSet.member 2 slice && IntSet.member 3 slice)
        forM_ [(SQLite, "main.a"), (DuckDB, "memory.main.a"), (PostgreSQL, "public.a")] $ \(dialect, name) -> do
            check dialect ("CREATE TABLE " <> name <> "(k INT);") name "TABLE"
            check dialect ("CREATE VIEW " <> name <> " AS SELECT 7 AS k;") name "VIEW"
        check
            PostgreSQL
            "CREATE MATERIALIZED VIEW public.a AS SELECT 7 AS k;"
            "public.a"
            "MATERIALIZED VIEW"
        check SQLite "CREATE TEMP TABLE a(k INT);" "temp.a" "TABLE"
        check DuckDB "CREATE TEMP TABLE a(k INT);" "temp.main.a" "TABLE"
        check PostgreSQL "CREATE TEMP TABLE a(k INT);" "pg_temp.a" "TABLE"
    , testCase "known DROP release does not reject IF EXISTS or an occupied slot" $ do
        forM_ [(SQLite, "main.a"), (DuckDB, "memory.main.a"), (PostgreSQL, "public.a")] $ \(dialect, name) -> do
            let decl = "CREATE TABLE " <> name <> "(k INT);"
                dropSql = "DROP TABLE " <> name <> ";"
                noOp = "DROP TABLE IF EXISTS " <> name <> ";"
                cases =
                    [ [decl, dropSql, noOp, "SELECT 42;"]
                    , [decl, dropSql, decl, dropSql, "SELECT 42;"]
                    , [decl, "BEGIN;", dropSql, "ROLLBACK;", dropSql, "SELECT 42;"]
                    ]
            forM_ cases $ \sql -> do
                graph <- analyze dialect (BSC.unlines sql)
                assertBool (show (dialect, sql)) (not (graphHasGlobalBarrier graph))
    , testCase "a bare repeated DROP can fall through to an existing namesake" $ do
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            graph <-
                analyze dialect $
                    BSC.unlines
                        [ "CREATE TABLE a(k INT);"
                        , "CREATE TEMP TABLE a(k INT);"
                        , "DROP TABLE a;"
                        , "DROP TABLE a;"
                        , "SELECT 42;"
                        ]
            assertBool (show dialect) (not (graphHasGlobalBarrier graph))
    , testCase "DROP relation preserves a known wrong-kind rejection with or without IF EXISTS" $ do
        let check dialect definition verb = do
                forM_ ["", " IF EXISTS"] $ \optional -> do
                    let dropSql = "DROP " <> verb <> optional <> " a;"
                    graph <- analyze dialect (BSC.unlines [definition, dropSql, "SELECT 42;"])
                    assertBool (show (dialect, dropSql)) (graphHasGlobalBarrier graph)
                    let slice = backwardSliceFast 3 graph
                    assertBool
                        "the rejecting DROP and its occupant survive"
                        (IntSet.member 1 slice && IntSet.member 2 slice)
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            check dialect "CREATE TABLE a(k INT);" "VIEW"
            check dialect "CREATE VIEW a AS SELECT 7 AS k;" "TABLE"
        check PostgreSQL "CREATE MATERIALIZED VIEW a AS SELECT 7 AS k;" "VIEW"
        check PostgreSQL "CREATE VIEW a AS SELECT 7 AS k;" "MATERIALIZED VIEW"
    , testCase "DROP relation kind follows the resolved namespace rather than another namesake" $ do
        let check dialect permanent = do
                let setup = ["CREATE VIEW a AS SELECT 7 AS k;", "CREATE TEMP TABLE a(k INT);"]
                    query name = BSC.unlines (setup ++ ["DROP VIEW IF EXISTS " <> name <> ";", "SELECT 42;"])
                wrong <- analyze dialect (query "a")
                right <- analyze dialect (query permanent)
                assertBool "the wrong-kind nearer object causes the rejection" (graphHasGlobalBarrier wrong)
                assertBool "explicitly dropping the correct view does not fence" (not (graphHasGlobalBarrier right))
                assertBool
                    "the valid DROP is irrelevant to the independent root"
                    (IntSet.notMember 3 (backwardSliceFast 4 right))
        check SQLite "main.a"
        check DuckDB "memory.main.a"
        check PostgreSQL "public.a"
    , testCase "DROP relation kind does not infer rejections from missing names or other namespaces" $ do
        forM_ [SQLite, DuckDB] $ \dialect -> do
            graph <-
                analyze dialect $
                    BSC.unlines
                        [ "CREATE TABLE base(k INT);"
                        , "CREATE INDEX idx ON base(k);"
                        , "DROP VIEW IF EXISTS idx;"
                        , "DROP VIEW IF EXISTS missing;"
                        , "SELECT 42;"
                        ]
            assertBool
                "no relation of either name is known to reject DROP VIEW"
                (not (graphHasGlobalBarrier graph))
            assertBool
                "reference-only metadata stays removable"
                (backwardSliceFast 5 graph == IntSet.singleton 5)
        pg <- analyze PostgreSQL (BSC.unlines ["DROP VIEW IF EXISTS missing;", "SELECT 42;"])
        assertBool "an unknown IF EXISTS target need not fence" (not (graphHasGlobalBarrier pg))
    , testCase "PostgreSQL a multi-target DROP keeps its wrong-kind error" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE VIEW v AS SELECT 7 AS k;"
                    , "CREATE TABLE a(k INT);"
                    , "DROP VIEW IF EXISTS v,a;"
                    , "SELECT 42;"
                    ]
        assertBool
            "the invalid batch is fenced before applying a valid prefix"
            (graphHasGlobalBarrier graph)
        assertBool "the original rejecting batch survives" (IntSet.member 3 (backwardSliceFast 4 graph))
    , testCase "PostgreSQL qualified join outputs keep declared types in snapshots" $ do
        let check materialize = do
                let sql =
                        [ "CREATE TYPE mood AS ENUM ('a','c');"
                        , "CREATE TABLE t(x mood,k INT);"
                        , "CREATE TABLE u(k INT);"
                        , "INSERT INTO t VALUES('a',7);"
                        , "INSERT INTO u VALUES(7);"
                        ]
                            ++ materialize
                            ++ [ "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                               , "SELECT x::TEXT FROM snap;"
                               ]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let root = length sql
                assertBool (show materialize) (IntSet.member (root - 1) (backwardSliceFast root graph))
                assertBool "an identified field need not fence" (not (graphHasGlobalBarrier graph))
        check ["CREATE TABLE snap AS SELECT x1.x FROM t AS x1 JOIN u AS x2 ON x1.k=x2.k;"]
        check ["SELECT t.x INTO snap FROM t JOIN u USING(k);"]
        check ["CREATE TABLE snap AS SELECT t.x FROM t,u;"]
        check
            [ "CREATE VIEW v AS SELECT r.x FROM u AS l LEFT JOIN t AS r ON l.k=r.k;"
            , "CREATE TABLE snap AS SELECT x FROM v;"
            ]
    , testCase "PostgreSQL a qualified join output type is not guessed through positional aliases" $ do
        let check query = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE mood AS ENUM ('a','c');"
                            , "CREATE TABLE t(x mood,k INT);"
                            , "CREATE TABLE u(k INT);"
                            , "INSERT INTO t VALUES('a',7);"
                            , "INSERT INTO u VALUES(7);"
                            , query
                            , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                            , "SELECT x::TEXT FROM snap;"
                            ]
                assertBool (show query) (IntSet.notMember 7 (backwardSliceFast 8 graph))
                assertBool "unproved output types do not require a fence" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE snap AS SELECT a.x FROM t AS a(k,x) CROSS JOIN u;"
        check "CREATE TABLE snap AS SELECT a.x::TEXT AS x FROM t AS a JOIN u ON a.k=u.k;"
    , testCase "PostgreSQL a whole source projection keeps known storage types by name" $ do
        let check setup copy = do
                let sql =
                        [ "CREATE TYPE mood AS ENUM ('a','c');"
                        , "CREATE TABLE source(x mood,k INT);"
                        , "INSERT INTO source VALUES('a',7);"
                        ]
                            ++ setup
                            ++ [ copy
                               , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                               , "SELECT x::TEXT FROM snap;"
                               ]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let root = length sql
                assertBool (show setup) (IntSet.member (root - 1) (backwardSliceFast root graph))
                assertBool "keeping a known type does not fence" (not (graphHasGlobalBarrier graph))
        check ["CREATE TABLE base AS SELECT * FROM source;"] "CREATE TABLE snap AS SELECT x FROM base;"
        check ["CREATE TABLE base AS SELECT s.* FROM source AS s;"] "SELECT x INTO snap FROM base;"
        check ["CREATE TABLE base AS TABLE source;"] "CREATE TABLE snap AS SELECT x FROM base;"
        check ["SELECT * INTO base FROM source;"] "CREATE TABLE snap AS SELECT x FROM base;"
        check
            ["CREATE VIEW v AS SELECT * FROM source;", "CREATE TABLE base AS SELECT v.* FROM v;"]
            "CREATE TABLE snap AS SELECT x FROM base;"
    , testCase "PostgreSQL star copies do not guess output names through aliases or further slots" $ do
        let check definition use = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE mood AS ENUM ('a','c');"
                            , "CREATE TABLE source(x mood,k INT);"
                            , "INSERT INTO source VALUES('a',7);"
                            , definition
                            , use
                            , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                            , "SELECT val FROM snap;"
                            ]
                assertBool (show definition) (IntSet.notMember 6 (backwardSliceFast 7 graph))
                assertBool "unproved field names do not fence" (not (graphHasGlobalBarrier graph))
        check
            "CREATE TABLE base(k,x) AS SELECT * FROM source;"
            "CREATE TABLE snap AS SELECT x AS val FROM base;"
        check
            "CREATE VIEW base(k,x) AS SELECT * FROM source;"
            "CREATE TABLE snap AS SELECT x AS val FROM base;"
        check
            "CREATE TABLE base AS SELECT *,42 AS spare FROM source;"
            "SELECT spare AS val INTO snap FROM base;"
    , testCase "PostgreSQL a preserved star field shadows its range name" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TYPE mood AS ENUM ('a','c');"
                    , "CREATE TABLE source(x mood,k INT);"
                    , "INSERT INTO source VALUES('a',7);"
                    , "CREATE TABLE base AS SELECT * FROM source;"
                    , "CREATE TABLE snap AS SELECT x AS val FROM base AS x;"
                    , "ALTER TABLE base ADD COLUMN other INT;"
                    , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                    , "SELECT val::TEXT FROM snap;"
                    ]
        let slice = backwardSliceFast 8 graph
        assertBool "the bound field type still changes" (IntSet.member 7 slice)
        assertBool "a bound field does not copy the range's row type" (IntSet.notMember 6 slice)
        assertBool "the typed field shadows the range without a fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL copied named CTAS column keeps only its chosen type" $ do
        let check materialize intermediate = do
                let sql =
                        [ "CREATE TYPE mood AS ENUM ('a','c');"
                        , "CREATE TYPE spare AS ENUM ('a','d');"
                        , materialize
                        ]
                            ++ intermediate
                            ++ [ "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                               , "ALTER TYPE spare RENAME VALUE 'a' TO 'z';"
                               , "SELECT x::TEXT FROM snap;"
                               ]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let root = length sql
                    slice = backwardSliceFast root graph
                assertBool "the copied enum label changes" (IntSet.member (root - 2) slice)
                assertBool "a non-selected output type is not copied" (IntSet.notMember (root - 1) slice)
                assertBool "the named materialized type does not fence" (not (graphHasGlobalBarrier graph))
        check
            "CREATE TABLE base AS SELECT 'a'::mood AS x,'a'::spare AS y;"
            ["CREATE TABLE snap AS SELECT x FROM base;"]
        check
            "CREATE TABLE base(x,y) AS SELECT 'a'::mood,'a'::spare;"
            ["CREATE VIEW v AS SELECT x,y FROM base;", "SELECT x INTO snap FROM v;"]
        check
            "SELECT 'a'::mood AS x,'a'::spare AS y INTO base;"
            ["CREATE TABLE snap AS SELECT x FROM base;"]
    , testCase "PostgreSQL materialized output type follows a named column rename" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE DOMAIN amount AS INT CHECK(VALUE>0);"
                    , "CREATE TABLE base AS SELECT 42::amount AS old,7 AS spare;"
                    , "ALTER TABLE base RENAME COLUMN old TO kept;"
                    , "SELECT kept INTO snap FROM base;"
                    , "DELETE FROM base;"
                    , "ALTER DOMAIN amount RENAME TO price;"
                    , "SELECT pg_typeof(kept)::TEXT FROM snap;"
                    ]
        let slice = backwardSliceFast 7 graph
        assertBool "the copied field still changes type name" (IntSet.member 6 slice)
        assertBool "the copied value no longer sees source deletions" (IntSet.notMember 5 slice)
        assertBool "the renamed column type does not fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL view output types survive CTAS and SELECT INTO" $ do
        let check setup copy = do
                let sql =
                        ["CREATE TYPE mood AS ENUM ('a','c');"]
                            ++ setup
                            ++ [ copy
                               , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                               , "SELECT x::TEXT FROM snap;"
                               ]
                graph <- analyze PostgreSQL (BSC.unlines sql)
                let root = length sql
                assertBool (show setup) (IntSet.member (root - 1) (backwardSliceFast root graph))
                assertBool "the typed view output does not fence" (not (graphHasGlobalBarrier graph))
        check ["CREATE VIEW v AS SELECT ('a'::mood) AS x;"] "CREATE TABLE snap AS SELECT x FROM v;"
        check ["CREATE MATERIALIZED VIEW v(x) AS SELECT ('a'::mood);"] "SELECT x INTO snap FROM v;"
        check
            [ "CREATE TABLE source(x mood, spare INT);"
            , "INSERT INTO source VALUES('a',7);"
            , "CREATE VIEW v AS SELECT source.x AS x FROM source;"
            , "CREATE VIEW outer_v(y) AS SELECT x FROM v;"
            , "ALTER VIEW outer_v RENAME COLUMN y TO x;"
            ]
            "CREATE TABLE snap AS SELECT * FROM outer_v;"
    , testCase "PostgreSQL replacement cannot silently change a known view output type" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE DOMAIN amount AS INT CHECK (VALUE>0);"
                    , "CREATE VIEW v AS SELECT 42::amount AS x;"
                    , "CREATE OR REPLACE VIEW v AS SELECT CASE WHEN TRUE THEN 42::amount ELSE 11::amount END AS x;"
                    , "CREATE TABLE snap AS SELECT v.x FROM v;"
                    , "ALTER DOMAIN amount RENAME TO price;"
                    , "SELECT pg_typeof(x)::TEXT FROM snap;"
                    ]
        assertBool
            "replacement retained the same output domain"
            (IntSet.member 5 (backwardSliceFast 6 graph))
        assertBool "the stable domain does not fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL view casts outside the copied projection are not storage types" $ do
        let check definition = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE mood AS ENUM ('a','c');"
                            , definition
                            , "CREATE TABLE snap AS SELECT k FROM v;"
                            , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                            , "SELECT k FROM snap;"
                            ]
                assertBool (show definition) (not (IntSet.member 4 (backwardSliceFast 5 graph)))
                assertBool "a non-output type does not fence" (not (graphHasGlobalBarrier graph))
        check "CREATE VIEW v AS SELECT 'a'::mood AS x,17 AS k;"
        check "CREATE VIEW v AS SELECT 17 AS k WHERE 'a'::mood <> 'c'::mood;"
        check "CREATE VIEW v AS SELECT ('a'::mood)::TEXT AS k;"
    , testCase "PostgreSQL materialized query outputs retain live cast types" $ do
        let check materialize = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            [ "CREATE TYPE mood AS ENUM ('a','c');"
                            , "CREATE TYPE unused AS ENUM ('u');"
                            , materialize
                            , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                            , "ALTER TYPE unused RENAME VALUE 'u' TO 'v';"
                            , "SELECT x::TEXT FROM t;"
                            ]
                let slice = backwardSliceFast 6 graph
                assertBool (show materialize) (IntSet.member 4 slice && not (IntSet.member 5 slice))
                assertBool "ordinary type mutations remain unfenced" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE t AS SELECT 'a'::mood AS x;"
        check "SELECT CAST('a' AS mood) AS x INTO t;"
        check "CREATE TABLE t(x) AS SELECT ('a'::mood);"
    , testCase "PostgreSQL materialized casts distinguish nested and skipped inputs from output types" $ do
        let check materialize = do
                graph <-
                    analyze PostgreSQL $
                        BSC.unlines
                            ( ["CREATE TYPE mood AS ENUM ('a','c');"]
                                ++ materialize
                                ++ ["ALTER TYPE mood RENAME VALUE 'a' TO 'b';", "SELECT x::TEXT FROM t;"]
                            )
                let root = length materialize + 3
                assertBool (show materialize) (not (IntSet.member (root - 1) (backwardSliceFast root graph)))
                assertBool "an input-only cast must not fence" (not (graphHasGlobalBarrier graph))
        check ["CREATE TABLE t AS SELECT ('a'::mood)::TEXT AS x;"]
        check
            [ "CREATE TABLE t AS SELECT 'ready'::TEXT AS x;"
            , "CREATE TABLE IF NOT EXISTS t AS SELECT 'a'::mood AS x;"
            ]
    , testCase "PostgreSQL saves a materialized domain's binding across rename" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE DOMAIN pos AS INT CHECK (VALUE>0);"
                    , "CREATE TABLE t AS SELECT 42::pos AS x;"
                    , "ALTER DOMAIN pos RENAME TO positive;"
                    , "SELECT pg_typeof(x)::TEXT FROM t;"
                    ]
        assertBool
            "the stored domain identity follows its rename"
            (IntSet.member 3 (backwardSliceFast 4 graph))
        assertBool "the binding does not require a fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL conservatively guards native cascades through materialized type candidates" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TYPE mood AS ENUM ('a','c');"
                    , "CREATE DOMAIN dm AS mood;"
                    , "CREATE TABLE t AS SELECT 'a'::dm AS x, 7 AS k;"
                    , "DROP TYPE mood CASCADE;"
                    , "SELECT * FROM t;"
                    ]
        assertBool "an enum cascade can drop a column typed by its domain" (graphHasGlobalBarrier graph)
        assertBool
            "the result must not regain the dropped column"
            (IntSet.member 4 (backwardSliceFast 5 graph))
    , testCase "PostgreSQL LIKE copies a materialized output type without rebinding to its source" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TYPE mood AS ENUM ('a','c');"
                    , "CREATE TABLE source AS SELECT 'a'::mood AS x;"
                    , "CREATE TABLE copy(LIKE source);"
                    , "DROP TABLE source;"
                    , "INSERT INTO copy VALUES ('a');"
                    , "ALTER TYPE mood RENAME VALUE 'a' TO 'b';"
                    , "SELECT x::TEXT FROM copy;"
                    ]
        let slice = backwardSliceFast 7 graph
        assertBool "the materialized type still changes after the source is gone" (IntSet.member 6 slice)
        assertBool
            "unused source release is not a prerequisite for reading the copy"
            (not (IntSet.member 4 slice))
        assertBool "the copy has no opaque type effect" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL materialized row casts retain schema changes but not later source writes" $ do
        graph <-
            analyze PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE base(k INT);"
                    , "CREATE TABLE t AS SELECT ROW(1)::base AS x;"
                    , "ALTER TABLE base ADD COLUMN unused INT;"
                    , "INSERT INTO base VALUES(4, 9);"
                    , "SELECT x::TEXT FROM t;"
                    ]
        let slice = backwardSliceFast 5 graph
        assertBool "the captured row type has a live shape" (IntSet.member 3 slice)
        assertBool "the captured row value is not a live table read" (not (IntSet.member 4 slice))
        assertBool
            "a live shape and a frozen value are modeled separately"
            (not (graphHasGlobalBarrier graph))
    , testCase
        "DROP TYPE/DOMAIN CASCADE and RESTRICT, column drops, and rollback preserve catalog invariants"
        $ do
            let cascadeSql =
                    BSC.unlines
                        [ "CREATE TYPE t_base AS ENUM ('x');"
                        , "CREATE DOMAIN d_dom AS t_base;"
                        , "CREATE TABLE holder (v d_dom, keep INT);"
                        , "CREATE STATISTICS st_v ON v FROM holder;"
                        , "DROP TYPE t_base CASCADE;"
                        , "CREATE TABLE after_drop (z INT);"
                        , "SELECT z FROM after_drop;"
                        ]
                colDropSql =
                    BSC.unlines
                        [ "CREATE TYPE dep_t AS ENUM ('x');"
                        , "CREATE TABLE t (a INT, b dep_t);"
                        , "CREATE STATISTICS st_b ON b FROM t;"
                        , "ALTER TABLE t DROP COLUMN b CASCADE;"
                        , "SELECT a FROM t;"
                        ]
                rollbackSql =
                    BSC.unlines
                        [ "CREATE TYPE perm_t AS ENUM ('a');"
                        , "BEGIN;"
                        , "CREATE TYPE rolled_t AS ENUM ('b');"
                        , "CREATE DOMAIN rolled_d AS INT;"
                        , "CREATE TABLE tx_tbl (x INT);"
                        , "CREATE STATISTICS rolled_s ON x FROM tx_tbl;"
                        , "ROLLBACK;"
                        , "SELECT 'a'::perm_t;"
                        ]
            gCasc <- analyzeParsed PostgreSQL cascadeSql
            let cascDropDeps = dependenciesFor (StatementId 5) gCasc
                afterDropDeps = dependenciesFor (StatementId 7) gCasc
            assertBool "DROP TYPE CASCADE sees domain depending on type" (has (StatementId 2) cascDropDeps)
            assertBool "DROP TYPE CASCADE sees holder table" (has (StatementId 3) cascDropDeps)
            assertBool
                "post-drop independent query ignores dropped chain"
                (not (has (StatementId 5) afterDropDeps))
            gCol <- analyzeParsed PostgreSQL colDropSql
            let selA = dependenciesFor (StatementId 5) gCol
            assertBool
                "DROP COLUMN b CASCADE drops b and st_b without fencing SELECT a"
                (has (StatementId 4) selA)
            gRb <- analyzeParsed PostgreSQL rollbackSql
            let selPerm = dependenciesFor (StatementId 8) gRb
            assertBool
                "rolled back Type/Domain/Statistics do not leak into subsequent cast"
                (has (StatementId 1) selPerm)
            assertBool "rolled back CREATE TYPE excluded after ROLLBACK" (not (has (StatementId 3) selPerm))
            assertBool "rolled back CREATE DOMAIN excluded after ROLLBACK" (not (has (StatementId 4) selPerm))
            assertBool
                "rolled back CREATE STATISTICS excluded after ROLLBACK"
                (not (has (StatementId 6) selPerm))
    , testCase
        "non-type ALTER COLUMN actions preserve Type and Domain dependencies across DROP RESTRICT and CASCADE"
        $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TYPE keep_enum AS ENUM ('a', 'b');"
                        , "CREATE DOMAIN keep_dom AS INT CHECK (VALUE > 0);"
                        , "CREATE TABLE alt_tbl (c_enum keep_enum, c_dom keep_dom, keep INT);"
                        , "ALTER TABLE alt_tbl ALTER COLUMN c_enum SET DEFAULT 'a', ALTER COLUMN c_dom SET NOT NULL;"
                        , "ALTER TABLE alt_tbl ALTER COLUMN c_dom DROP DEFAULT;"
                        , "DROP TYPE keep_enum RESTRICT;"
                        , "DROP DOMAIN keep_dom RESTRICT;"
                        , "SELECT 'a'::keep_enum, 1::keep_dom;"
                        , "DROP TYPE keep_enum CASCADE;"
                        , "DROP DOMAIN keep_dom CASCADE;"
                        ]
            graph <- analyzeParsed PostgreSQL sql
            let selAfterRestrict = dependenciesFor (StatementId 8) graph
                dropTypeCasc = dependenciesFor (StatementId 9) graph
                dropDomCasc = dependenciesFor (StatementId 10) graph
            assertBool
                "DROP TYPE RESTRICT blocked after ALTER COLUMN SET DEFAULT keeps CREATE TYPE active"
                (has (StatementId 1) selAfterRestrict)
            assertBool
                "DROP DOMAIN RESTRICT blocked after ALTER COLUMN SET NOT NULL / DROP DEFAULT keeps CREATE DOMAIN active"
                (has (StatementId 2) selAfterRestrict)
            assertBool
                "DROP TYPE CASCADE still depends on table after ALTER COLUMN SET DEFAULT"
                (has (StatementId 3) dropTypeCasc)
            assertBool
                "DROP DOMAIN CASCADE still depends on table after ALTER COLUMN SET NOT NULL / DROP DEFAULT"
                (has (StatementId 3) dropDomCasc)
    ]
