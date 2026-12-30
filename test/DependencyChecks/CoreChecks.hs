module DependencyChecks.CoreChecks (checks) where

import Control.Monad (forM_, when)
import Data.ByteString.Char8 qualified as BSC
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import DependencyChecks.Support (
    analyze,
    analyzeParsed,
    analyzeWith,
    defaultSessionInit,
    definedColumns,
    dependenciesFor,
    factsFor,
    has,
    hasRead,
    hasStatementRead,
    hasWrite,
    isTruncateKind,
    objectName,
    opsFor,
    readSources,
    readsFor,
    ref,
    renamesFor,
    tableDefinition,
    writesFor,
 )
import Occam.Core (
    AlterChange (..),
    AlterTable (..),
    BarrierScope (..),
    BeginPolicy (..),
    CatalogOp (..),
    ColumnAlteration (SetColumnStatistics),
    ColumnDef (..),
    ColumnDefault (NoColumnDefault),
    ConflictAction (..),
    Constraint (..),
    ConstraintValidity (..),
    DataWrite (..),
    DmlOutput (..),
    ForeignKey (..),
    Ident (..),
    IndexDef (..),
    IndexRef (..),
    IndexSchemaPlacement (..),
    IndexShape (..),
    MergeArm (..),
    ReadFact (..),
    ReadMode (..),
    RenameOp (..),
    RenamePlacement (..),
    RenameSourceRequirement (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    StatementId (..),
    TableDef (..),
    TableRollbackPolicy (RollbackDefinitionAndRows),
    TriggerBody (..),
    TriggerCreateMode (NewTrigger),
    TriggerDef (..),
    TriggerEvent (..),
    TriggerRef (..),
    TriggerTiming (..),
    TxEffect (..),
    WriteKind (..),
 )
import Occam.Dependency (DependencyGraph (..), analyzeStatements, buildGraph, planMySQLAlterColumns)
import Occam.Facts (StatementFacts (factSemantics))
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    ServerConfig (..),
    StatementUnit (..),
    defaultParseOptions,
    parseSQL,
 )
import Occam.Slicer (backwardSlice)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import TestSupport (emptySemanticFacts)

checks :: [TestTree]
checks =
    [ testCase "SQLite INDEXED BY retains index creation in the query's dependency closure" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t(a INT);"
                    , "CREATE INDEX i ON t(a);"
                    , "CREATE TABLE unrelated(a INT);"
                    , "SELECT a FROM t INDEXED BY i;"
                    ]
        graph <- analyzeWith (defaultParseOptions SQLite) sql
        assertBool
            "required index is a dependency"
            (has (StatementId 2) (dependenciesFor (StatementId 4) graph))
        assertBool
            "unrelated table does not become a dependency"
            (not (has (StatementId 3) (dependenciesFor (StatementId 4) graph)))
    , testCase "schema collisions and quoted PostgreSQL identities stay distinct" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE sales.\"Order.Item\" (id INT);"
                    , "CREATE TABLE archive.\"Order.Item\" (id INT);"
                    , "SELECT * FROM sales.\"Order.Item\";"
                    , "SELECT * FROM sales.\"order.item\";"
                    , "CREATE TABLE alpha.items (id INT);"
                    , "CREATE TABLE beta.items (id INT);"
                    , "SELECT * FROM items;"
                    , "SELECT * FROM alpha.items;"
                    ]
        graph <- analyze PostgreSQL sql
        let readDeps = dependenciesFor (StatementId 3) graph
            wrongCaseReads = dependenciesFor (StatementId 4) graph
            unqualifiedReads = dependenciesFor (StatementId 7) graph
            qualifiedReads = dependenciesFor (StatementId 8) graph
        assertBool
            "quoted dots stay inside one identifier and quoted PostgreSQL case is preserved"
            (isJust (tableDefinition ["sales", "Order.Item"] (opsFor (StatementId 1) graph)))
        assertBool
            "qualified read depends on only its schema's table"
            (has (StatementId 1) readDeps && not (has (StatementId 2) readDeps))
        assertBool
            "quoted case mismatch does not bind to the stored object"
            (not (has (StatementId 1) wrongCaseReads))
        assertBool
            "unknown search_path conservatively includes both schemas"
            (has (StatementId 5) unqualifiedReads && has (StatementId 6) unqualifiedReads)
        assertBool
            "qualified read excludes the colliding schema"
            (has (StatementId 5) qualifiedReads && not (has (StatementId 6) qualifiedReads))
    , testCase "PostgreSQL UTF-8 column names do not share a write frontier" $ do
        graph <-
            analyzeParsed PostgreSQL $
                encodeUtf8 $
                    T.unlines
                        [ "CREATE TABLE t(Ä INT, ä INT);"
                        , "INSERT INTO t VALUES(1, 2);"
                        , "UPDATE t SET Ä = 7;"
                        , "UPDATE t SET ä = 8;"
                        , "SELECT Ä FROM t;"
                        ]
        let deps = backwardSlice (StatementId 5) graph
        assertBool "the selected column retains its own write" (has (StatementId 3) deps)
        assertBool "a different non-ASCII column stays removable" (not (has (StatementId 4) deps))
        assertBool "the distinction does not need a barrier" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL UTF-8 with quoted and unquoted spellings binds one table" $ do
        graph <-
            analyzeParsed PostgreSQL $
                encodeUtf8 $
                    T.unlines
                        [ "CREATE TABLE ÄDoc(k INT);"
                        , "INSERT INTO ÄDOC VALUES(1);"
                        , "UPDATE \"Ädoc\" SET k = 7;"
                        , "CREATE VIEW v AS SELECT k FROM ÄDOC;"
                        , "SELECT k FROM v;"
                        ]
        let deps = backwardSlice (StatementId 5) graph
        assertBool "quoted and unquoted spellings agree after ASCII fold" (has (StatementId 3) deps)
        assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL binds long UTF-8 names through the clipped catalog spelling" $ do
        let prefix = T.replicate 62 "a"
            name = prefix <> "Äsuffix"
        graph <-
            analyzeParsed PostgreSQL $
                encodeUtf8 $
                    T.unlines
                        [ "CREATE TABLE " <> name <> "(k INT);"
                        , "INSERT INTO " <> name <> " VALUES(1);"
                        , "UPDATE \"" <> prefix <> "\" SET k = 7;"
                        , "SELECT k FROM " <> prefix <> ";"
                        ]
        let deps = backwardSlice (StatementId 4) graph
        assertBool "the clipped name keeps the original long definition" (has (StatementId 1) deps)
        assertBool "both spellings share the latest write" (has (StatementId 3) deps)
        assertBool "binding does not need a barrier" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL long search path literals clip without folding their case" $ do
        let upper = T.replicate 63 "A"
            lower = T.toLower upper
            quoted = "\"" <> upper <> "\""
        graph <-
            analyzeParsed PostgreSQL $
                encodeUtf8 $
                    T.unlines
                        [ "CREATE SCHEMA " <> quoted <> ";"
                        , "CREATE TABLE " <> quoted <> ".t(k INT);"
                        , "INSERT INTO " <> quoted <> ".t VALUES(7);"
                        , "CREATE SCHEMA " <> lower <> ";"
                        , "CREATE TABLE " <> lower <> ".t(k INT);"
                        , "INSERT INTO " <> lower <> ".t VALUES(9);"
                        , "SET search_path TO '" <> upper <> "tail', " <> quoted <> ", pg_catalog;"
                        , "SELECT k FROM t;"
                        ]
        let deps = backwardSlice (StatementId 8) graph
        assertBool "the true schema keeps its write" (has (StatementId 3) deps)
        assertBool "case folding must not pick a different schema" (not (has (StatementId 6) deps))
    , testCase "one PostgreSQL search_path string is a single schema, including commas" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE SCHEMA \"a,b\";"
                    , "CREATE TABLE \"a,b\".t(k INT);"
                    , "INSERT INTO \"a,b\".t VALUES(7);"
                    , "CREATE SCHEMA a;"
                    , "CREATE TABLE a.t(k INT);"
                    , "INSERT INTO a.t VALUES(9);"
                    , "SET search_path TO 'a,b', pg_catalog;"
                    , "SELECT k FROM t;"
                    ]
        let deps = backwardSlice (StatementId 8) graph
        assertBool "the comma belongs to the original schema name" (has (StatementId 3) deps)
        assertBool "the prefix is not a search-path entry" (not (has (StatementId 6) deps))
    , testCase "PostgreSQL Unicode-escaped names preserve unmodeled bindings" $ do
        let check statements sid root = do
                graph <- analyzeParsed PostgreSQL (BSC.unlines statements)
                assertBool "the undecoded name is fenced" (graphHasGlobalBarrier graph)
                assertEqual "no guessed catalog facts for the escaped spelling" [] (opsFor (StatementId sid) graph)
                assertBool "the result root retains the escaped statement" $
                    has (StatementId sid) (backwardSlice (StatementId root) graph)
        check
            [ "CREATE TABLE U&\"d\\0061t\"(k INT);"
            , "INSERT INTO dat VALUES(7);"
            , "SELECT k FROM dat;"
            ]
            1
            3
        check
            [ "CREATE TABLE t(a INT);"
            , "INSERT INTO t VALUES(1);"
            , "UPDATE t SET U&\"\\0061\" = 7;"
            , "SELECT a FROM t;"
            ]
            3
            4
        check ["CREATE TABLE U&\"d\\XYZ1t\"(k INT);", "SELECT 42;"] 1 2
    , testCase "PostgreSQL does not fence ordinary backslashes or unescaped U& names" $ do
        let check statements = do
                graph <- analyzeParsed PostgreSQL (BSC.unlines statements)
                assertBool (show statements) (not (graphHasGlobalBarrier graph))
        check ["CREATE TABLE \"d\\0061t\"(k INT);", "SELECT k FROM \"d\\0061t\";"]
        check ["CREATE TABLE U&\"dat\"(k INT);", "SELECT k FROM dat;"]
        check ["SELECT U&'d\\0061t' AS x;"]
    , testCase "SQLite storage key moves affect data reads but not COUNT(*)" $ do
        let check setup update expected = do
                graph <-
                    analyzeParsed SQLite $
                        BSC.unlines (setup ++ [update, "SELECT a FROM t LIMIT 1;", "SELECT COUNT(*) FROM t;"])
                let dataDeps = backwardSlice (StatementId 4) graph
                    countDeps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack update) expected (has (StatementId 3) dataDeps)
                assertBool "a storage key move does not change the count" (not (has (StatementId 3) countDeps))
                assertBool "no global barrier is needed" (not (graphHasGlobalBarrier graph))
        check
            ["CREATE TABLE t(a INT);", "INSERT INTO t VALUES(1),(2);"]
            "UPDATE t SET rowid=10 WHERE rowid=1;"
            True
        check
            ["CREATE TABLE t(rowid INT, a INT);", "INSERT INTO t VALUES(1,1),(2,2);"]
            "UPDATE t SET rowid=10 WHERE rowid=1;"
            False
        check
            ["CREATE TABLE t(rowid INT, a INT);", "INSERT INTO t VALUES(1,1),(2,2);"]
            "UPDATE t SET oid=10 WHERE oid=1;"
            True
        check
            ["CREATE TABLE t(id INTEGER PRIMARY KEY, a INT);", "INSERT INTO t VALUES(1,1),(2,2);"]
            "UPDATE t SET id=10 WHERE id=1;"
            True
        check
            ["CREATE TABLE t(id INTEGER PRIMARY KEY DESC, a INT);", "INSERT INTO t VALUES(1,1),(2,2);"]
            "UPDATE t SET id=10 WHERE id=1;"
            False
        check
            ["CREATE TABLE t(id INTEGER, a INT, PRIMARY KEY(id DESC));", "INSERT INTO t VALUES(1,1),(2,2);"]
            "UPDATE t SET id=10 WHERE id=1;"
            True
        check
            ["CREATE TABLE t(id TEXT PRIMARY KEY, a INT);", "INSERT INTO t VALUES('a',1),('b',2);"]
            "UPDATE t SET id='z' WHERE id='a';"
            False
        check
            [ "CREATE TABLE t(id INT, n INT, a INT, PRIMARY KEY(id,n)) WITHOUT ROWID;"
            , "INSERT INTO t VALUES(1,1,1),(2,2,2);"
            ]
            "UPDATE t SET id=10 WHERE id=1;"
            True
        check
            ["CREATE TABLE t(id INT, n INT, a INT, PRIMARY KEY(id,n));", "INSERT INTO t VALUES(1,1,1),(2,2,2);"]
            "UPDATE t SET id=10 WHERE id=1;"
            False
    , testCase "unordered SQLite row selection retains the storage key through a view" $ do
        graph <-
            analyzeParsed SQLite $
                BSC.unlines
                    [ "CREATE TABLE t(id INTEGER PRIMARY KEY, a INT, spare INT);"
                    , "INSERT INTO t VALUES(1,1,0),(2,2,0);"
                    , "UPDATE t SET id=10 WHERE id=1;"
                    , "UPDATE t SET spare=42;"
                    , "CREATE VIEW v AS SELECT a FROM t;"
                    , "SELECT a FROM v LIMIT 1;"
                    , "SELECT a FROM v ORDER BY a LIMIT 1;"
                    ]
        let unordered = backwardSlice (StatementId 6) graph
            ordered = backwardSlice (StatementId 7) graph
        assertBool "the unordered page depends on the storage key" (has (StatementId 3) unordered)
        assertBool "unrelated payload stays removable" (not (has (StatementId 4) unordered))
        assertBool "an explicit order uses its own keys" (not (has (StatementId 3) ordered))
    , testCase "SQLite scalar subqueries can observe the storage key without LIMIT" $ do
        let check setup query expected = do
                graph <- analyzeParsed SQLite (BSC.unlines (setup ++ [query]))
                let root = StatementId (length setup + 1)
                assertEqual (BSC.unpack query) expected (has (StatementId 3) (backwardSlice root graph))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            physical =
                [ "CREATE TABLE t(a INT,b INT,spare INT);"
                , "INSERT INTO t VALUES(1,8,0),(2,9,0);"
                , "UPDATE t SET rowid=10 WHERE rowid=1;"
                , "UPDATE t SET spare=42;"
                ]
        check physical "SELECT (SELECT a FROM t);" True
        check physical "SELECT (SELECT a,b FROM t)=(2,9);" True
        check physical "SELECT (WITH v AS (SELECT a FROM t) SELECT a FROM v);" True
        check
            (physical ++ ["CREATE VIEW v AS SELECT (SELECT a FROM t) AS chosen;"])
            "SELECT chosen FROM v;"
            True
        check physical "SELECT (SELECT a FROM t ORDER BY a);" False
        check physical "SELECT EXISTS(SELECT a FROM t);" False
        check physical "SELECT 1 IN (SELECT a FROM t);" False
        check physical "SELECT (SELECT COUNT(a) FROM t);" False
        check
            physical
            "SELECT (SELECT COUNT(a) OVER (ROWS BETWEEN CURRENT ROW AND CURRENT ROW) FROM t);"
            True
    , testCase "A complete sort still sees distinct representations of tied stored peers" $ do
        let check dialect decl values move tailSql retain = do
                let stmts =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a" <> decl <> ",spare INT,m INT DEFAULT 0);"
                        , "INSERT INTO t(k,g,a,spare) VALUES(1,0," <> fst values <> ",0),(2,0," <> snd values <> ",0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE k<0;"
                        ]
                            ++ tailSql
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (decl, tailSql)) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite decl = check SQLite decl ("1", "1.0") "UPDATE t SET rowid=20 WHERE k=1;"
            duck decl = check DuckDB decl ("'0.0'", "'-0.0'") "UPDATE t SET k=20 WHERE k=1;"
            ordinals = ["SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"]
        sqlite " BLOB" ordinals True
        sqlite "" ordinals True
        sqlite " TEXT" ordinals False
        sqlite " NUMERIC" ordinals False
        sqlite " BLOB" ["SELECT g,a FROM t ORDER BY g,a COLLATE BINARY;"] True
        sqlite " BLOB" ["CREATE VIEW v AS SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;", "SELECT a FROM v;"] True
        duck " FLOAT" ordinals True
        duck " FLOAT" ["SELECT q.g AS x,q.a AS y FROM t AS q ORDER BY x,y LIMIT 1;"] True
        duck " DOUBLE" ["SELECT g,a FROM t ORDER BY ALL LIMIT 1;"] True
        duck " VARCHAR" ordinals False
        let representatives =
                [ "SELECT DISTINCT g,a FROM t;"
                , "SELECT DISTINCT a,42 FROM t;"
                , "SELECT a,COUNT(*) FROM t GROUP BY a;"
                , "SELECT a,COUNT(*) FROM t GROUP BY 1;"
                , "SELECT MIN(a),MAX(a) FROM t;"
                ]
        mapM_ (\q -> sqlite " BLOB" [q] True >> duck " FLOAT" [q] True) representatives
        sqlite " BLOB" ["SELECT a,COUNT(*) FROM t GROUP BY a COLLATE BINARY;"] True
        sqlite " BLOB" ["SELECT a COLLATE BINARY AS a,COUNT(*) FROM t GROUP BY 1;"] True
        sqlite " BLOB" ["SELECT COUNT(*) FROM t HAVING typeof(MIN(a)) = 'real';"] True
        duck " FLOAT" ["SELECT COUNT(*) FROM t HAVING signbit(MIN(a));"] True
        sqlite " BLOB" ["SELECT COUNT(*) FROM t GROUP BY a;"] False
        duck " FLOAT" ["SELECT COUNT(*) FROM t GROUP BY a;"] False
        duck " FLOAT" ["SELECT g,a,COUNT(*) FROM t GROUP BY ALL;"] True
        sqlite " TEXT" ["SELECT MIN(a),MAX(a) FROM t;"] False
        duck " VARCHAR" ["SELECT MIN(a),MAX(a) FROM t;"] False
        sqlite " BLOB" ["SELECT a FROM t UNION SELECT NULL;"] True
        sqlite " BLOB" ["SELECT NULL UNION SELECT a FROM t;"] True
        sqlite " BLOB" ["SELECT a FROM t INTERSECT SELECT 1;"] True
        sqlite " BLOB" ["SELECT 1 INTERSECT SELECT a FROM t;"] False
        sqlite " BLOB" ["SELECT a FROM t EXCEPT SELECT NULL;"] True
        sqlite " BLOB" ["SELECT a FROM t UNION ALL SELECT NULL;"] False
        duck " FLOAT" ["SELECT a FROM t UNION BY NAME SELECT NULL AS a;"] True
        duck " FLOAT" ["SELECT NULL AS a UNION BY NAME SELECT a FROM t;"] True
        duck " FLOAT" ["SELECT a FROM t INTERSECT ALL SELECT 0.0;"] True
        duck " FLOAT" ["SELECT 0.0 INTERSECT ALL SELECT a FROM t;"] False
        duck " FLOAT" ["SELECT a FROM t EXCEPT ALL SELECT 0.0;"] True
        duck " FLOAT" ["SELECT 0.0 EXCEPT ALL SELECT a FROM t;"] False
        duck " FLOAT" ["SELECT a FROM t UNION ALL SELECT NULL;"] False
        sqlite " BLOB" ["SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY 1,2 LIMIT 1;"] True
        sqlite " BLOB" ["SELECT 9,NULL UNION ALL SELECT g,a FROM t ORDER BY 1,2;"] True
        sqlite " TEXT" ["SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY 1,2 LIMIT 1;"] False
        duck " FLOAT" ["SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY ALL LIMIT 1;"] True
        duck " FLOAT" ["SELECT 9,NULL UNION ALL SELECT g,a FROM t ORDER BY 1,2 OFFSET 1;"] True
        duck " VARCHAR" ["SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY ALL LIMIT 1;"] False
        let sqlitePredicate =
                "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING typeof(MIN(a)) = 'real';"
            duckPredicate =
                "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING signbit(MIN(a));"
            valueOnly = "CREATE VIEW v AS SELECT MIN(a) AS m FROM t;"
        forM_ ["SELECT COUNT(*) FROM v;", "SELECT EXISTS(SELECT 1 FROM v);"] \consumer -> do
            sqlite " BLOB" [sqlitePredicate, consumer] True
            duck " FLOAT" [duckPredicate, consumer] True
            sqlite " BLOB" [valueOnly, consumer] False
            duck " FLOAT" [valueOnly, consumer] False
            sqlite " TEXT" [sqlitePredicate, consumer] False
        let countView = "SELECT COUNT(*) FROM v;"
            existsView = "SELECT EXISTS(SELECT 1 FROM v);"
        forM_ [countView, existsView] \consumer -> do
            sqlite
                " BLOB"
                ["CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING typeof(n) = 'real';", consumer]
                True
            duck
                " FLOAT"
                ["CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING signbit(n);", consumer]
                True
            sqlite
                " BLOB"
                ["CREATE VIEW v AS SELECT MIN(a) AS g FROM t GROUP BY t.g HAVING typeof(g) = 'real';", consumer]
                False
            duck
                " FLOAT"
                [ "CREATE VIEW v AS SELECT MIN(a) AS g FROM t GROUP BY t.g HAVING signbit(TRY_CAST(g AS DOUBLE));"
                , consumer
                ]
                False
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT MIN(a) AS g FROM t HAVING signbit(g);", countView]
            True
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT MIN(a) AS g FROM t HAVING MAX(g)=0;", countView]
            False
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT MIN(a) AS g FROM t HAVING MAX(g)=0 AND signbit(g);", existsView]
            True
        sqlite
            " BLOB"
            ["CREATE VIEW v AS SELECT MIN(a) AS g FROM t HAVING typeof(g) = 'real';", countView]
            False
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT MIN(a) AS m FROM t GROUP BY t.g HAVING signbit(m);", countView]
            True
        forM_
            ["SELECT MIN(a) OVER () FROM t;", "SELECT MAX(a) OVER w FROM t WINDOW w AS (PARTITION BY g);"]
            \q -> do
                sqlite " BLOB" [q] True
                duck " FLOAT" [q] True
                sqlite " NUMERIC" [q] False
                duck " INT" [q] False
        sqlite " BLOB" ["SELECT MIN(a, 7) FROM t;"] False
        let windowValue = "CREATE VIEW v AS SELECT MIN(a) OVER () AS n FROM t;"
        forM_ [countView, existsView] \consumer -> do
            sqlite " BLOB" [windowValue, consumer] False
            duck " FLOAT" [windowValue, consumer] False
            duck
                " FLOAT"
                ["CREATE VIEW v AS SELECT g FROM t QUALIFY signbit(MIN(a) OVER ());", consumer]
                True
            duck
                " FLOAT"
                ["CREATE VIEW v AS SELECT MAX(a) OVER (PARTITION BY g) AS n FROM t QUALIFY signbit(n);", consumer]
                True
            duck
                " INT"
                ["CREATE VIEW v AS SELECT MAX(a) OVER (PARTITION BY g) AS n FROM t QUALIFY signbit(n);", consumer]
                False
        let nestedMove = "UPDATE t SET k=20 WHERE k=1;"
            nestedContracts =
                [ (" FLOAT[]", ("['0.0'::FLOAT]", "['-0.0'::FLOAT]"))
                , (" DOUBLE[1]", ("['0.0'::DOUBLE]", "['-0.0'::DOUBLE]"))
                , (" STRUCT(x FLOAT[],y INT)", ("{'x':['0.0'::FLOAT],'y':9}", "{'x':['-0.0'::FLOAT],'y':9}"))
                , (" MAP(INT,DOUBLE)", ("MAP([1],['0.0'::DOUBLE])", "MAP([1],['-0.0'::DOUBLE])"))
                , (" UNION(x FLOAT,y INT)", ("UNION_VALUE(x:='0.0'::FLOAT)", "UNION_VALUE(x:='-0.0'::FLOAT)"))
                , (" VARIANT", ("'0.0'::FLOAT::VARIANT", "'-0.0'::FLOAT::VARIANT"))
                , (" STRUCT(x VARIANT)", ("{'x':'0.0'::FLOAT::VARIANT}", "{'x':'-0.0'::FLOAT::VARIANT}"))
                , (" INTERVAL", ("INTERVAL '1 month'", "INTERVAL '30 days'"))
                , (" INTERVAL[]", ("[INTERVAL '1 day']", "[INTERVAL '24 hours']"))
                ]
        forM_ nestedContracts \(decl, values) -> do
            let nested = check DuckDB decl values nestedMove
            nested ["CREATE VIEW v AS SELECT DISTINCT a FROM t;", "SELECT CAST(a AS VARCHAR) FROM v;"] True
            nested
                ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                True
            nested
                ["CREATE VIEW v AS SELECT a FROM t UNION SELECT NULL;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                True
            nested ["CREATE VIEW v AS SELECT a FROM t;", "SELECT COUNT(*) FROM v;"] False
        check DuckDB " INT[]" ("[1]", "[1]") nestedMove ["SELECT DISTINCT a FROM t;"] False
        check
            DuckDB
            " UNION(x INT,y INT)"
            ("UNION_VALUE(x:=0)", "UNION_VALUE(x:=0)")
            nestedMove
            ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
            False
        duck " VARIANT" ["SELECT COUNT(DISTINCT a) FROM t;"] False
        check DuckDB " STRUCT(x INT)" ("{'x':1}", "{'x':1}") nestedMove ["SELECT DISTINCT a FROM t;"] False
        forM_
            [ "SELECT QUANTILE_DISC(a,0.0) FROM t;"
            , "SELECT QUANTILE(a,0.0) FROM t;"
            , "SELECT QUANTILE_CONT(a,0.0) OVER () FROM t;"
            , "SELECT MEDIAN(a) FROM t;"
            , "SELECT CAST(HISTOGRAM(a) AS VARCHAR) FROM t;"
            , "PIVOT t ON g USING QUANTILE_DISC(a,0.0) GROUP BY m;"
            ]
            \query -> do
                duck " FLOAT" [query] True
                duck " INT" [query] False
        duck " FLOAT" ["SELECT CAST(HISTOGRAM(a,[0.0,1.0]) AS VARCHAR) FROM t;"] False
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING signbit(QUANTILE_DISC(a,0.0));", countView]
            True
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT QUANTILE_DISC(a,0.0) AS n FROM t HAVING signbit(n);", existsView]
            True
        duck " FLOAT" ["CREATE VIEW v AS SELECT MEDIAN(a) AS n FROM t;", countView] False
        duck " FLOAT" ["SELECT COUNT(a) FROM t;"] False
        forM_
            [ "SELECT CAST(MIN(a,1) AS VARCHAR) FROM t;"
            , "SELECT CAST(MAX(a,2) OVER () AS VARCHAR) FROM t;"
            , "PIVOT t ON g USING MIN(a,1) GROUP BY m;"
            ]
            \query -> do
                duck " FLOAT" [query] True
                duck " INT" [query] False
        duck
            " FLOAT"
            ["CREATE VIEW v AS SELECT MIN(a,1) AS n FROM t HAVING CAST(n AS VARCHAR) = '[-0.0]';", existsView]
            True
        duck " FLOAT" ["CREATE VIEW v AS SELECT MIN(a,1) AS n FROM t;", countView] False
        duck " VARCHAR" ["SELECT CAST(MIN(a COLLATE NOCASE,1) AS VARCHAR) FROM t;"] True
        duck " VARCHAR" ["SELECT CAST(MIN(a COLLATE \"C\",1) AS VARCHAR) FROM t;"] False
        sqlite " BLOB" ["SELECT MIN(a,2) FROM t;"] False
    , testCase "SQLite BLOB and STRICT ANY preserve their declared numeric peers" $ do
        forM_
            [ ("ANY", " STRICT", "", "rowid", True)
            , ("\"ANY\"", " STRICT, WITHOUT ROWID", "", "k", True)
            , ("ANY", "", "", "rowid", False)
            , ("\"BLOB\"", "", "", "rowid", True)
            , ("[BLOB]", "", "", "rowid", True)
            , ("VARBLOB", "", "", "rowid", True)
            , ("LONGBLOB", "", "ALTER TABLE t ADD COLUMN a LONGBLOB;", "rowid", True)
            , ("\"FLOAT BLOB\"", "", "", "rowid", True)
            , ("BLOBINT", "", "", "rowid", False)
            , ("BLOBCLOB", "", "", "rowid", False)
            , ("BLOB CHARACTER", "", "", "rowid", False)
            , ("BLOB UNSIGNED", "", "", "rowid", True)
            , ("VARBLOB PRECISION", "", "", "rowid", True)
            , ("VARBLOB COLLATE NOCASE", "", "", "rowid", True)
            , ("BLOBCHAR", "", "", "rowid", False)
            , ("\"BLOB TEXT\"", "", "", "rowid", False)
            , ("\"ANY\"", "", "", "rowid", False)
            , ("ANY", " STRICT", "ALTER TABLE t ADD COLUMN a ANY;", "rowid", True)
            , ("ANY", "", "ALTER TABLE t ADD COLUMN a ANY;", "rowid", False)
            , ("INT", " STRICT", "", "rowid", False)
            ]
            \(decl, options, alter, key, expected) -> do
                let setup =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,spare INT"
                            <> (if BSC.null alter then ",a " <> decl else "")
                            <> ")"
                            <> options
                            <> ";"
                        ]
                            ++ [alter | not (BSC.null alter)]
                            ++ ["INSERT INTO t(k,g,a,spare) VALUES(1,0,1,0),(2,0,1.0,0);"]
                    source = setup ++ ["UPDATE t SET " <> key <> "=20 WHERE k=1;", "UPDATE t SET spare=42 WHERE k<0;"]
                    check tailSql retain = do
                        let stmts = source ++ tailSql
                        graph <- analyzeParsed SQLite (BSC.unlines stmts)
                        let deps = backwardSlice (StatementId (length stmts)) graph
                        assertEqual (show (options, alter, tailSql)) retain (has (StatementId (length setup + 1)) deps)
                        assertBool "unrelated payload remains removable" (not (has (StatementId (length setup + 2)) deps))
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                forM_
                    [ "SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"
                    , "SELECT DISTINCT a FROM t;"
                    , "SELECT MIN(a) FROM t;"
                    , "SELECT a FROM t UNION SELECT NULL;"
                    ]
                    \query -> check [query] expected
                check ["SELECT COUNT(DISTINCT a) FROM t;"] False
                check
                    [ "CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING typeof(n)='real';"
                    , "SELECT EXISTS(SELECT 1 FROM v);"
                    ]
                    expected
    , testCase "View row counts and existence retain order read by predicates and bound aliases" $ do
        let check dialect move aliasColumn query consumer retain = do
                let stmts =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a INT,spare INT" <> aliasColumn <> ");"
                        , "INSERT INTO t(k,g,a,spare) VALUES(1,0,10,0),(2,0,20,0),(3,1,30,0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE a<0;"
                        , "CREATE VIEW v AS " <> query <> ";"
                        , consumer
                        ]
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId 6) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "UPDATE t SET rowid=20 WHERE k=1;" ""
            sqliteShadow = check SQLite "UPDATE t SET rowid=20 WHERE k=1;" ",n TEXT DEFAULT '20,30,10'"
            duck = check DuckDB "UPDATE t SET k=20 WHERE k=1;" ""
            duckShadow = check DuckDB "UPDATE t SET k=20 WHERE k=1;" ",n INT DEFAULT 1"
        forM_ ["SELECT COUNT(*) FROM v;", "SELECT EXISTS(SELECT 1 FROM v);"] \consumer -> do
            sqlite "SELECT COUNT(*) AS n FROM t HAVING GROUP_CONCAT(a)='20,30,10'" consumer True
            sqlite "SELECT GROUP_CONCAT(a) AS n FROM t HAVING COUNT(a)>0" consumer False
            duck "SELECT COUNT(*) AS n FROM t HAVING SUM(a)>0" consumer True
            duck "SELECT SUM(a) AS n FROM t HAVING COUNT(a)>0" consumer False
            duck "SELECT g FROM t QUALIFY ROW_NUMBER() OVER (ORDER BY g)=1 AND a=10" consumer True
            duck "SELECT g FROM t WINDOW w AS (ORDER BY g) QUALIFY LAG(a) OVER w=10" consumer True
            duck "SELECT g FROM t QUALIFY RANK() OVER (ORDER BY g)=1 AND a=10" consumer False
            duck "SELECT g,ROW_NUMBER() OVER (ORDER BY g) AS n FROM t" consumer False
            sqlite "SELECT GROUP_CONCAT(a) AS n FROM t HAVING n='20,30,10'" consumer True
            sqliteShadow "SELECT GROUP_CONCAT(a) AS n FROM t HAVING n='20,30,10'" consumer False
            duck "SELECT SUM(a) AS n FROM t HAVING n>0" consumer True
            duckShadow "SELECT SUM(a) AS n FROM t HAVING n>0" consumer True
            duckShadow "SELECT SUM(a) AS n FROM t GROUP BY t.n HAVING n>0" consumer False
            duckShadow "SELECT SUM(a) AS n FROM t HAVING MAX(n)>0" consumer False
            duck "SELECT g,ROW_NUMBER() OVER (ORDER BY g) AS n FROM t QUALIFY n=1 AND a=10" consumer True
            duck
                "SELECT g,LAG(a) OVER w AS n FROM t WINDOW w AS (ORDER BY g) QUALIFY n=10 AND a=20"
                consumer
                True
            duckShadow "SELECT g,ROW_NUMBER() OVER (ORDER BY g) AS n FROM t QUALIFY n=1 AND a=10" consumer False
            duckShadow
                "SELECT g,ROW_NUMBER() OVER (ORDER BY g) AS n FROM t QUALIFY t.n=1 AND a=10"
                consumer
                False
            duck "SELECT g,RANK() OVER (ORDER BY g) AS n FROM t QUALIFY n=1 AND a=10" consumer False
    , testCase "SQLite row-only views evaluate projected SUM before dropping its output" $ do
        let setup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a INT,spare INT);"
                , "INSERT INTO t VALUES(1,0,9223372036854775807,0),(2,0,1,0),(3,0,-1,0);"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE k<0;"
                ]
            check query consumers retain = do
                let stmts = setup ++ ["CREATE VIEW v AS " <> query <> ";"] ++ consumers
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "SELECT SUM(a) AS n FROM t" [] False
        forM_ ["SELECT COUNT(*) FROM v;", "SELECT EXISTS(SELECT 1 FROM v);"] \consumer -> do
            forM_
                [ "SELECT SUM(a) AS n FROM t"
                , "SELECT SUM(+a) OVER () AS n FROM t"
                , "SELECT SUM(a) OVER w AS n FROM t WINDOW w AS (PARTITION BY g)"
                , "SELECT SUM(a) OVER (ORDER BY g ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) AS n FROM t"
                , "SELECT SUM(a) FILTER (WHERE g=0) AS n FROM t"
                ]
                \query -> check query [consumer] True
            forM_
                [ "SELECT SUM(1) AS n FROM t"
                , "SELECT SUM(CAST(a AS REAL)) AS n FROM t"
                , "SELECT AVG(a) AS n FROM t"
                , "SELECT TOTAL(a) AS n FROM t"
                , "SELECT SUM(a) OVER (ROWS CURRENT ROW) AS n FROM t"
                , "SELECT SUM(a) OVER (ROWS BETWEEN 1 PRECEDING AND 1 PRECEDING) AS n FROM t"
                ]
                \query -> check query [consumer] False
    , testCase "SQLite UPDATE FROM depends on the storage keys of matching sources" $ do
        let setup =
                [ "CREATE TABLE d(k INT,v INT);"
                , "INSERT INTO d VALUES(1,0);"
                , "UPDATE d SET rowid=20 WHERE rowid=1;"
                , "CREATE TABLE s(a INT,k INT,spare INT);"
                , "INSERT INTO s VALUES(7,1,0),(8,1,0);"
                , "UPDATE s SET rowid=20 WHERE rowid=1;"
                , "UPDATE s SET spare=42;"
                ]
            check extra upd = do
                let stmts = setup ++ extra ++ [upd, "SELECT v FROM d;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertBool (BSC.unpack upd) (has (StatementId 6) deps)
                assertBool "unrelated source column is still removable" (not (has (StatementId 7) deps))
                assertBool "the direct target does not choose an input row" (not (has (StatementId 3) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check [] "UPDATE d SET v=s.a FROM s WHERE d.k=s.k;"
        check [] "UPDATE d SET v=q.a FROM (SELECT a,k FROM s) AS q WHERE d.k=q.k;"
        check ["CREATE VIEW v AS SELECT a,k FROM s;"] "UPDATE d SET v=q.a FROM v q WHERE d.k=q.k;"
        check [] "WITH q AS (SELECT a,k FROM s) UPDATE d SET v=q.a FROM q WHERE d.k=q.k;"
    , testCase "ordered pages keep row choice for literal and computed projection slots" $ do
        let check dialect move query expected = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0),(3,1,'z',0);"
                            , move
                            , "UPDATE t SET spare=10;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            run (dialect, move) = do
                let testcase = check dialect move
                testcase "SELECT a,'fixed' FROM t ORDER BY g LIMIT 1;" True
                testcase "SELECT 'fixed',a FROM t ORDER BY 1 LIMIT 1;" True
                testcase "SELECT 'fixed',a FROM t ORDER BY 2 LIMIT 1;" False
                testcase "SELECT a,NULL FROM t ORDER BY t.a LIMIT 1;" False
                testcase "SELECT a AS payload,7 AS literal FROM t ORDER BY payload LIMIT 1;" False
                testcase "SELECT 7,NULL FROM t ORDER BY g LIMIT 1;" False
                testcase "SELECT a||'' AS q FROM t ORDER BY g LIMIT 1;" True
                testcase "SELECT coalesce(a,'') AS q FROM t ORDER BY g LIMIT 1;" True
                testcase "SELECT CAST(a AS TEXT) AS q FROM t ORDER BY g LIMIT 1;" True
                testcase "SELECT COUNT(a) AS n FROM t ORDER BY n LIMIT 1;" False
                testcase "SELECT MAX(a) AS n FROM t ORDER BY n LIMIT 1;" False
        mapM_
            run
            [ (SQLite, "UPDATE t SET rowid=20 WHERE k=1;")
            , (DuckDB, "UPDATE t SET k=20 WHERE k=1;")
            ]
    , testCase "ordered UNION ALL pages preserve only arms with uncovered payload" $ do
        let run (dialect, moveT, moveU) = do
                let check query expect = do
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                                    , "CREATE TABLE u(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                                    , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                                    , "INSERT INTO u VALUES(1,9,'b',0),(2,9,'B',0);"
                                    , moveT
                                    , moveU
                                    , "UPDATE t SET spare=10;"
                                    , query
                                    ]
                        let deps = backwardSlice (StatementId 8) graph
                        assertEqual (BSC.unpack query) expect (map ((`has` deps) . StatementId) [5, 6])
                        assertBool "unrelated payload remains removable" (not (has (StatementId 7) deps))
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                check "SELECT g,a FROM t UNION ALL SELECT g,'fixed' FROM u ORDER BY 1 LIMIT 1;" [True, False]
                check "SELECT g,'fixed' FROM u UNION ALL SELECT g,a FROM t ORDER BY 1 LIMIT 1;" [True, False]
                check "SELECT g,a FROM t UNION ALL SELECT g,a FROM u ORDER BY 1 LIMIT 1;" [True, True]
                check "SELECT g,a FROM t UNION ALL SELECT g,a FROM u ORDER BY 1,2 LIMIT 1;" [False, False]
                check "SELECT g,a AS q FROM t UNION ALL SELECT g,'fixed' FROM u ORDER BY g LIMIT 1;" [True, False]
                check
                    "SELECT g,a AS q FROM t UNION ALL SELECT g,'fixed' FROM u ORDER BY 1,q COLLATE \"BINARY\" LIMIT 1;"
                    [False, False]
                check
                    "SELECT g,a AS q FROM t UNION ALL SELECT g,'fixed' COLLATE NOCASE FROM u ORDER BY 1,2 LIMIT 1;"
                    [True, False]
                check
                    "SELECT 9 AS g,'fixed' AS q UNION ALL SELECT g,a COLLATE NOCASE FROM t ORDER BY 1,2 LIMIT 1;"
                    [True, False]
                check
                    "SELECT 9 AS g,'fixed' AS q UNION ALL SELECT g,a COLLATE NOCASE FROM t ORDER BY 1,2 COLLATE \"BINARY\" LIMIT 1;"
                    [False, False]
                check "SELECT g,'fixed' FROM t UNION ALL SELECT g,a FROM u ORDER BY 1 LIMIT 1;" [False, True]
                check "SELECT g,'fixed' FROM t UNION ALL SELECT g,'fixed' FROM u ORDER BY 1 LIMIT 1;" [False, False]
        mapM_
            run
            [ (SQLite, "UPDATE t SET rowid=20 WHERE k=1;", "UPDATE u SET rowid=20 WHERE k=1;")
            , (DuckDB, "UPDATE t SET k=20 WHERE k=1;", "UPDATE u SET k=20 WHERE k=1;")
            ]
    , testCase "DuckDB ordered distinct set pages distinguish row suppliers from membership" $ do
        let check dialect operator order expected = do
                let move table =
                        "UPDATE "
                            <> table
                            <> (if dialect == SQLite then " SET rowid=20" else " SET k=20")
                            <> " WHERE k=1;"
                    query = "SELECT g,a FROM t " <> operator <> " SELECT g,a FROM u ORDER BY " <> order <> " LIMIT 1;"
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "CREATE TABLE u(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , "INSERT INTO u VALUES(1,0,'a',0),(2,0,'A',0);"
                            , move "t"
                            , move "u"
                            , "UPDATE t SET spare=10;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 8) graph
                assertEqual (BSC.unpack query) expected (map ((`has` deps) . StatementId) [5, 6])
                assertBool "unrelated payload remains removable" (not (has (StatementId 7) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        mapM_ (\op -> check DuckDB op "1" [True, True]) ["UNION", "UNION DISTINCT"]
        mapM_
            (\op -> check DuckDB op "1" [True, False])
            ["INTERSECT", "INTERSECT DISTINCT", "EXCEPT", "EXCEPT DISTINCT"]
        mapM_ (\op -> check DuckDB op "1,2" [False, False]) ["UNION", "INTERSECT", "EXCEPT"]
        mapM_ (\op -> check DuckDB op "1" [False, False]) ["INTERSECT ALL", "EXCEPT ALL"]
        mapM_ (\op -> check SQLite op "1" [False, False]) ["UNION", "INTERSECT", "EXCEPT"]
    , testCase "an opaque compound arm does not hide a known sibling's row choice" $ do
        let run (dialect, key) = do
                let move table = "UPDATE " <> table <> " SET " <> key <> "=20 WHERE k=1;"
                    check query needed = do
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,g TEXT,a TEXT,spare INT);"
                                    , "CREATE TABLE u(k INT PRIMARY KEY,a TEXT);"
                                    , "INSERT INTO t VALUES(1,'0','a',0),(2,'0','A',0);"
                                    , "INSERT INTO u VALUES(1,'fixed');"
                                    , move "t"
                                    , move "u"
                                    , "UPDATE t SET spare=10;"
                                    , query
                                    ]
                        let deps = backwardSlice (StatementId 8) graph
                        assertEqual (BSC.unpack query) needed (has (StatementId 5) deps)
                        assertBool "no row-choice edge for the opaque aggregation" (not (has (StatementId 6) deps))
                        assertBool "unrelated payload remains removable" (not (has (StatementId 7) deps))
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                check "SELECT g,a FROM t UNION ALL SELECT '9',(SELECT 'fixed') ORDER BY 1 LIMIT 1;" True
                check "SELECT g,a FROM t UNION ALL SELECT '9',UPPER('fixed') ORDER BY 1 LIMIT 1;" True
                check
                    "SELECT CAST(COUNT(a) AS TEXT),'fixed' FROM u UNION ALL SELECT g,a FROM t ORDER BY 1 LIMIT 1;"
                    True
                check
                    "SELECT g,a FROM t UNION ALL SELECT CAST(COUNT(a) AS TEXT),'fixed' FROM u ORDER BY 1 COLLATE \"BINARY\",2 COLLATE \"BINARY\" LIMIT 1;"
                    False
        mapM_ run [(SQLite, "rowid"), (DuckDB, "k")]
    , testCase "pure row-invariant scalars keep their slot without hiding a varying payload" $ do
        let check dialect move scalar order retain = do
                let query = "SELECT a," <> scalar <> " AS extra FROM t ORDER BY " <> order <> " LIMIT 1;"
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT,\"TRUE\" INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0,1),(2,0,'A',0,2);"
                            , move
                            , "UPDATE t SET spare=10;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            run (dialect, move) =
                forM_
                    [ "1+2"
                    , "CAST(7 AS TEXT)"
                    , "'fi'||'xed'"
                    , "UPPER('fixed')"
                    , "COALESCE(NULL,'fixed')"
                    , "CASE WHEN 1=1 THEN 'a' ELSE 'b' END"
                    ]
                    $ \scalar -> do
                        check dialect move scalar "g" True
                        check dialect move scalar "1" False
        mapM_
            run
            [ (SQLite, "UPDATE t SET rowid=20 WHERE k=1;")
            , (DuckDB, "UPDATE t SET k=20 WHERE k=1;")
            ]
        check SQLite "UPDATE t SET rowid=20 WHERE k=1;" "TRUE+1" "1" True
    , testCase "a constant compound projection does not prove a binary comparison" $ do
        let run (dialect, move) =
                forM_ [("1,2", True), ("1,2 COLLATE \"BINARY\"", False)] $ \(order, needed) -> do
                    graph <-
                        analyzeParsed dialect $
                            BSC.unlines
                                [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
                                , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A');"
                                , move
                                , "SELECT 9 AS g,UPPER('z' COLLATE NOCASE) AS q UNION ALL SELECT g,a FROM t ORDER BY "
                                    <> order
                                    <> " LIMIT 1;"
                                ]
                    assertEqual (BSC.unpack order) needed (has (StatementId 3) (backwardSlice (StatementId 4) graph))
        mapM_
            run
            [ (SQLite, "UPDATE t SET rowid=20 WHERE k=1;")
            , (DuckDB, "UPDATE t SET k=20 WHERE k=1;")
            ]
    , testCase "scalar subquery slots can leave different payloads among sorted peers" $ do
        let run (dialect, move) =
                forM_
                    [ "(SELECT b)"
                    , "((SELECT b))"
                    , "EXISTS(SELECT 1 WHERE b='A')"
                    , "NOT EXISTS(SELECT 1 WHERE b='A')"
                    , "b IN (SELECT 'A')"
                    , "b NOT IN (SELECT 'A')"
                    ]
                    $ \payload -> do
                        let query = "SELECT a," <> payload <> " AS payload FROM t ORDER BY a LIMIT 1;"
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,a TEXT,b TEXT,spare INT);"
                                    , "INSERT INTO t VALUES(1,'same','a',0),(2,'same','A',0);"
                                    , move
                                    , "UPDATE t SET spare=10;"
                                    , query
                                    ]
                        let deps = backwardSlice (StatementId 5) graph
                        assertBool (BSC.unpack query) (has (StatementId 3) deps)
                        assertBool "no new unrelated dependency" (not (has (StatementId 4) deps))
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        mapM_ run [(SQLite, "UPDATE t SET rowid=20 WHERE k=1;"), (DuckDB, "UPDATE t SET k=20 WHERE k=1;")]
    , testCase "ordered row choice stays local to its row-producing input" $ do
        let run (dialect, key) = do
                let move table = "UPDATE " <> table <> " SET " <> key <> "=20 WHERE k=1;"
                    check query nestedMove = do
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,a TEXT,b TEXT);"
                                    , "CREATE TABLE u(k INT PRIMARY KEY,g INT,b TEXT);"
                                    , "INSERT INTO t VALUES(1,'same','a'),(2,'same','A');"
                                    , "INSERT INTO u VALUES(1,0,'A'),(2,0,'z');"
                                    , move "t"
                                    , move "u"
                                    , query
                                    ]
                        let deps = backwardSlice (StatementId 7) graph
                        assertBool "outer producer row order remains" (has (StatementId 5) deps)
                        assertEqual (BSC.unpack query) nestedMove (has (StatementId 6) deps)
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                check "SELECT a,EXISTS(SELECT 1 FROM u WHERE u.b=t.b) AS q FROM t ORDER BY a LIMIT 1;" False
                check "SELECT a,b IN (SELECT b FROM u) AS q FROM t ORDER BY a LIMIT 1;" False
                check "SELECT a,(SELECT COUNT(b) FROM u) AS n,(SELECT b) AS q FROM t ORDER BY a LIMIT 1;" False
                check
                    "SELECT a,(SELECT b FROM u ORDER BY g LIMIT 1) AS n,(SELECT b) AS q FROM t ORDER BY a LIMIT 1;"
                    True
                check
                    "SELECT a,EXISTS(SELECT 1 FROM u WHERE u.b=t.b) AS q FROM t UNION ALL SELECT 'zzz',NULL ORDER BY 1 LIMIT 1;"
                    False
                check
                    "WITH s AS (SELECT a,b FROM t) SELECT a,EXISTS(SELECT 1 FROM u WHERE u.b=s.b) AS q FROM s ORDER BY a LIMIT 1;"
                    False
                check
                    "SELECT a,EXISTS(SELECT 1 FROM u WHERE u.b=s.b) AS q FROM (SELECT a,b FROM t) s ORDER BY a LIMIT 1;"
                    False
                when (dialect == DuckDB) $
                    check "SELECT DISTINCT ON (a) a,EXISTS(SELECT 1 FROM u WHERE u.b=t.b) AS q FROM t ORDER BY a;" False
        mapM_ run [(SQLite, "rowid"), (DuckDB, "k")]
    , testCase "a stored page preserves internal row order only for its marked sources" $ do
        let run (dialect, key) = do
                let move table = "UPDATE " <> table <> " SET " <> key <> "=20 WHERE k=1;"
                    check body nestedMove = do
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,a TEXT,b TEXT);"
                                    , "CREATE TABLE u(k INT PRIMARY KEY,g INT,b TEXT);"
                                    , "INSERT INTO t VALUES(1,'same','a'),(2,'same','A');"
                                    , "INSERT INTO u VALUES(1,0,'A'),(2,0,'z');"
                                    , move "t"
                                    , move "u"
                                    , "CREATE VIEW v AS " <> body
                                    , "SELECT * FROM v;"
                                    ]
                        let deps = backwardSlice (StatementId 8) graph
                        assertBool "outer producer row order remains" (has (StatementId 5) deps)
                        assertEqual (BSC.unpack body) nestedMove (has (StatementId 6) deps)
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                check "SELECT a,EXISTS(SELECT 1 FROM u WHERE u.b=t.b) AS q FROM t ORDER BY a LIMIT 1;" False
                check
                    "SELECT a,(SELECT b FROM u ORDER BY g LIMIT 1) AS n,(SELECT b) AS q FROM t ORDER BY a LIMIT 1;"
                    True
        mapM_ run [(SQLite, "rowid"), (DuckDB, "k")]
    , testCase "a standalone result observes the sequence of explicitly sorted peers without a page" $ do
        let run (dialect, move) = do
                let check suffix root expected = do
                        graph <-
                            analyzeParsed dialect $
                                BSC.unlines
                                    ( [ "CREATE TABLE t(k INT PRIMARY KEY,a INT,b TEXT,spare INT);"
                                      , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                                      , move
                                      , "UPDATE t SET spare=10;"
                                      ]
                                        ++ suffix
                                    )
                        let deps = backwardSlice (StatementId root) graph
                        assertEqual (show suffix) expected (has (StatementId 3) deps)
                        assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                check ["SELECT a,b FROM t ORDER BY a;"] 5 True
                check ["SELECT a,b FROM t ORDER BY 1,2;"] 5 False
                check ["SELECT a,b FROM t;"] 5 False
                check ["SELECT a,b FROM t UNION ALL SELECT 9,'fixed' ORDER BY 1;"] 5 True
                check ["SELECT a,b FROM t UNION ALL SELECT 9,'fixed' ORDER BY 1,2;"] 5 False
                check ["CREATE VIEW v AS SELECT a,b FROM t ORDER BY a;", "SELECT COUNT(b) FROM v;"] 6 False
        mapM_ run [(SQLite, "UPDATE t SET rowid=20 WHERE k=1;"), (DuckDB, "UPDATE t SET k=20 WHERE k=1;")]
    , testCase "DuckDB keeps a collated set representative chosen before a complete outer order" $ do
        let check query retain = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , "UPDATE t SET k=20 WHERE k=1;"
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check
            "SELECT g,a FROM t UNION (SELECT 9,'fixed' COLLATE NOCASE ORDER BY 1 LIMIT 1) ORDER BY g,a COLLATE \"C\";"
            True
        check
            "(WITH s AS (SELECT g,a FROM t) SELECT g,a FROM s ORDER BY g) EXCEPT (SELECT 9,'fixed' COLLATE NOCASE LIMIT 1) ORDER BY g,a COLLATE \"C\";"
            True
        check
            "(SELECT g,a FROM t ORDER BY g) INTERSECT (SELECT 0,'a' COLLATE NOCASE LIMIT 1) ORDER BY g,a COLLATE \"C\";"
            True
        check
            "SELECT g,a FROM t UNION (SELECT 9,'fixed' COLLATE \"C\" ORDER BY 1 LIMIT 1) ORDER BY g,a COLLATE \"C\";"
            False
        check
            "SELECT g,a FROM t UNION ALL (SELECT 9,'fixed' COLLATE NOCASE ORDER BY 1 LIMIT 1) ORDER BY g,a COLLATE \"C\";"
            False
    , testCase "SQLite and DuckDB VALUES can choose a non-binary set comparison" $ do
        let check dialect move query retain = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , move
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "UPDATE t SET k=20 WHERE k=1;"
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed' COLLATE NOCASE) UNION SELECT g,a FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            True
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed' COLLATE BINARY) UNION SELECT g,a FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            False
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed') UNION SELECT g,a COLLATE NOCASE FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            True
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed'),(8,'keep') UNION SELECT g,a COLLATE NOCASE FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            False
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed'),(8,'keep' COLLATE NOCASE) UNION SELECT g,a FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            False
        sqlite
            "SELECT column1,column2 FROM (VALUES (9,'fixed' COLLATE NOCASE),(8,'keep' COLLATE BINARY) UNION SELECT g,a FROM t) ORDER BY column1,column2 COLLATE BINARY;"
            True
        duck
            "SELECT g,a FROM t UNION (VALUES (9,'fixed'),(8,'keep' COLLATE NOCASE)) ORDER BY g,a COLLATE \"C\";"
            True
        duck "SELECT g,a FROM t EXCEPT (VALUES (9,'fixed' COLLATE NOCASE)) ORDER BY g,a COLLATE \"C\";" True
        duck "SELECT g,a FROM t INTERSECT (VALUES (0,'a' COLLATE NOCASE)) ORDER BY g,a COLLATE \"C\";" True
        duck "SELECT g,a FROM t UNION (VALUES (9,'fixed' COLLATE \"C\")) ORDER BY g,a COLLATE \"C\";" False
        duck
            "SELECT g,a FROM t UNION ALL (VALUES (9,'fixed' COLLATE NOCASE)) ORDER BY g,a COLLATE \"C\";"
            False
    , testCase "SQLite and DuckDB resolve set ORDER names after a leading VALUES" $ do
        let check dialect move query retain = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , move
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "UPDATE t SET k=20 WHERE k=1;"
        sqlite "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t ORDER BY g;" True
        sqlite "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t ORDER BY g,a;" False
        sqlite "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t ORDER BY g,a LIMIT 1;" True
        sqlite "VALUES (9,'fixed') UNION ALL SELECT g,a AS column1 FROM t ORDER BY column1,g;" False
        sqlite
            "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g,a AS column1 FROM t ORDER BY column1,g;"
            True
        sqlite
            "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g AS column1,a AS column2 FROM t ORDER BY column1,column2;"
            False
        sqlite
            "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g AS column2,a AS column1 FROM t ORDER BY column2;"
            True
        sqlite "VALUES (9,'fixed') UNION ALL SELECT 8,'keep' UNION ALL SELECT g,a FROM t ORDER BY g;" True
        sqlite
            "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t UNION ALL SELECT 8 AS g,'keep' AS a ORDER BY g,a;"
            False
        sqlite
            "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t UNION ALL SELECT 8 AS a,'keep' AS g ORDER BY g,a;"
            True
        duck "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t ORDER BY g;" True
        duck "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t ORDER BY g,a;" False
        duck "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t ORDER BY g,a LIMIT 1;" True
        duck "(VALUES (9,'fixed')) UNION ALL SELECT g,a AS col0 FROM t ORDER BY col0,g;" True
        duck "(VALUES (9,'fixed')) UNION ALL SELECT g,a AS col0 FROM t ORDER BY col1,col0;" False
        duck "(VALUES (9,'fixed')) UNION ALL SELECT 8,'keep' UNION ALL SELECT g,a FROM t ORDER BY g;" True
        duck
            "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t UNION ALL SELECT 8 AS g,'keep' AS a ORDER BY g,a;"
            False
        duck
            "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t UNION ALL SELECT 8 AS a,'keep' AS g ORDER BY g,a;"
            True
    , testCase "SQLite and DuckDB ordered compounds keep row peers beside VALUES" $ do
        let check dialect move query retain = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , move
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "UPDATE t SET k=20 WHERE k=1;"
        sqlite "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g,a FROM t ORDER BY 1 LIMIT 1;" True
        sqlite "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;" False
        sqlite "VALUES (9,'fixed' COLLATE NOCASE) UNION ALL SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;" True
        duck "SELECT g,a FROM t UNION ALL (VALUES (9,'fixed'),(8,'keep')) ORDER BY 1;" True
        duck "(VALUES (9,'fixed'),(8,'keep')) UNION ALL SELECT g,a FROM t ORDER BY 1,2;" False
        duck
            "SELECT g,a FROM t UNION ALL ((VALUES (9,'fixed' COLLATE NOCASE)) LIMIT 1) ORDER BY 1,2 LIMIT 1;"
            True
    , testCase "DuckDB compound sort observes peers across an independently paged arm" $ do
        let check query retain = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , "UPDATE t SET k=20 WHERE k=1;"
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "SELECT g,a FROM t UNION ALL (SELECT 9,'fixed' ORDER BY 1 LIMIT 1) ORDER BY 1 LIMIT 1;" True
        check "(SELECT 9 AS g,'fixed' AS a LIMIT 1) UNION ALL SELECT g,a FROM t ORDER BY g;" True
        check
            "SELECT g,a FROM t UNION ALL (SELECT 9,'fixed' ORDER BY 1 LIMIT 1) ORDER BY 1,2 LIMIT 1;"
            False
        check
            "(SELECT 9 AS g,'fixed' AS a ORDER BY g LIMIT 1) UNION ALL SELECT g,a FROM t ORDER BY g,a;"
            False
    , testCase "DuckDB ORDER BY ALL compares projected peers" $ do
        let check query retain = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , "UPDATE t SET k=20 WHERE k=1;"
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t) ORDER BY ALL LIMIT 1;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL DESC) ORDER BY ALL LIMIT 1;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1,2 LIMIT 1;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1 OFFSET 1;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY 1) ORDER BY ALL LIMIT 1;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY 1,2) ORDER BY g;" True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY 1) ORDER BY 1,2;" True
        check "((SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1) ORDER BY g;" True
        check "(SELECT g,a FROM t ORDER BY ALL) ORDER BY 1 LIMIT 1;" False
        check "(SELECT g,a FROM t ORDER BY 1) ORDER BY ALL LIMIT 1;" False
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY a,g) ORDER BY ALL LIMIT 1;" True
        check
            "(SELECT g,a COLLATE NOCASE AS a FROM t UNION ALL SELECT 9,'fixed' ORDER BY ALL) ORDER BY 1,2;"
            True
        check "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1,2 COLLATE C;" False
        check "(SELECT g,a FROM t ORDER BY ALL) ORDER BY 1,2 LIMIT 1;" False
        check "(SELECT g,a FROM t ORDER BY ALL) ORDER BY ALL;" False
        check "FROM t SELECT g,a COLLATE NOCASE AS a ORDER BY ALL;" True
        check "SELECT DISTINCT ON (g) g,a COLLATE NOCASE AS a FROM t ORDER BY ALL;" True
        check "SELECT g,a FROM t UNION ALL SELECT 9,'fixed' COLLATE NOCASE ORDER BY ALL OFFSET 1;" True
        check "SELECT g,a FROM t ORDER BY ALL LIMIT 1;" False
        check "SELECT DISTINCT ON (g) g,a FROM t ORDER BY ALL;" False
        check "SELECT g,a FROM t UNION ALL SELECT 9,'fixed' ORDER BY ALL;" False
        check "SELECT g,a COLLATE NOCASE AS x,a COLLATE C AS y FROM t ORDER BY ALL LIMIT 1;" False
    , testCase "DuckDB visible result ordering survives transparent query parentheses" $ do
        let check query retain = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,a INT,b TEXT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                            , "UPDATE t SET k=20 WHERE k=1;"
                            , "UPDATE t SET spare=8;"
                            , query
                            ]
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "(SELECT a,b FROM t ORDER BY a);" True
        check "((SELECT a,b FROM t ORDER BY a));" True
        check "((SELECT a,b FROM t ORDER BY a,b));" False
        check "(SELECT a,b FROM t) ORDER BY 1;" True
        check "(SELECT a,b FROM t) ORDER BY 1,2;" False
        check "(SELECT a,b FROM t) ORDER BY 1 LIMIT 1;" True
        check "(SELECT a,b FROM t) ORDER BY 1,2 LIMIT 1;" False
        check "(SELECT a,b FROM t ORDER BY 1) ORDER BY 1;" True
        check "(SELECT a,b FROM t ORDER BY 1) ORDER BY a;" True
        check "(SELECT a AS x,b AS y FROM t ORDER BY x) ORDER BY 1 LIMIT 1;" True
        check "(SELECT a AS b,b AS a FROM t ORDER BY b) ORDER BY b;" True
        check "(SELECT a AS b,b AS a FROM t ORDER BY b) ORDER BY a;" False
        check "(SELECT a AS x,b AS y FROM t ORDER BY x,y) ORDER BY 2,1;" False
        check "(SELECT t.a AS x,t.b AS y FROM t ORDER BY t.a) ORDER BY x;" True
        check "(SELECT q.a AS x,q.b AS y FROM t AS q ORDER BY q.a DESC) ORDER BY 1 LIMIT 1;" True
        check "(SELECT t.a AS x,t.b AS y FROM t ORDER BY t.a,t.b) ORDER BY x,y;" False
        check "(SELECT t.a AS x,t.b AS y FROM t ORDER BY t.a) ORDER BY y;" False
        check "(SELECT a AS x,b AS y FROM t ORDER BY t.a) ORDER BY x;" False
        check "(SELECT a,b FROM t ORDER BY 1 DESC,1) ORDER BY 1 LIMIT 1;" True
        check "((SELECT a,b FROM t ORDER BY 1)) ORDER BY 1 OFFSET 1;" True
        check "(SELECT a,b FROM t ORDER BY 1,2) ORDER BY 2,1;" False
        check "(SELECT a,b FROM t ORDER BY 2) ORDER BY 1 LIMIT 1;" False
        check "(SELECT a,b FROM t ORDER BY 1) ORDER BY 1,2 LIMIT 1;" False
        check "WITH s AS (SELECT a,b FROM t) (SELECT a,b FROM s ORDER BY a);" True
        check "(SELECT a,b FROM t ORDER BY a) ORDER BY a,b;" False
        check "(SELECT a,b FROM t) UNION ALL SELECT 9,'fixed' ORDER BY 1;" True
        check "SELECT 9,'fixed' UNION ALL (SELECT a,b FROM t) ORDER BY 1;" True
        check "SELECT 9,'fixed' UNION ALL (SELECT a,b FROM t) ORDER BY 1,2;" False
        check "(SELECT a,b FROM t) UNION ALL SELECT 9,'fixed' ORDER BY 1 LIMIT 1;" True
        check "SELECT 9,'fixed' UNION ALL (SELECT a,b FROM t) ORDER BY 1,2 LIMIT 1;" False
    , testCase "SQLite CTAS rowid allocation follows its unordered source" $ do
        let setup =
                [ "CREATE TABLE t(a INT,spare INT);"
                , "INSERT INTO t VALUES(7,0),(8,0);"
                , "UPDATE t SET rowid=20 WHERE rowid=1;"
                , "UPDATE t SET spare=42;"
                ]
            check extra ctas retain = do
                let stmts = setup ++ extra ++ [ctas, "SELECT rowid,a FROM snap ORDER BY rowid;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (BSC.unpack ctas) retain (has (StatementId 3) deps)
                assertBool "unrelated source column is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check [] "CREATE TABLE snap AS SELECT a FROM t;" True
        check [] "CREATE TEMP TABLE snap AS WITH v AS (SELECT a FROM t) SELECT a FROM v;" True
        check ["CREATE VIEW v AS SELECT a FROM t;"] "CREATE TABLE snap AS SELECT a FROM v;" True
        check [] "CREATE TABLE snap AS SELECT a FROM t ORDER BY a;" False
        check [] "CREATE TABLE snap AS SELECT COUNT(a) AS a FROM t;" False
        check
            ["CREATE TABLE snap(a INT);", "INSERT INTO snap VALUES(17);"]
            "CREATE TABLE IF NOT EXISTS snap AS SELECT a FROM t;"
            False
    , testCase "DuckDB bound aliases preserve representative reads without assuming skipped types" $ do
        let check declarations typ values query expect = do
                let stmts =
                        declarations
                            ++ [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a " <> typ <> ",spare INT);"
                               , "INSERT INTO t VALUES(1,0," <> fst values <> ",0),(2,0," <> snd values <> ",0);"
                               , "UPDATE t SET k=20 WHERE k=1;"
                               , "UPDATE t SET spare=42 WHERE k<0;"
                               , query
                               ]
                    move = length declarations + 3
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (declarations, query)) expect (has (StatementId move) deps)
                assertBool "unrelated write stays removable" (not (has (StatementId (move + 1)) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            zeros = ("'0.0'", "'-0.0'")
            ints = ("0", "0")
            float = "CREATE TYPE fx AS FLOAT;"
            page = "SELECT g,a FROM t ORDER BY g,a LIMIT 1;"
        check [float] "fx" zeros page True
        check
            ["CREATE TYPE f0 AS DOUBLE;", "CREATE TYPE fx AS f0;"]
            "fx"
            zeros
            "SELECT DISTINCT a FROM t;"
            True
        check
            ["CREATE SCHEMA sch;", "CREATE TYPE sch.fx AS INTERVAL;"]
            "sch.fx"
            ("INTERVAL '1 month'", "INTERVAL '30 days'")
            page
            True
        check [float, "CREATE TYPE IF NOT EXISTS fx AS INT;"] "fx" zeros page True
        check [float, "CREATE OR REPLACE TYPE fx AS INT;"] "fx" ints page False
        check ["CREATE TYPE IF NOT EXISTS INTEGER AS FLOAT;"] "INTEGER" ints page False
        check [float] "fx" zeros "SELECT COUNT(DISTINCT a) FROM t;" False
    , testCase "DuckDB ALTER TYPE follows the new bound alias, not the previous storage" $ do
        let check declarations table previous values target query expected = do
                let stmts =
                        declarations
                            ++ [ "CREATE TABLE " <> table <> "(k INT,g INT,a " <> previous <> ",spare INT);"
                               , "INSERT INTO " <> table <> " VALUES(1,0," <> fst values <> ",0),(2,0," <> snd values <> ",0);"
                               , "ALTER TABLE " <> table <> " ALTER COLUMN a TYPE " <> target <> ";"
                               , "CREATE UNIQUE INDEX uk ON " <> table <> "(k);"
                               , "UPDATE " <> table <> " SET k=20 WHERE k=1;"
                               , "UPDATE " <> table <> " SET spare=42 WHERE k<0;"
                               , query
                               ]
                    move = length declarations + 5
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (declarations, target, query)) expected (has (StatementId move) deps)
                assertBool "unrelated update remains removable" (not (has (StatementId (move + 1)) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            zeros = ("'0.0'", "'-0.0'")
            float = "CREATE TYPE fx AS FLOAT;"
            integer = "CREATE TYPE ix AS INT;"
            page = "SELECT g,a FROM t ORDER BY g,a LIMIT 1;"
        check [float] "t" "VARCHAR" zeros "fx" page True
        check [float] "t" "DOUBLE" zeros "fx" "SELECT COUNT(DISTINCT a) FROM t;" False
        check [integer] "t" "FLOAT" zeros "ix" page False
        check [float, "CREATE OR REPLACE TYPE fx AS INT;"] "t" "FLOAT" zeros "fx" page False
        let setup =
                [ "CREATE SCHEMA s;"
                , "CREATE TYPE s.fx AS FLOAT;"
                , "CREATE TYPE main.fx AS INT;"
                , "SET search_path='main,s';"
                ]
            sPage = "SELECT g,a FROM s.t ORDER BY g,a LIMIT 1;"
        check setup "s.t" "VARCHAR" zeros "fx" sPage True
        check setup "s.t" "VARCHAR" zeros "memory.fx" sPage True
        check setup "main.t" "VARCHAR" zeros "fx" page False
        check (setup ++ ["CREATE TEMP TYPE fx AS FLOAT;"]) "main.t" "VARCHAR" zeros "fx" page True
        check (setup ++ ["CREATE TEMP TYPE fx AS FLOAT;"]) "main.t" "VARCHAR" zeros "memory.fx" page False
    , testCase "DuckDB ALTER COLUMN TYPE respects live standalone index ownership" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            tab = "CREATE TABLE t(a INT,b INT,c INT);"
            temp = "CREATE TEMP TABLE t(a INT,b INT,c INT);"
            idx = "CREATE INDEX ix ON t(b);"
            alter = "ALTER TABLE t ALTER COLUMN a SET DATA TYPE BIGINT;"
            qualified = "ALTER TABLE memory.main.t ALTER COLUMN a SET DATA TYPE BIGINT;"
        check [tab, idx] alter True
        check [tab, "CREATE UNIQUE INDEX ix ON t(a);"] alter True
        check [tab, "CREATE INDEX ix ON t((b+1));"] alter True
        check [tab, idx] "ALTER TABLE t ALTER COLUMN c TYPE BIGINT;" True
        check
            [tab, idx, "ALTER TABLE t RENAME TO moved;"]
            "ALTER TABLE moved ALTER COLUMN a TYPE BIGINT;"
            True
        check [tab, idx, "DROP INDEX ix;"] alter False
        check [tab, idx, "BEGIN;", "DROP INDEX ix;", "ROLLBACK;"] alter True
        check [tab, "BEGIN;", idx, "ROLLBACK;"] alter False
        check [tab, idx, temp] alter False
        check [tab, idx, temp] qualified True
        check [tab, temp, idx] qualified False
        check [tab, temp, idx] "ALTER TABLE temp.main.t ALTER COLUMN a TYPE BIGINT;" True
        check [tab, "CREATE TABLE u(a INT,b INT,c INT);", "CREATE INDEX ix ON u(b);"] alter False
        check ["CREATE TABLE t(a INT,b INT PRIMARY KEY,c INT);"] alter False
        check ["CREATE TABLE t(a INT,b INT,c INT,UNIQUE(b));"] alter False
    , testCase "DuckDB DROP COLUMN preserves rejection from live standalone indexes on its owner" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            tab = "CREATE TABLE t(a INT,b INT,c INT);"
            temp = "CREATE TEMP TABLE t(a INT,b INT,c INT);"
            idx = "CREATE INDEX ix ON t(b);"
            dropA = "ALTER TABLE t DROP COLUMN a;"
            dropB = "ALTER TABLE t DROP COLUMN b;"
            dropC = "ALTER TABLE t DROP COLUMN c;"
        check [tab, idx] dropA True
        check [tab, idx] dropB True
        check [tab, idx] dropC True
        check [tab, "CREATE INDEX ix ON t((b+1));"] dropC True
        check [tab, idx, "DROP INDEX ix;"] dropA False
        check [tab, idx, "BEGIN;", "DROP INDEX ix;", "ROLLBACK;"] dropA True
        check [tab, "BEGIN;", idx, "ROLLBACK;"] dropB False
        check [tab, idx, temp] dropB False
        check [tab, idx, temp] "ALTER TABLE memory.main.t DROP COLUMN b;" True
        check [tab, temp, idx] "ALTER TABLE memory.main.t DROP COLUMN b;" False
        check [tab, temp, idx] "ALTER TABLE temp.main.t DROP COLUMN b;" True
        check ["CREATE TABLE t(a INT PRIMARY KEY,b INT,c INT);"] dropB False
        check [tab, idx] "ALTER TABLE t ADD COLUMN d INT;" False
    , testCase "DuckDB ALTER COLUMN TYPE respects surviving generated outputs and inputs" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            generated = "CREATE TABLE t(a INT,b INT AS(a+1),c INT);"
            constant = "CREATE TABLE t(a INT,b INT AS(42),c INT);"
            temp = "CREATE TEMP TABLE t(a INT,b INT,c INT);"
            changeA = "ALTER TABLE t ALTER COLUMN a TYPE BIGINT;"
            changeB = "ALTER TABLE t ALTER COLUMN b TYPE BIGINT;"
            dropB = "ALTER TABLE t DROP COLUMN b;"
        check [generated] changeA True
        check [generated] changeB True
        check [generated] "ALTER TABLE t ALTER COLUMN c TYPE BIGINT;" False
        check [constant] changeA False
        check [constant] changeB True
        check ["CREATE TABLE t(a INT,b TEXT AS('a'),c INT);"] changeA False
        check ["CREATE TABLE t(a INT,b INT AS(CASE WHEN FALSE THEN a ELSE 42 END));"] changeA True
        check [generated, dropB] changeA False
        check [generated, "BEGIN;", dropB, "ROLLBACK;"] changeA True
        check [generated, temp] changeA False
        check [generated, temp] "ALTER TABLE memory.main.t ALTER COLUMN a TYPE BIGINT;" True
        check
            [generated, "CREATE TABLE copied AS SELECT * FROM t;"]
            "ALTER TABLE copied ALTER COLUMN b TYPE BIGINT;"
            False
    , testCase "DuckDB ALTER COLUMN TYPE respects actual declaration key members" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            pk = "CREATE TABLE t(a INT PRIMARY KEY,b INT,c INT);"
            uq = "CREATE TABLE t(a INT,b INT,c INT,CONSTRAINT uk UNIQUE(a,b));"
            plain = "CREATE TABLE t(a INT,b INT,c INT);"
            tmp = "CREATE TEMP TABLE t(a INT,b INT,c INT);"
            attach = "ALTER TABLE t ADD PRIMARY KEY(a);"
            changeA = "ALTER TABLE t ALTER COLUMN a TYPE BIGINT;"
            changeB = "ALTER TABLE t ALTER COLUMN b TYPE INT;"
            changeC = "ALTER TABLE t ALTER COLUMN c TYPE BIGINT;"
        check [pk] changeA True
        check [pk] changeB False
        check ["CREATE TABLE t(a INT UNIQUE,b INT,c INT);"] changeA True
        check [uq] changeA True
        check [uq] changeB True
        check [uq] changeC False
        check [plain, attach] changeA True
        check [plain, "BEGIN;", attach, "ROLLBACK;"] changeA False
        check
            [pk, "ALTER TABLE t RENAME COLUMN a TO moved;"]
            "ALTER TABLE t ALTER COLUMN moved TYPE BIGINT;"
            True
        check [pk, tmp] changeA False
        check [pk, tmp] "ALTER TABLE memory.main.t ALTER COLUMN a TYPE BIGINT;" True
        check [plain, "CREATE TABLE IF NOT EXISTS t(a INT PRIMARY KEY,b INT,c INT);"] changeA False
        check
            [pk, "CREATE TABLE copied AS SELECT * FROM t;"]
            "ALTER TABLE copied ALTER COLUMN a TYPE BIGINT;"
            False
    , testCase "DuckDB DROP COLUMN retains a known table-owned key rejection without guessing ownership" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            pk = "CREATE TABLE t(a INT PRIMARY KEY,b INT,c INT);"
            uq = "CREATE TABLE t(a INT,b INT,c INT,CONSTRAINT uk UNIQUE(a,b));"
            tab = "CREATE TABLE t(a INT,b INT,c INT);"
            tmp = "CREATE TEMP TABLE t(a INT,b INT,c INT);"
            attach = "ALTER TABLE t ADD PRIMARY KEY(a);"
            dropA = "ALTER TABLE t DROP COLUMN a;"
            dropC = "ALTER TABLE t DROP COLUMN c;"
        check [pk] dropA True
        check [uq] "ALTER TABLE t DROP COLUMN IF EXISTS b CASCADE;" True
        check [pk] dropC False
        check [uq] dropC False
        check [tab, attach] dropA True
        check [tab, "BEGIN;", attach, "ROLLBACK;"] dropA False
        check [pk, tmp] dropA False
        check [pk, tmp] "ALTER TABLE memory.main.t DROP COLUMN a;" True
        check [pk, "CREATE OR REPLACE TABLE t(a INT,b INT,c INT);"] dropA False
        check
            [pk, "ALTER TABLE t RENAME COLUMN a TO moved;", "ALTER TABLE t ADD COLUMN a INT;"]
            "ALTER TABLE t DROP COLUMN moved;"
            True
        check [pk, "ALTER TABLE t RENAME COLUMN a TO moved;", "ALTER TABLE t ADD COLUMN a INT;"] dropA False
    , testCase "DuckDB column ALTER preserves rejection for live foreign-key child members" $ do
        let check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            parent = "CREATE TABLE p(x INT,y INT,PRIMARY KEY(x,y));"
            child = "CREATE TABLE c(x INT,y INT,z INT,FOREIGN KEY(x,y) REFERENCES p(x,y));"
            unrelated = "CREATE TABLE u(x INT,y INT,z INT);"
            tmp = "CREATE TEMP TABLE c(x INT,y INT,z INT);"
            plain = "CREATE TABLE c(x INT,y INT,z INT);"
            replace = "CREATE OR REPLACE TABLE c(x INT,y INT,z INT);"
            dropY = "ALTER TABLE c DROP COLUMN IF EXISTS y CASCADE;"
            typeX = "ALTER TABLE c ALTER COLUMN x TYPE INT;"
        check [parent, child] dropY True
        check [parent, child] typeX True
        check [parent, child] "ALTER TABLE c DROP COLUMN z;" False
        check [parent, child] "ALTER TABLE c ALTER COLUMN z TYPE BIGINT;" False
        check [parent, child, unrelated] "ALTER TABLE u ALTER COLUMN x TYPE INT;" False
        check [parent, child, tmp] typeX False
        check [parent, child, tmp] "ALTER TABLE memory.main.c ALTER COLUMN x TYPE INT;" True
        check [parent, child, replace] dropY False
        check [parent, child, "BEGIN;", "DROP TABLE c;", plain, "ROLLBACK;"] dropY True
        check [parent, child, "BEGIN;", "DROP TABLE c;", plain, "COMMIT;"] typeX False
        check
            ["CREATE TABLE c(k INT PRIMARY KEY,x INT REFERENCES c(k),z INT);"]
            "ALTER TABLE c DROP COLUMN x CASCADE;"
            True
    , testCase "DuckDB parent schema changes keep only relevant snapshot foreign-key releases" $ do
        let parent = "CREATE TABLE p(k INT PRIMARY KEY,l INT,j INT);"
            child = "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
            copy = "CREATE TABLE saved AS SELECT x FROM c;"
            release = "DROP TABLE c;"
            changes =
                [ ("ALTER TABLE p DROP COLUMN l;", "SELECT p.*,saved.x FROM p,saved;")
                , ("ALTER TABLE p ALTER COLUMN l TYPE BIGINT;", "SELECT typeof(p.l),saved.x FROM p,saved;")
                , ("ALTER TABLE p RENAME COLUMN l TO n;", "SELECT p.n,saved.x FROM p,saved;")
                , ("ALTER TABLE p RENAME TO q;", "SELECT q.l,saved.x FROM q,saved;")
                , ("ALTER TABLE p ALTER COLUMN l SET NOT NULL;", "SELECT p.l,saved.x FROM p,saved;")
                , ("ALTER TABLE p ADD COLUMN n INT NOT NULL DEFAULT 9;", "SELECT p.n,saved.x FROM p,saved;")
                , ("ALTER TABLE p ADD UNIQUE(l);", "SELECT p.l,saved.x FROM p,saved;")
                ]
            check setup target readSql expected = do
                let stmts = setup ++ [release, target, readSql]
                    root = StatementId (length stmts)
                    releaseId = StatementId (length setup + 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertBool "the release is not an opaque barrier" (not (graphHasGlobalBarrier graph))
                assertEqual (show target) expected (has releaseId (backwardSlice root graph))
        forM_ changes $ \(target, readSql) ->
            check [parent, child, copy] target readSql True
        check
            ["CREATE TABLE p(k INT UNIQUE,l INT,j INT);", child, copy]
            "ALTER TABLE p ADD PRIMARY KEY(l);"
            "SELECT p.l,saved.x FROM p,saved;"
            True
        check
            ["CREATE TABLE p(k INT PRIMARY KEY,l INT NOT NULL,j INT);", child, copy]
            "ALTER TABLE p ALTER COLUMN l DROP NOT NULL;"
            "SELECT p.l,saved.x FROM p,saved;"
            True
        check [parent, child] "ALTER TABLE p DROP COLUMN l;" "SELECT * FROM p;" False
        check
            [parent, child, copy]
            "ALTER TABLE p ADD COLUMN n INT;"
            "SELECT p.n,saved.x FROM p,saved;"
            False
        check
            [parent, child, copy]
            "ALTER TABLE p ALTER COLUMN l SET DEFAULT 1;"
            "SELECT p.l,saved.x FROM p,saved;"
            False
        check
            [parent, child, copy, "CREATE TEMP TABLE p(k INT,l INT,j INT);"]
            "ALTER TABLE p DROP COLUMN l;"
            "SELECT p.*,saved.x FROM p,saved;"
            False
    , testCase "DuckDB parent schema replacement respects live bound external foreign keys" $ do
        let parent = "CREATE TABLE p(k INT PRIMARY KEY,l INT,j INT);"
            child = "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
            dropChild = "DROP TABLE c;"
            mutations =
                [ "ALTER TABLE p DROP COLUMN l CASCADE;"
                , "ALTER TABLE p ALTER COLUMN l TYPE BIGINT;"
                , "ALTER TABLE p ALTER COLUMN l SET NOT NULL;"
                , "ALTER TABLE p ADD COLUMN n INT NOT NULL DEFAULT 9;"
                , "ALTER TABLE p ADD UNIQUE(l);"
                , "ALTER TABLE p RENAME COLUMN l TO n;"
                , "ALTER TABLE p RENAME TO q;"
                ]
            check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    alteration = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has alteration (backwardSlice root graph)
        forM_ mutations $ \statement -> do
            check [parent, child] statement True
            check [parent, child, dropChild] statement False
        check [parent, child, "BEGIN;", dropChild, "ROLLBACK;"] "ALTER TABLE p ADD UNIQUE(l);" True
        check [parent, child] "ALTER TABLE p ADD COLUMN n INT;" False
        check [parent, child] "ALTER TABLE p ALTER COLUMN l SET DEFAULT 9;" False
        check
            [parent, child, "CREATE TEMP TABLE p(k INT PRIMARY KEY,l INT,j INT);"]
            "ALTER TABLE p RENAME COLUMN l TO n;"
            False
        check
            [parent, child, "CREATE TEMP TABLE p(k INT PRIMARY KEY,l INT,j INT);"]
            "ALTER TABLE memory.main.p RENAME COLUMN l TO n;"
            True
        check
            ["CREATE TABLE p(k INT PRIMARY KEY,x INT REFERENCES p(k),l INT);"]
            "ALTER TABLE p RENAME COLUMN l TO n;"
            False
    , testCase "DuckDB column changes check known inputs to retained dropped indexes" $ do
        let permanent = "CREATE TABLE t(k INT,a INT,b INT);"
            temporary = "CREATE TEMP TABLE t(k INT,a INT,b INT);"
            index = "CREATE INDEX ix ON t(k);"
            release = "DROP INDEX ix;"
            check setup op rejects = do
                let stmts = setup ++ ["ALTER TABLE t " <> op <> ";", "SELECT 42;"]
                    root = StatementId (length stmts)
                    alteration = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, op)) rejects (graphHasGlobalBarrier graph)
                assertEqual "do not discard the rejected statement" rejects $
                    has alteration (backwardSlice root graph)
        forM_
            [("DROP COLUMN k", "DROP COLUMN a"), ("ALTER COLUMN k TYPE BIGINT", "ALTER COLUMN a TYPE BIGINT")]
            $ \(input, other) -> do
                check [permanent, index, "BEGIN;", release] input True
                check [permanent, index, "BEGIN;", release] other False
                check [permanent, index, "BEGIN;", release, "COMMIT;"] input False
                check [temporary, index, "BEGIN;", release, "COMMIT;"] input True
                check [temporary, index, release, "CREATE OR REPLACE TEMP TABLE t(k INT,a INT,b INT);"] input False
        check [temporary, index, release, "ALTER TABLE t RENAME COLUMN k TO x;"] "DROP COLUMN x" True
        check
            [ temporary
            , index
            , release
            , "ALTER TABLE t RENAME COLUMN k TO x;"
            , "ALTER TABLE t ADD COLUMN k INT;"
            ]
            "ALTER COLUMN k TYPE BIGINT"
            False
    , testCase "DuckDB key additions observe dropped indexes only on the relevant generation" $ do
        let permanent = "CREATE TABLE t(k INT,a INT,b INT);"
            temporary = "CREATE TEMP TABLE t(k INT,a INT,b INT);"
            index = "CREATE INDEX ix ON t(k);"
            release = "DROP INDEX ix;"
            check setup op rejects = do
                let stmts = setup ++ ["ALTER TABLE t " <> op <> ";", "SELECT 42;"]
                    root = StatementId (length stmts)
                    alteration = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, op)) rejects (graphHasGlobalBarrier graph)
                assertEqual "do not discard the rejected statement" rejects $
                    has alteration (backwardSlice root graph)
        forM_ ["ADD UNIQUE(a)", "ADD PRIMARY KEY(a)"] $ \op -> do
            check [permanent, index, "BEGIN;", release] op True
            check [permanent, index, release, "BEGIN;"] op False
            check [permanent, index, "BEGIN;", release, "COMMIT;"] op False
            check [temporary, index, release] op True
            check [temporary, index, "BEGIN;", release, "COMMIT;"] op True
            check [temporary, index, release, "DROP TABLE t;", temporary] op False
            check [temporary, index, release, permanent] op True
        check [temporary, index, release] "RENAME COLUMN a TO z" False
        check [temporary, index, release] "ALTER COLUMN a SET DEFAULT 1" False
    , testCase "DuckDB uses one live index owner for catalog-replacing ALTER and RENAME" $ do
        let table = "CREATE TABLE t(k INT,a INT,b INT);"
            index = "CREATE INDEX ix ON t((k+1));"
            mutations =
                [ "RENAME TO u"
                , "RENAME COLUMN a TO n"
                , "ALTER COLUMN a SET NOT NULL"
                , "ALTER COLUMN a DROP NOT NULL"
                , "ADD UNIQUE(a)"
                , "ADD PRIMARY KEY(a)"
                , "ADD COLUMN n INT NOT NULL DEFAULT 1"
                ]
            check setup op rejects = do
                let stmts = setup ++ ["ALTER TABLE t " <> op <> ";", "SELECT 42;"]
                    root = StatementId (length stmts)
                    alteration = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, op)) rejects (graphHasGlobalBarrier graph)
                assertEqual "alteration needed at an unrelated root" rejects $
                    has alteration (backwardSlice root graph)
        forM_ mutations $ \op -> do
            check [table, index] op True
            check [table, index, "DROP INDEX ix;"] op False
        check [table, index, "BEGIN;", "DROP INDEX ix;", "ROLLBACK;"] "RENAME COLUMN a TO n" True
        check [table, index, "CREATE TEMP TABLE t(k INT,a INT,b INT);"] "RENAME COLUMN a TO n" False
        check [table, "CREATE TABLE u(k INT,a INT);", "CREATE INDEX ix ON u(k);"] "ADD UNIQUE(a)" False
        check [table, index] "ADD COLUMN n INT" False
        check [table, index] "ALTER COLUMN a SET DEFAULT 1" False
    , testCase "DuckDB column rename preserves rejection of owned foreign-key members" $ do
        let parent = "CREATE TABLE p(k INT PRIMARY KEY);"
            child = "CREATE TABLE t(k INT PRIMARY KEY,x INT REFERENCES p(k),z INT);"
            self = "CREATE TABLE t(k INT PRIMARY KEY,x INT REFERENCES t,z INT);"
            uniqueSelf = "CREATE TABLE t(k INT PRIMARY KEY,x INT UNIQUE,y INT REFERENCES t(x),z INT);"
            shadow = "CREATE TEMP TABLE t(k INT,x INT,z INT);"
            check setup target old new rejects = do
                let stmts =
                        setup
                            ++ ["ALTER TABLE " <> target <> " RENAME COLUMN " <> old <> " TO " <> new <> ";", "SELECT 42;"]
                    root = StatementId (length stmts)
                    alteration = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, target, old, new)) rejects (graphHasGlobalBarrier graph)
                assertEqual "rename needed at an unrelated root" rejects $
                    has alteration (backwardSlice root graph)
        check [parent, child] "t" "x" "X" True
        check [parent, child] "t" "k" "n" False
        check [parent, child, shadow] "t" "x" "n" False
        check [parent, child, shadow] "memory.main.t" "x" "n" True
        check [parent, child, "DROP TABLE t;", "CREATE TABLE t(k INT,x INT,z INT);"] "t" "x" "n" False
        check [self] "t" "k" "n" True
        check [self, "ALTER TABLE t RENAME TO u;"] "u" "k" "n" True
        check [self] "t" "z" "n" False
        check [uniqueSelf] "t" "x" "n" True
        check [uniqueSelf] "t" "k" "n" False
    , testCase "DuckDB parent DROP and REPLACE preserve live external foreign-key errors" $ do
        let parent = "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
            child = "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
            mutations =
                [ "DROP TABLE p;"
                , "DROP TABLE IF EXISTS p CASCADE;"
                , "CREATE OR REPLACE TABLE p(k INT PRIMARY KEY,l INT);"
                , "CREATE OR REPLACE TABLE p AS SELECT 7 AS l;"
                ]
            check setup statement raises = do
                let stmts = setup ++ [statement, "SELECT 42;"]
                    root = StatementId (length stmts)
                    lastMutation = StatementId (length stmts - 1)
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show (setup, statement)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has lastMutation (backwardSlice root graph)
        forM_ mutations $ \statement -> do
            check [parent, child] statement True
            check [parent, child, "DROP TABLE c;"] statement False
        check [parent, child] "CREATE TABLE IF NOT EXISTS p(k INT PRIMARY KEY,l INT);" False
        let shadow = [parent, child, "CREATE TEMP TABLE p(k INT PRIMARY KEY,l INT);"]
        check shadow "DROP TABLE p;" False
        check shadow "DROP TABLE memory.main.p;" True
        check shadow "CREATE OR REPLACE TABLE p(k INT PRIMARY KEY,l INT);" True
        check shadow "CREATE OR REPLACE TEMP TABLE p(k INT PRIMARY KEY,l INT);" False
        check
            ["CREATE TABLE p(k INT PRIMARY KEY,x INT REFERENCES p(k),l INT);"]
            "DROP TABLE p CASCADE;"
            False
    , testCase "DuckDB ALTER TYPE with memory alias from a temporary table uses the catalog default" $ do
        let setup =
                [ "CREATE SCHEMA q;"
                , "CREATE TYPE main.fx AS FLOAT;"
                , "CREATE TYPE q.fx AS INT;"
                ]
            check path alias expected = do
                let stmts =
                        setup
                            ++ [ "SET search_path=" <> path <> ";"
                               , "CREATE TEMP TABLE t(k INT,g INT,a VARCHAR,spare INT);"
                               , "INSERT INTO t VALUES(1,0,'0.0',0),(2,0,'-0.0',0);"
                               , "ALTER TABLE t ALTER COLUMN a TYPE " <> alias <> ";"
                               , "CREATE UNIQUE INDEX uk ON t(k);"
                               , "UPDATE t SET k=20 WHERE k=1;"
                               , "UPDATE t SET spare=42 WHERE k<0;"
                               , "SELECT g,a FROM t ORDER BY g,a LIMIT 1;"
                               ]
                    move = length setup + 6
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (BSC.unpack alias) expected (has (StatementId move) deps)
                assertBool "unrelated write remains removable" (not (has (StatementId (move + 1)) deps))
        check "'q,main'" "memory.fx" True
        check "'q,main'" "fx" False
        check "'memory.q,memory.main'" "memory.fx" False
    , testCase "SQLite retains rejected key-column ALTER operations without fencing unrelated additions" $ do
        let check setup alter expected = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) expected (graphHasGlobalBarrier graph)
                when expected $
                    assertBool "keep native error before the unrelated result" $
                        has mutation (backwardSlice root graph)
            table = "CREATE TABLE t(k INT,p INT);"
            unique = "CREATE TABLE t(k INT UNIQUE,p INT);"
            tempShadow = [unique, "CREATE TEMP TABLE t(k INT,p INT);"]
        check [table] "ALTER TABLE t ADD COLUMN q INTEGER PRIMARY KEY;" True
        check [table] "ALTER TABLE t ADD COLUMN q TEXT UNIQUE;" True
        check
            ["CREATE TABLE t(k INTEGER PRIMARY KEY,p INT) WITHOUT ROWID;"]
            "ALTER TABLE t ADD COLUMN q INT UNIQUE;"
            True
        check
            ["CREATE TABLE t(k INTEGER PRIMARY KEY,p INT);"]
            "ALTER TABLE t DROP COLUMN k;"
            True
        check [unique] "ALTER TABLE t DROP COLUMN k;" True
        check ["CREATE TABLE t(k INT,p INT,q INT,UNIQUE(k,p));"] "ALTER TABLE t DROP COLUMN k;" True
        check tempShadow "ALTER TABLE t DROP COLUMN k;" False
        check tempShadow "ALTER TABLE main.t DROP COLUMN k;" True
        check
            [table, "CREATE UNIQUE INDEX uk ON t(k);", "DROP INDEX uk;"]
            "ALTER TABLE t DROP COLUMN k;"
            False
        check [unique] "ALTER TABLE t DROP COLUMN p;" False
        check [table] "ALTER TABLE t ADD COLUMN q INT CHECK(q>0);" False
        check [table] "ALTER TABLE t ADD COLUMN q INT NOT NULL DEFAULT 1;" False
    , testCase "SQLite DROP COLUMN preserves failure from a live bound index" $ do
        let tab = "CREATE TABLE t(a INT,b INT,c INT);"
            check setup alter raises = do
                let stmts = tab : setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                when raises $
                    assertBool "keep native index validation error" $
                        has mutation (backwardSlice root graph)
            plain = "CREATE INDEX ix ON t(b);"
            partial = "CREATE UNIQUE INDEX ix ON t(a) WHERE b > 0;"
            comp = "CREATE INDEX ix ON t(abs(b));"
            cut = "ALTER TABLE t DROP COLUMN b;"
        check [plain] cut True
        check [partial] cut True
        check [comp] cut True
        check [partial] "ALTER TABLE t DROP COLUMN c;" False
        check [partial, "DROP INDEX ix;"] cut False
        check [partial, "DROP INDEX ix;", "CREATE INDEX ix ON t(a);"] cut False
        check [partial, "BEGIN;", "DROP INDEX ix;", "ROLLBACK;"] cut True
        check [partial, "CREATE TEMP TABLE t(a INT,b INT,c INT);"] cut False
        check [partial, "CREATE TEMP TABLE t(a INT,b INT,c INT);"] "ALTER TABLE main.t DROP COLUMN b;" True
        check [partial, "ALTER TABLE t RENAME COLUMN b TO moved;"] "ALTER TABLE t DROP COLUMN moved;" True
        check
            [partial, "ALTER TABLE t RENAME COLUMN b TO moved;", "ALTER TABLE t ADD COLUMN b INT;"]
            cut
            False
        check [partial, "DROP TABLE t;", tab] cut False
        check [plain, "CREATE INDEX IF NOT EXISTS ix ON t(a);"] cut True
    , testCase "SQLite DROP COLUMN preserves a surviving generated column's native error" $ do
        let check setup alter raises = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                when raises $
                    assertBool "keep the rejected alteration" $
                        has mutation (backwardSlice root graph)
            generated = "CREATE TABLE t(a INT,b INT AS (a+1),keep INT);"
            dropInput = "ALTER TABLE t DROP COLUMN a;"
        check [generated] dropInput True
        check ["CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1) STORED,keep INT);"] dropInput True
        check ["CREATE TABLE t(a INT,b TEXT AS (\"a\"),keep INT);"] dropInput True
        check ["CREATE TABLE t(a INT,b TEXT AS ('a'),keep INT);"] dropInput False
        check
            ["CREATE TABLE t(a INT,b INT AS (a+1),c INT AS (b+1),keep INT);"]
            "ALTER TABLE t DROP COLUMN b;"
            True
        check [generated] "ALTER TABLE t DROP COLUMN b;" False
        check [generated, "ALTER TABLE t DROP COLUMN b;"] dropInput False
        check [generated, "BEGIN;", "ALTER TABLE t DROP COLUMN b;", "ROLLBACK;"] dropInput True
        check [generated, "ALTER TABLE t RENAME COLUMN a TO moved;"] "ALTER TABLE t DROP COLUMN moved;" True
        check
            [generated, "ALTER TABLE t RENAME COLUMN a TO moved;", "ALTER TABLE t ADD COLUMN a INT;"]
            dropInput
            False
        check
            ["CREATE TABLE t(a INT,keep INT);", "ALTER TABLE t ADD COLUMN b INT AS (a+1) VIRTUAL;"]
            dropInput
            True
        check [generated, "CREATE TEMP TABLE t(a INT,keep INT);"] dropInput False
        check [generated, "CREATE TEMP TABLE t(a INT,keep INT);"] "ALTER TABLE main.t DROP COLUMN a;" True
        check [generated, "DROP TABLE t;", "CREATE TABLE t(a INT,keep INT);"] dropInput False
    , testCase "SQLite DROP COLUMN checks the known declared column set" $ do
        let check setup alter raises = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            ordinary = "CREATE TABLE t(a INT,b INT);"
            withGenerated = "CREATE TABLE t(a INT,b INT AS (42),c INT);"
            dropA = "ALTER TABLE t DROP COLUMN a;"
            dropB = "ALTER TABLE t DROP COLUMN b;"
            dropC = "ALTER TABLE t DROP COLUMN c;"
        check ["CREATE TABLE t(a INT);"] dropA True
        check ["CREATE TABLE t(a INT,b INT AS (42));"] dropA True
        check ["CREATE TABLE t(a INT,b INT AS (42) STORED,c INT AS (b+1));"] dropA True
        check [withGenerated, dropC] dropA True
        check [withGenerated, "BEGIN;", dropC, "ROLLBACK;"] dropA False
        check ["CREATE TABLE t(a INT,b INT AS (42));", "ALTER TABLE t ADD COLUMN c INT;"] dropA False
        check ["CREATE TABLE t(a INT,b INT AS (42));"] dropB False
        check [ordinary, dropB] dropB True
        check [ordinary, "ALTER TABLE t RENAME COLUMN b TO renamed;"] dropB True
        check
            [ordinary, "ALTER TABLE t RENAME COLUMN b TO renamed;", "ALTER TABLE t ADD COLUMN b INT;"]
            dropB
            False
        check [ordinary, "CREATE TEMP TABLE t(a INT,b INT AS (42));"] dropA True
        check
            [ordinary, "CREATE TEMP TABLE t(a INT,b INT AS (42));"]
            "ALTER TABLE main.t DROP COLUMN a;"
            False
        check ["CREATE TABLE t ([a] INT,B INT);"] "ALTER TABLE t DROP COLUMN [A];" False
        check ["CREATE TABLE s(a,b);", "CREATE TABLE t AS SELECT * FROM s;"] dropA False
    , testCase "SQLite RENAME COLUMN checks the live declaration and rejects views" $ do
        let check setup alter raises = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            tab = "CREATE TABLE t(a INT,b INT);"
            temp = "CREATE TEMP TABLE t(a INT,c INT);"
            view = "CREATE VIEW t AS SELECT a FROM source;"
            source = "CREATE TABLE source(a INT);"
            change = "ALTER TABLE t RENAME COLUMN a TO b;"
            prior = "ALTER TABLE t RENAME COLUMN a TO c;"
        check [tab] change True
        check [tab] "ALTER TABLE t RENAME COLUMN missing TO c;" True
        check [tab] "ALTER TABLE t RENAME COLUMN [a] TO [A];" False
        check [tab, "ALTER TABLE t DROP COLUMN b;"] change False
        check [tab, prior] change True
        check [tab, "BEGIN;", prior, "ROLLBACK;"] "ALTER TABLE t RENAME COLUMN a TO c;" False
        check [tab, temp] change False
        check [tab, temp] "ALTER TABLE main.t RENAME COLUMN a TO b;" True
        check [source, view] change True
        check [source, view, temp] change False
        check
            [source, "CREATE TABLE t AS SELECT *,42 AS b FROM source;"]
            "ALTER TABLE t RENAME COLUMN a TO c;"
            False
    , testCase "SQLite, DuckDB and PostgreSQL preserve a known duplicate ADD COLUMN error" $ do
        let check dialect setup alter throws = do
                let script = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length script)
                    addition = StatementId (length script - 1)
                graph <- analyzeParsed dialect (BSC.unlines script)
                assertEqual (show (dialect, setup, alter)) throws (graphHasGlobalBarrier graph)
                when throws $
                    assertBool "the native failure remains before the unrelated result" $
                        has addition (backwardSlice root graph)
            mainTable = "CREATE TABLE t(k INT);"
            temps = [mainTable, "CREATE TEMP TABLE t(p INT);"]
        forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect -> do
            check dialect [mainTable] "ALTER TABLE t ADD COLUMN k FLOAT;" True
            check dialect ["CREATE TABLE t(\"K\" INT);"] "ALTER TABLE t ADD COLUMN \"K\" FLOAT;" True
            check dialect [mainTable] "ALTER TABLE t ADD COLUMN \"K\" FLOAT;" (dialect /= PostgreSQL)
            check dialect [mainTable] "ALTER TABLE t ADD COLUMN z FLOAT;" False
            check dialect temps "ALTER TABLE t ADD COLUMN k FLOAT;" False
            check
                dialect
                ["CREATE TABLE t(p INT);", "CREATE TEMP TABLE t(k INT);"]
                "ALTER TABLE t ADD COLUMN k FLOAT;"
                True
            check
                dialect
                ["CREATE TABLE t(k INT,p INT);", "ALTER TABLE t DROP COLUMN k;"]
                "ALTER TABLE t ADD COLUMN k FLOAT;"
                False
            check
                dialect
                ["CREATE TABLE t(k INT,p INT);", "BEGIN;", "ALTER TABLE t DROP COLUMN k;", "ROLLBACK;"]
                "ALTER TABLE t ADD COLUMN k FLOAT;"
                True
        check SQLite temps "ALTER TABLE main.t ADD COLUMN k FLOAT;" True
        check DuckDB temps "ALTER TABLE main.t ADD COLUMN k FLOAT;" False
        check DuckDB temps "ALTER TABLE memory.main.t ADD COLUMN k FLOAT;" True
        check PostgreSQL temps "ALTER TABLE public.t ADD COLUMN k FLOAT;" True
        forM_ [DuckDB, PostgreSQL] $ \dialect ->
            check dialect [mainTable] "ALTER TABLE t ADD COLUMN IF NOT EXISTS k FLOAT;" False
    , testCase "DuckDB ADD COLUMN picks comparison peers from a bound alias at the actual table" $ do
        let check declarations create table written query expect = do
                let setup =
                        declarations
                            ++ [ "CREATE " <> create <> "TABLE " <> table <> "(k INT,g INT,spare INT);"
                               , "ALTER TABLE " <> table <> " ADD COLUMN a " <> written <> ";"
                               , "INSERT INTO " <> table <> "(k,g,a,spare) VALUES(1,0,'0.0',0),(2,0,'-0.0',0);"
                               , "CREATE UNIQUE INDEX uk ON " <> table <> "(k);"
                               ]
                    script =
                        setup
                            ++ [ "UPDATE " <> table <> " SET k=20 WHERE k=1;"
                               , "UPDATE " <> table <> " SET spare=42 WHERE k<0;"
                               , query
                               ]
                    move = length setup + 1
                graph <- analyzeParsed DuckDB (BSC.unlines script)
                let deps = backwardSlice (StatementId (length script)) graph
                assertEqual (show (create, table, written, query)) expect (has (StatementId move) deps)
                assertBool "independent spare write remains removable" (not (has (StatementId (move + 1)) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            context =
                [ "CREATE SCHEMA q;"
                , "CREATE TYPE main.fx AS FLOAT;"
                , "CREATE TYPE q.fx AS INT;"
                , "SET search_path='q,main';"
                ]
            page t = "SELECT g,a FROM " <> t <> " ORDER BY g,a LIMIT 1;"
        check context "" "main.t" "fx" (page "main.t") True
        check context "" "q.t" "fx" (page "q.t") False
        check context "TEMP " "t" "memory.fx" (page "t") True
        check context "TEMP " "t" "fx" (page "t") False
        check context "" "main.t" "memory.fx" "SELECT COUNT(DISTINCT a) FROM main.t;" False
    , testCase "DuckDB skipped conditional ADD leaves prior column storage unchanged" $ do
        let check extra written precheck = do
                let setup =
                        extra
                            ++ [ "CREATE TABLE t(k INT,a FLOAT,spare INT);"
                               , "INSERT INTO t VALUES(1,'0.0',0),(2,'-0.0',0);"
                               , "ALTER TABLE t ADD COLUMN IF NOT EXISTS a " <> written <> ";"
                               , "CREATE UNIQUE INDEX uk ON t(k);"
                               , "UPDATE t SET k=20 WHERE k=1;"
                               , "UPDATE t SET spare=42 WHERE k<0;"
                               , "SELECT a FROM t ORDER BY a LIMIT 1;"
                               ]
                    added = length extra + 3
                    move = length extra + 5
                graph <- analyzeParsed DuckDB (BSC.unlines setup)
                let cut = backwardSlice (StatementId (length setup)) graph
                assertEqual (BSC.unpack written) (not precheck) (graphHasGlobalBarrier graph)
                assertBool "retain original FLOAT representation" (has (StatementId move) cut)
                assertEqual
                    "unproven precheck retains rejected or unknown ADD"
                    (not precheck)
                    (has (StatementId added) cut)
                when precheck $
                    assertBool "unrelated update remains removable" (not (has (StatementId (move + 1)) cut))
        check [] "INT" True
        check ["CREATE TYPE known AS INT;"] "known" True
        check [] "missing_type" False
        check [] "INT NOT NULL" False
        check [] "INT DEFAULT missing_col" False
        graph <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [ "CREATE TABLE t(k INT);"
                    , "ALTER TABLE t ADD COLUMN a FLOAT;"
                    , "ALTER TABLE t ADD COLUMN IF NOT EXISTS a INT;"
                    ]
        let kept = backwardSlice (StatementId 3) graph
        assertBool "a retained skip still needs the original column addition" (has (StatementId 2) kept)
    , testCase "DuckDB generated columns with explicit outer casts expose comparison peers" $ do
        let check raw generated values queries retain = do
                let setup =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,raw " <> raw <> ",a " <> generated <> ",spare INT);"
                        , "INSERT INTO t(k,g,raw,spare) VALUES(1,0," <> fst values <> ",0),(2,0," <> snd values <> ",0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=42 WHERE k<0;"
                        ]
                    stmts = setup ++ queries
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (raw, generated, queries)) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            signedZero = ("'0.0'", "'-0.0'")
            page = ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
        check "FLOAT" "AS (CAST(raw AS FLOAT))" signedZero page True
        check "FLOAT" "GENERATED ALWAYS AS ((raw::FLOAT))" signedZero ["SELECT DISTINCT a FROM t;"] True
        check "FLOAT" "AS (TRY_CAST(raw AS FLOAT))" signedZero ["SELECT MIN(a) FROM t;"] True
        check "INTERVAL" "AS (CAST(raw AS INTERVAL))" ("INTERVAL '1 month'", "INTERVAL '30 days'") page True
        check "FLOAT" "INT GENERATED ALWAYS AS (CAST(raw AS FLOAT))" signedZero page False
        check "FLOAT" "AS (CAST(raw AS INT))" signedZero page False
        check "FLOAT" "AS (CAST(raw AS FLOAT))" signedZero ["SELECT COUNT(DISTINCT a) FROM t;"] False
    , testCase "DuckDB CTAS can prove comparison peers from explicit outer casts" $ do
        let create expr =
                "CREATE TABLE t AS SELECT 0 AS k,0 AS g," <> expr <> " AS a,0 AS spare WHERE FALSE;"
            test definitions values queries expected = do
                let setup =
                        definitions
                            ++ [ "CREATE UNIQUE INDEX ix ON t(k);"
                               , "INSERT INTO t VALUES(1,0," <> fst values <> ",0),(2,0," <> snd values <> ",0);"
                               ]
                    moveId = length setup + 1
                    stmts = setup ++ ["UPDATE t SET k=20 WHERE k=1;", "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (definitions, queries)) expected (has (StatementId moveId) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId (moveId + 1)) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            signedZero = ("'0.0'", "'-0.0'")
            exactDistinct = ["SELECT CAST(a AS VARCHAR) FROM (SELECT DISTINCT a FROM t) v;"]
        forM_ ["CAST(0 AS FLOAT)", "(0::DOUBLE)", "TRY_CAST('0' AS FLOAT)"] \expr ->
            test [create expr] signedZero exactDistinct True
        test
            [create "CAST([] AS FLOAT[])"]
            ("['0.0'::FLOAT]", "['-0.0'::FLOAT]")
            ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
            True
        test
            [create "CAST('1 day' AS INTERVAL)"]
            ("INTERVAL '1 month'", "INTERVAL '30 days'")
            ["SELECT CAST(MIN(a) AS VARCHAR) FROM t;"]
            True
        test [create "CAST(0 AS FLOAT)"] signedZero ["SELECT COUNT(DISTINCT a) FROM t;"] False
        test [create "CAST(0 AS INT)"] ("0", "0") exactDistinct False
        test [create "1+2"] ("0", "0") exactDistinct False
        test
            [ "CREATE TABLE t(k INT,g INT,a INT,spare INT);"
            , "CREATE TABLE IF NOT EXISTS t AS SELECT 0 AS k,0 AS g,0::FLOAT AS a,0 AS spare WHERE FALSE;"
            ]
            ("0", "0")
            exactDistinct
            False
    , testCase "DuckDB unordered pages keep indexed row moves at the time of the write" $ do
        let check setup expected = do
                let n = length setup
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines
                            ( setup
                                ++ ["SELECT a FROM t LIMIT 1;", "SELECT a FROM t ORDER BY a LIMIT 1;", "SELECT COUNT(*) FROM t;"]
                            )
                let page = backwardSlice (StatementId (n + 1)) graph
                    ordered = backwardSlice (StatementId (n + 2)) graph
                    count = backwardSlice (StatementId (n + 3)) graph
                    moveSid = StatementId n
                assertEqual (show setup) expected (has moveSid page)
                assertBool "the explicit sort does not use the moved key" (not (has moveSid ordered))
                assertBool "row movement does not change the count" (not (has moveSid count))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            rows = "INSERT INTO t VALUES(1,7),(2,8);"
            move = "UPDATE t SET id=id WHERE id=1;"
            table = "CREATE TABLE t(id INT,a INT);"
            index = "CREATE INDEX ix ON t(id);"
            dropIndex = "DROP INDEX ix;"
        check ["CREATE TABLE t(id INT PRIMARY KEY,a INT);", rows, move] True
        check [table, index, rows, move] True
        check [table, "CREATE INDEX ix ON t(a);", rows, move] False
        check [table, index, rows, dropIndex, move] False
        check [table, index, rows, "BEGIN;", dropIndex, move] True
        check [table, index, rows, "BEGIN;", dropIndex, "COMMIT;", move] False
        check [table, index, rows, dropIndex, "BEGIN;", move] False
        check [table, "CREATE INDEX ix ON t(a);", rows, "BEGIN;", dropIndex, move] False
        check ["CREATE TEMP TABLE t(id INT,a INT);", index, rows, dropIndex, move] True
        pending <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [table, index, rows, "BEGIN;", dropIndex, move, "SELECT a FROM t LIMIT 1;"]
        assertBool "retain both BEGIN and DROP for the selected physical move" $
            all (\sid -> has (StatementId sid) (backwardSlice (StatementId 7) pending)) [4, 5, 6]
        graph <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [table, index, rows, move, dropIndex, "SELECT a FROM t LIMIT 1;"]
        assertBool
            "a later DROP does not undo the earlier move"
            (has (StatementId 4) (backwardSlice (StatementId 6) graph))
        released <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [table, index, rows, dropIndex, "UPDATE t SET id=10,a=70 WHERE id=1;", "SELECT a FROM t LIMIT 1;"]
        assertBool
            "the earlier DROP kept the UPDATE in place"
            (has (StatementId 4) (backwardSlice (StatementId 6) released))
    , testCase "DuckDB cannot slice away a known transaction context error" $ do
        forM_ ["ABORT;", "ABORT WORK;", "ROLLBACK;", "COMMIT;", "END;"] $ \command ->
            forM_ [[], ["BEGIN;", "COMMIT;"]] $ \prefix -> do
                let stmts = prefix ++ [command, "SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertBool "known transaction error fences" (graphHasGlobalBarrier graph)
                assertBool "keep the rejected rollback" $
                    has (StatementId (length stmts - 1)) (backwardSlice (StatementId (length stmts)) graph)
        nested <- analyzeParsed DuckDB "BEGIN; BEGIN; ABORT; SELECT 42;"
        assertBool "nested BEGIN error fences" (graphHasGlobalBarrier nested)
        assertBool "keep the rejected BEGIN" (has (StatementId 2) (backwardSlice (StatementId 4) nested))
        postgres <- analyzeParsed PostgreSQL "ABORT; SELECT 42;"
        assertBool "PostgreSQL only warns without a transaction" (not (graphHasGlobalBarrier postgres))
    , testCase "DuckDB preserves read-only transaction errors only for proven permanent table mutations" $ do
        let declarations = ["CREATE TABLE p(k INT PRIMARY KEY);", "CREATE TEMP TABLE p(k INT PRIMARY KEY);"]
            check begin command shouldFence = do
                let stmts = declarations ++ [begin, command, "SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual "read-only mutation fence" shouldFence (graphHasGlobalBarrier graph)
                assertEqual "root retains rejected mutation" shouldFence $
                    has (StatementId 4) (backwardSlice (StatementId 5) graph)
        forM_ ["BEGIN READ ONLY;", "START TRANSACTION READ ONLY;"] $ \begin -> do
            forM_
                [ "DELETE FROM memory.main.p WHERE FALSE;"
                , "ALTER TABLE memory.main.p ADD COLUMN IF NOT EXISTS k INT;"
                , "CREATE TABLE IF NOT EXISTS p(k INT);"
                ]
                $ \cmd -> check begin cmd True
            forM_
                [ "DELETE FROM p WHERE FALSE;"
                , "ALTER TABLE p ADD COLUMN IF NOT EXISTS k INT;"
                , "CREATE TEMP TABLE IF NOT EXISTS p(k INT);"
                , "DROP TABLE IF EXISTS no_such_relation;"
                ]
                $ \cmd -> check begin cmd False
        check "BEGIN READ WRITE;" "DELETE FROM memory.main.p WHERE FALSE;" False
        forM_ ["COMMIT;", "ROLLBACK;", "ABORT;"] $ \close -> do
            let stmts = declarations ++ ["BEGIN READ ONLY;", close, "TRUNCATE memory.main.p;", "SELECT 42;"]
            graph <- analyzeParsed DuckDB (BSC.unlines stmts)
            assertBool "explicit close clears read-only mode" (not (graphHasGlobalBarrier graph))
    , testCase "DuckDB read-only uses the actual catalog of a view, sequence or index" $ do
        let pairs =
                [
                    ( ["CREATE VIEW v AS SELECT 1;", "CREATE TEMP VIEW v AS SELECT 2;"]
                    , "DROP VIEW IF EXISTS memory.main.v;"
                    , "DROP VIEW IF EXISTS v;"
                    )
                ,
                    ( ["CREATE SEQUENCE s;", "CREATE TEMP SEQUENCE s;"]
                    , "SELECT nextval('memory.main.s');"
                    , "SELECT nextval('s');"
                    )
                ,
                    (
                        [ "CREATE TABLE t(k INT);"
                        , "CREATE TEMP TABLE t(k INT);"
                        , "CREATE INDEX ix ON memory.main.t(k);"
                        , "CREATE INDEX ix ON t(k);"
                        ]
                    , "DROP INDEX IF EXISTS memory.main.ix;"
                    , "DROP INDEX IF EXISTS ix;"
                    )
                ]
        forM_ pairs $ \(setup, permanent, temporary) -> do
            let check command = analyzeParsed DuckDB (BSC.unlines (setup ++ ["BEGIN READ ONLY;", command, "SELECT 42;"]))
            permanentGraph <- check permanent
            temporaryGraph <- check temporary
            assertBool (BSC.unpack permanent) (graphHasGlobalBarrier permanentGraph)
            assertBool (BSC.unpack temporary) (not (graphHasGlobalBarrier temporaryGraph))
    , testCase "DuckDB read-only distinguishes schema writes from a skipped type drop" $ do
        let setup = ["CREATE TYPE mood AS ENUM ('a');", "CREATE TEMP TYPE mood AS ENUM ('b');", "BEGIN READ ONLY;"]
            fenced sql = graphHasGlobalBarrier <$> analyzeParsed DuckDB (BSC.unlines (setup ++ [sql, "SELECT 42;"]))
            check sql expected = fenced sql >>= assertEqual (BSC.unpack sql) expected
        forM_
            [ "CREATE SCHEMA IF NOT EXISTS memory.main;"
            , "DROP SCHEMA IF EXISTS memory.absent;"
            , "CREATE TYPE IF NOT EXISTS mood AS ENUM ('x');"
            , "DROP TYPE IF EXISTS memory.main.mood;"
            ]
            $ \sql -> check sql True
        forM_
            [ "CREATE SCHEMA IF NOT EXISTS temp.main;"
            , "DROP SCHEMA IF EXISTS temp.absent;"
            , "CREATE TEMP TYPE IF NOT EXISTS mood AS ENUM ('x');"
            , "DROP TYPE IF EXISTS mood;"
            , "DROP TYPE IF EXISTS memory.main.absent;"
            ]
            $ \sql -> check sql False
    , testCase "DuckDB comment writes check the actual catalog without widening legal scoped comments" $ do
        let setup =
                [ "CREATE TABLE t(k INT);"
                , "CREATE TEMP TABLE t(k INT);"
                , "CREATE TYPE mood AS ENUM ('a');"
                , "CREATE TEMP TYPE mood AS ENUM ('b');"
                ]
            check dialect mode sql expected = do
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ mode ++ [sql, "SELECT 42;"]))
                assertEqual (BSC.unpack sql) expected (graphHasGlobalBarrier graph)
            readOnly = ["BEGIN READ ONLY;"]
        forM_
            [ "COMMENT ON TABLE memory.main.t IS NULL;"
            , "COMMENT ON COLUMN memory.main.t.k IS NULL;"
            , "COMMENT ON TYPE memory.main.mood IS NULL;"
            ]
            $ \sql -> do
                check DuckDB readOnly sql True
                check DuckDB ["BEGIN READ ONLY;", "ABORT;"] sql False
        forM_
            ["COMMENT ON TABLE t IS NULL;", "COMMENT ON COLUMN t.k IS NULL;", "COMMENT ON TYPE mood IS NULL;"]
            $ \sql -> check DuckDB readOnly sql False
        check DuckDB [] "COMMENT ON SCHEMA main IS NULL;" True
        postgres <- analyzeParsed PostgreSQL "COMMENT ON SCHEMA public IS NULL; SELECT 42;"
        assertBool "PostgreSQL comments retain their scoped model" (not (graphHasGlobalBarrier postgres))
    , testCase "DuckDB rejects dropping its internal schema or a nonempty restricted schema" $ do
        let check statements expected = do
                let stmts = statements ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show statements) expected (graphHasGlobalBarrier graph)
                assertEqual "root retains the rejected drop" expected $
                    has (StatementId (length stmts - 1)) (backwardSlice (StatementId (length stmts)) graph)
            schema = ["CREATE SCHEMA z;"]
            table = schema ++ ["CREATE TABLE z.t(k INT);"]
        forM_
            [ "CREATE TABLE z.t(k INT);"
            , "CREATE VIEW z.v AS SELECT 1;"
            , "CREATE SEQUENCE z.s;"
            , "CREATE TYPE z.m AS ENUM ('a');"
            ]
            $ \member -> do
                check (schema ++ [member, "DROP SCHEMA IF EXISTS memory.z RESTRICT;"]) True
                check (schema ++ [member, "DROP SCHEMA memory.z CASCADE;"]) False
        check (table ++ ["BEGIN;", "DROP TABLE z.t;", "ABORT;", "DROP SCHEMA z;"]) True
        check (table ++ ["DROP TABLE z.t;", "DROP SCHEMA z;"]) False
        check
            (schema ++ ["CREATE TABLE t(k INT);", "CREATE TEMP TABLE other(k INT);", "DROP SCHEMA z;"])
            False
        forM_ ["main", "memory.main", "temp.main", "system.main"] $ \name ->
            check ["DROP SCHEMA IF EXISTS " <> name <> " CASCADE;"] True
        check ["DROP SCHEMA IF EXISTS missing.main;"] False
    , testCase "DuckDB foreign-key binding inherits the child's schema and honors explicit catalogs" $ do
        let setup =
                [ "CREATE SCHEMA z;"
                , "CREATE TABLE z.p(k INT PRIMARY KEY);"
                , "CREATE TABLE main.p(k INT PRIMARY KEY);"
                , "CREATE TEMP TABLE p(k INT PRIMARY KEY);"
                ]
            check declaration rejected = do
                let stmts = setup ++ [declaration, "SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (BSC.unpack declaration) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps only a rejected unrelated CREATE" rejected $
                    has (StatementId 5) (backwardSlice (StatementId 6) graph)
        forM_
            [ "CREATE TABLE z.c(k INT REFERENCES main.p(k));"
            , "CREATE TABLE z.c(k INT, FOREIGN KEY(k) REFERENCES memory.main.p(k));"
            , "CREATE TABLE main.c(k INT REFERENCES temp.p(k));"
            , "CREATE TABLE z.c(k INT REFERENCES temp.main.p(k));"
            , "CREATE TEMP TABLE c(k INT REFERENCES memory.p(k));"
            , "CREATE TEMP TABLE c(k INT REFERENCES memory.z.p(k));"
            ]
            $ \declaration -> check declaration True
        forM_
            [ "CREATE TABLE z.c(k INT REFERENCES p(k));"
            , "CREATE TABLE z.c(k INT REFERENCES memory.p(k));"
            , "CREATE TEMP TABLE c(k INT REFERENCES p(k));"
            , "CREATE TEMP TABLE c(k INT REFERENCES temp.main.p(k));"
            ]
            $ \declaration -> check declaration False
    , testCase "DuckDB foreign keys require a matching declared parent key" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "an unrelated query must retain the rejected CREATE" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
        check
            [ "CREATE TABLE p(k INT);"
            , "CREATE UNIQUE INDEX ix ON p(k);"
            , "CREATE TABLE c(k INT REFERENCES p(k));"
            ]
            True
        check
            [ "CREATE TABLE p(k INT UNIQUE);"
            , "CREATE TABLE c(k INT);"
            , "CREATE TABLE IF NOT EXISTS c(k INT REFERENCES p);"
            ]
            True
        check ["CREATE TABLE p(k INT UNIQUE);", "CREATE TABLE c(k INT REFERENCES p(k));"] False
        check ["CREATE TABLE p(k INT PRIMARY KEY);", "CREATE TABLE c(k INT REFERENCES p);"] False
        check
            [ "CREATE TABLE p(a INT,b INT,PRIMARY KEY(a,b));"
            , "CREATE TABLE c(a INT,b INT,FOREIGN KEY(a,b) REFERENCES p(b,a));"
            ]
            True
        check
            [ "CREATE TABLE p(a INT,b INT,PRIMARY KEY(a,b),UNIQUE(b,a));"
            , "CREATE TABLE c(a INT,b INT,FOREIGN KEY(a,b) REFERENCES p(b,a));"
            ]
            False
        check ["CREATE TABLE p(a INT PRIMARY KEY,b INT REFERENCES p(a));"] False
    , testCase "DuckDB foreign keys reject bound views and parents still known dropped" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains a definite invalid foreign-key declaration" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            declared = "CREATE TABLE memory.main.p(k INT PRIMARY KEY);"
            view = "CREATE VIEW memory.main.p AS SELECT 9 AS k;"
            dropTable = "DROP TABLE memory.main.p;"
            dropView = "DROP VIEW memory.main.p;"
            child = "CREATE TABLE c(k INT REFERENCES p(k));"
        check [view, "CREATE TABLE c(k INT);", "CREATE TABLE IF NOT EXISTS c(k INT REFERENCES p(k));"] True
        check [declared, dropTable, child] True
        check [view, dropView, child] True
        check [declared, dropTable, "SELECT 1 WHERE false;", child] True
        check
            [declared, "BEGIN;", dropTable, "SELECT 1 WHERE false;", "COMMIT;", "SELECT 2 WHERE false;", child]
            True
        check [declared, "BEGIN;", dropTable, "COMMIT;", declared, child] False
        check [declared, dropTable, "CREATE TABLE unrelated(k INT);", child] False
        check [view, dropView, declared, child] False
        check [declared, "BEGIN;", dropTable, "ABORT;", child] False
        check [declared, "CREATE TEMP VIEW p AS SELECT 4 AS k;", child] False
        check [declared, dropTable, "CREATE TABLE p(k INT PRIMARY KEY,j INT REFERENCES p(k));"] False
    , testCase "DuckDB CREATE checks table and view collisions in the actual destination slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains an unrelated rejected CREATE" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            table = "CREATE TABLE t(k INT);"
            view = "CREATE VIEW t AS SELECT 9 AS k;"
        forM_ [table, view] $ \existing -> do
            check [existing, table] True
            check [existing, view] True
            check [existing, "CREATE TABLE IF NOT EXISTS t(k INT);"] False
            check [existing, "CREATE VIEW IF NOT EXISTS t AS SELECT 9 AS k;"] False
        check [table, "CREATE OR REPLACE VIEW t AS SELECT 9 AS k;"] True
        check [view, "CREATE OR REPLACE TABLE t(k INT);"] True
        check [table, "CREATE OR REPLACE TABLE t(k INT);"] False
        check [view, "CREATE OR REPLACE VIEW t AS SELECT 9 AS k;"] False
        check ["CREATE TEMP VIEW t AS SELECT 9 AS k;", "CREATE TABLE memory.main.t(k INT);"] False
        check ["CREATE SEQUENCE t;", table] False
        check ["BEGIN;", table, "ABORT;", view] False
        check [table, "BEGIN;", "DROP TABLE t;", "ABORT;", view] True
    , testCase "DuckDB CREATE INDEX checks its actual table namespace for both CREATE modes" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains an unrelated rejected CREATE INDEX" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            tables =
                [ "CREATE SCHEMA z;"
                , "CREATE TABLE u(k INT);"
                , "CREATE TABLE v(k INT);"
                , "CREATE TABLE z.v(k INT);"
                , "CREATE TEMP TABLE v(k INT);"
                , "CREATE UNIQUE INDEX ix ON memory.main.u(k);"
                ]
        forM_ ["CREATE INDEX ix", "CREATE OR REPLACE INDEX ix"] $ \prefix -> do
            check (tables ++ [prefix <> " ON memory.main.u(k);"]) True
            check (tables ++ [prefix <> " ON memory.main.v(k);"]) True
            check (tables ++ [prefix <> " ON z.v(k);"]) False
            check (tables ++ [prefix <> " ON temp.main.v(k);"]) False
            check (tables ++ ["DROP INDEX memory.main.ix;", prefix <> " ON memory.main.v(k);"]) False
            check
                (tables ++ ["BEGIN;", "DROP INDEX memory.main.ix;", "ABORT;", prefix <> " ON memory.main.v(k);"])
                True
    , testCase "DuckDB ordinary CREATE TYPE rejects only the known actual slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains an unrelated rejected type declaration" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            old = "CREATE TYPE m AS ENUM('a');"
            new = "CREATE TYPE memory.main.m AS ENUM('b');"
            temp = "CREATE TEMP TYPE m AS ENUM('t');"
        check [old, new] True
        check [temp, "CREATE TEMP TYPE temp.main.m AS ENUM('b');"] True
        check [old, "CREATE TYPE m AS INTEGER;"] True
        check [old, "BEGIN;", "DROP TYPE m;", "ABORT;", new] True
        check [temp, new] False
        check [old, "CREATE SCHEMA z;", "CREATE TYPE memory.z.m AS ENUM('b');"] False
        check [old, "DROP TYPE m;", new] False
        check [old, "CREATE TYPE IF NOT EXISTS m AS ENUM('b');"] False
        check [old, "CREATE OR REPLACE TYPE m AS ENUM('b');"] False
    , testCase "DuckDB ordinary CREATE SEQUENCE rejects only a live definition in the actual slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains an unrelated rejected CREATE SEQUENCE" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            old = "CREATE SEQUENCE s START 10;"
            new = "CREATE SEQUENCE memory.main.s START 20;"
            temp = "CREATE TEMP SEQUENCE s START 30;"
        check [old, new] True
        check [temp, "CREATE TEMP SEQUENCE temp.main.s START 20;"] True
        check [old, "BEGIN;", "DROP SEQUENCE s;", "ABORT;", new] True
        check [old, "DROP SEQUENCE s;", new] False
        check [temp, new] False
        check [old, "CREATE SCHEMA z;", "USE memory.z;", "CREATE SEQUENCE s START 20;"] False
        check ["CREATE TABLE s(k INT);", old] False
        check [old, "CREATE SEQUENCE IF NOT EXISTS s START 20;"] False
        check [old, "CREATE OR REPLACE SEQUENCE s START 20;"] False
    , testCase "DuckDB CREATE SCHEMA preserves known collisions and restrictive replacement" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains an unrelated rejected CREATE SCHEMA" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            old = "CREATE SCHEMA z;"
            qualified = "CREATE SCHEMA memory.z;"
            replace = "CREATE OR REPLACE SCHEMA memory.z;"
        check [old, qualified] True
        check [old, "BEGIN;", "DROP SCHEMA z;", "ABORT;", qualified] True
        check [old, "DROP SCHEMA z;", qualified] False
        check ["BEGIN;", old, "ABORT;", qualified] False
        check [old, replace] False
        forM_
            [ "CREATE TABLE z.t(k INT);"
            , "CREATE VIEW z.v AS SELECT 1;"
            , "CREATE TYPE z.m AS ENUM('a');"
            , "CREATE SEQUENCE z.s;"
            ]
            $ \member -> do
                check [old, member, replace] True
                check [old, member, "CREATE SCHEMA IF NOT EXISTS memory.z;"] False
        check [old, "CREATE TABLE main.t(k INT);", replace] False
        check [old, "CREATE TEMP TABLE t(k INT);", replace] False
        check [old, "CREATE TABLE z.t(k INT);", "DROP TABLE z.t;", replace] False
        forM_ ["main", "memory.main", "temp.main"] $ \internal -> do
            check ["CREATE SCHEMA " <> internal <> ";"] True
            check ["CREATE OR REPLACE SCHEMA " <> internal <> ";"] True
            check ["CREATE SCHEMA IF NOT EXISTS " <> internal <> ";"] False
    , testCase "DuckDB preserves bound type removal errors but does not make casts owners" $ do
        let old = "CREATE TYPE m AS ENUM('a');"
            column = "CREATE TABLE t(k m);"
            check input rejected = do
                let stmts = old : input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains the rejected type mutation" rejected $
                    has (StatementId (length input + 1)) (backwardSlice (StatementId (length stmts)) graph)
        forM_
            [ "DROP TYPE m;"
            , "DROP TYPE IF EXISTS memory.main.m RESTRICT;"
            , "CREATE OR REPLACE TYPE memory.main.m AS ENUM('b');"
            ]
            $ \mutation -> do
                check [column, mutation] True
                check ["CREATE TABLE t(k STRUCT(v m[]));", mutation] True
                check ["CREATE TYPE n AS m;", mutation] True
                check [column, "BEGIN;", "DROP TABLE t;", "ABORT;", mutation] True
                check [column, "DROP TABLE t;", mutation] False
                check ["CREATE TABLE t AS SELECT 'a'::m AS k;", mutation] False
                check ["CREATE TABLE t(k m, x INT);", "ALTER TABLE t RENAME COLUMN x TO y;", mutation] False
                check [column, "ALTER TABLE t ADD COLUMN x INT;", mutation] False
        check [column, "DROP TYPE m CASCADE;"] False
        check [column, "CREATE TYPE IF NOT EXISTS m AS ENUM('b');"] False
    , testCase "DuckDB explicitly repeated DROP checks a current release of its own slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains a repeated DROP in a vacant slot" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            matrix =
                [ (["CREATE TYPE z AS ENUM('a');"], "TYPE", "memory.main.z")
                , (["CREATE TEMP TYPE z AS ENUM('a');"], "TYPE", "temp.main.z")
                , (["CREATE SEQUENCE z;"], "SEQUENCE", "memory.main.z")
                , (["CREATE TEMP SEQUENCE z;"], "SEQUENCE", "temp.main.z")
                , (["CREATE TABLE t(k INT);", "CREATE INDEX z ON t(k);"], "INDEX", "memory.main.z")
                , (["CREATE TEMP TABLE t(k INT);", "CREATE INDEX z ON t(k);"], "INDEX", "temp.main.z")
                , (["CREATE SCHEMA z;"], "SCHEMA", "memory.z")
                ]
        forM_ matrix $ \(setup, kind, slot) -> do
            let dropIt = "DROP " <> kind <> " " <> slot <> ";"
            check (setup ++ [dropIt, dropIt]) True
            check (setup ++ [dropIt, "SELECT 1 WHERE false;", dropIt]) True
            check
                (setup ++ ["BEGIN;", dropIt, "SELECT 1 WHERE false;", "COMMIT;", "SELECT 2 WHERE false;", dropIt])
                True
            check (setup ++ [dropIt, "DROP " <> kind <> " IF EXISTS " <> slot <> ";"]) False
            check (setup ++ ["BEGIN;", dropIt, "ABORT;", dropIt]) False
            check (setup ++ [dropIt, "BEGIN;", "COMMIT;", dropIt]) False
            check (setup ++ [dropIt, "CREATE TABLE unrelated(k INT);", dropIt]) False
        check
            [ "CREATE SEQUENCE z;"
            , "CREATE TEMP SEQUENCE z;"
            , "DROP SEQUENCE memory.main.z;"
            , "DROP SEQUENCE z;"
            ]
            False
    , testCase "DuckDB table and view re-drops accept the same catalog-transparent gaps" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains the rejected relation re-drop" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            matrix =
                [ (["CREATE TABLE t(k INT);"], "TABLE", "memory.main.t")
                , (["CREATE VIEW t AS SELECT 1 AS k;"], "VIEW", "memory.main.t")
                , (["CREATE TEMP TABLE t(k INT);"], "TABLE", "temp.main.t")
                , (["CREATE TEMP VIEW t AS SELECT 1 AS k;"], "VIEW", "temp.main.t")
                , (["CREATE SCHEMA z;", "CREATE TABLE z.t(k INT);"], "TABLE", "memory.z.t")
                ]
        forM_ matrix $ \(setup, kind, slot) -> do
            let dropIt = "DROP " <> kind <> " " <> slot <> ";"
                skip = "DROP " <> kind <> " IF EXISTS " <> slot <> ";"
            check (setup ++ [dropIt, dropIt]) True
            check (setup ++ [dropIt, "SELECT 1 WHERE false;", dropIt]) True
            check (setup ++ ["BEGIN;", dropIt, "SELECT 1 WHERE false;", "COMMIT;", dropIt]) True
            check (setup ++ ["BEGIN;", dropIt, "ABORT;", dropIt]) False
            check (setup ++ [dropIt, "SELECT 1 WHERE false;", skip]) False
            check (setup ++ [dropIt, "BEGIN;", "COMMIT;", dropIt]) False
            check (setup ++ [dropIt, "CREATE TABLE unrelated(k INT);", dropIt]) False
    , testCase "DuckDB ALTER TABLE distinguishes a missing exact relation from optional columns" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps a rejected ALTER TABLE" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            setup = ["CREATE TABLE t(k INT);"]
            release = ["DROP TABLE memory.main.t;", "SELECT 1 WHERE false;"]
            alter clause = "ALTER TABLE memory.main.t " <> clause <> ";"
        forM_
            [ "ADD COLUMN x INT;"
            , "ADD COLUMN IF NOT EXISTS x INT;"
            , "DROP COLUMN IF EXISTS x;"
            , "ALTER COLUMN k SET DEFAULT 1;"
            ]
            $ \action -> check (setup ++ release ++ ["ALTER TABLE memory.main.t " <> action]) True
        check (setup ++ release ++ ["ALTER TABLE IF EXISTS memory.main.t ADD COLUMN x INT;"]) False
        check (setup ++ ["BEGIN;", "DROP TABLE memory.main.t;", "COMMIT;", alter "ADD COLUMN x INT"]) True
        check
            (setup ++ ["BEGIN;", "DROP TABLE memory.main.t;", "ROLLBACK;", alter "ADD COLUMN x INT"])
            False
        check (setup ++ release ++ ["CREATE TABLE other(k INT);", alter "ADD COLUMN x INT"]) False
        check
            (setup ++ ["CREATE TEMP TABLE t(k INT);"] ++ release ++ ["ALTER TABLE t ADD COLUMN x INT;"])
            False
    , testCase "DuckDB COMMENT ON checks an exact released metadata target" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps a rejected comment" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            matrix =
                [ ("CREATE TABLE t(k INT);", "DROP TABLE memory.main.t;", "COMMENT ON TABLE memory.main.t IS 'x';")
                , ("CREATE TABLE t(k INT);", "DROP TABLE memory.main.t;", "COMMENT ON COLUMN memory.main.t.k IS 'x';")
                ,
                    ( "CREATE TEMP TABLE t(k INT);"
                    , "DROP TABLE temp.main.t;"
                    , "COMMENT ON COLUMN temp.main.t.k IS 'x';"
                    )
                ,
                    ( "CREATE VIEW t AS SELECT 1 AS k;"
                    , "DROP VIEW memory.main.t;"
                    , "COMMENT ON VIEW memory.main.t IS 'x';"
                    )
                , ("CREATE TYPE t AS ENUM('v');", "DROP TYPE memory.main.t;", "COMMENT ON TYPE memory.main.t IS 'x';")
                ]
        forM_ matrix $ \(setup, dropIt, target) -> do
            check [setup, dropIt, "SELECT 1 WHERE false;", target] True
            check [setup, "BEGIN;", dropIt, "COMMIT;", target] True
            check [setup, "BEGIN;", dropIt, "ABORT;", target] False
            check [setup, dropIt, "CREATE TABLE other(k INT);", target] False
        check
            [ "CREATE TABLE t(k INT);"
            , "CREATE TEMP TABLE t(k INT);"
            , "DROP TABLE memory.main.t;"
            , "COMMENT ON TABLE temp.main.t IS 'x';"
            ]
            False
    , testCase "SQLite exact released relation slots remain vacant across catalog reads" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps the rejected SQLite statement" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            readOnly = "SELECT 1 WHERE false;"
        forM_
            [ ("CREATE TABLE t(k INT);", "TABLE", "main.t")
            , ("CREATE TEMP TABLE t(k INT);", "TABLE", "temp.t")
            , ("CREATE VIEW t AS SELECT 1 AS k;", "VIEW", "main.t")
            , ("CREATE TEMP VIEW t AS SELECT 1 AS k;", "VIEW", "temp.t")
            ]
            $ \(setup, kind, slot) -> do
                let d = "DROP " <> kind <> " " <> slot <> ";"
                check [setup, d, readOnly, d] True
                check [setup, d, readOnly, "DROP " <> kind <> " IF EXISTS " <> slot <> ";"] False
                check [setup, "BEGIN;", d, "ROLLBACK;", readOnly, d] False
                check [setup, "BEGIN;", d, "COMMIT;", readOnly, d] False
                check [setup, d, "CREATE TABLE other(k INT);", d] False
        check
            ["CREATE TABLE t(k INT);", "DROP TABLE main.t;", readOnly, "ALTER TABLE main.t ADD COLUMN x INT;"]
            True
        check
            [ "CREATE TEMP TABLE t(k INT, x INT);"
            , "DROP TABLE temp.t;"
            , readOnly
            , "ALTER TABLE temp.t DROP COLUMN x;"
            ]
            True
        check
            [ "CREATE TABLE t(k INT);"
            , "CREATE TEMP TABLE t(k INT);"
            , "DROP TABLE main.t;"
            , readOnly
            , "ALTER TABLE temp.t ADD COLUMN x INT;"
            ]
            False
    , testCase "SQLite exact index and trigger re-drops retain their native rejection" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root retains rejected index or trigger drop" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            matrix =
                [ (["CREATE TABLE main.t(k INT);", "CREATE INDEX main.z ON t(k);"], "INDEX", "main.z")
                , (["CREATE TABLE temp.t(k INT);", "CREATE INDEX temp.z ON t(k);"], "INDEX", "temp.z")
                ,
                    (
                        [ "CREATE TABLE main.t(k INT);"
                        , "CREATE TRIGGER main.z AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
                        ]
                    , "TRIGGER"
                    , "main.z"
                    )
                ,
                    (
                        [ "CREATE TABLE temp.t(k INT);"
                        , "CREATE TEMP TRIGGER z AFTER INSERT ON temp.t BEGIN SELECT new.k; END;"
                        ]
                    , "TRIGGER"
                    , "temp.z"
                    )
                ]
        forM_ matrix $ \(setup, kind, slot) -> do
            let dropIt = "DROP " <> kind <> " " <> slot <> ";"
            check (setup ++ [dropIt, dropIt]) True
            check (setup ++ [dropIt, "SELECT 1 WHERE false;", dropIt]) True
            check
                (setup ++ [dropIt, "SELECT 1 WHERE false;", "DROP " <> kind <> " IF EXISTS " <> slot <> ";"])
                False
            check (setup ++ ["BEGIN;", dropIt, "ROLLBACK;", dropIt]) False
            check (setup ++ [dropIt, "CREATE TABLE other(k INT);", dropIt]) False
    , testCase "SQLite unconditional DROP distinguishes the other class in a shared explicit slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps a missing SQLite object rejection" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            matrix =
                [ (["CREATE TABLE main.t(k INT);"], "INDEX", "main.t")
                , (["CREATE TEMP VIEW t AS SELECT 1;"], "INDEX", "temp.t")
                , (["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);"], "TABLE", "main.t")
                , (["CREATE TABLE temp.u(k INT);", "CREATE INDEX temp.t ON u(k);"], "VIEW", "temp.t")
                ]
        forM_ matrix $ \(setup, kind, slot) -> do
            check (setup ++ ["DROP " <> kind <> " " <> slot <> ";"]) True
            check (setup ++ ["DROP " <> kind <> " IF EXISTS " <> slot <> ";"]) False
        check
            [ "CREATE TABLE main.t(k INT);"
            , "CREATE TABLE temp.u(k INT);"
            , "CREATE INDEX temp.t ON u(k);"
            , "DROP INDEX temp.t;"
            ]
            False
        check
            [ "CREATE TABLE main.t(k INT);"
            , "CREATE TRIGGER main.t AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
            , "DROP TRIGGER main.t;"
            ]
            False
    , testCase "SQLite ALTER TABLE rejects a live index in its exact table slot" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps a rejected ALTER TABLE" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
        forM_
            [ (["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);"], "main.t")
            , (["CREATE TABLE temp.u(k INT);", "CREATE INDEX temp.t ON u(k);"], "temp.t")
            ]
            $ \(setup, slot) ->
                forM_ ["ADD COLUMN x INT", "DROP COLUMN k", "RENAME TO moved", "RENAME COLUMN k TO x"] $ \change ->
                    check (setup ++ ["ALTER TABLE " <> slot <> " " <> change <> ";"]) True
        check
            [ "CREATE TABLE main.u(k INT);"
            , "CREATE INDEX main.t ON u(k);"
            , "CREATE TEMP TABLE t(k INT);"
            , "ALTER TABLE t ADD COLUMN x INT;"
            ]
            False
        check
            [ "CREATE TABLE main.u(k INT);"
            , "CREATE INDEX main.t ON u(k);"
            , "CREATE TEMP TABLE t(k INT);"
            , "ALTER TABLE temp.t RENAME TO moved;"
            ]
            False
    , testCase "SQLite CREATE TRIGGER preserves a missing exact owner or an occupied trigger name" $ do
        let check input rejected = do
                let stmts = input ++ ["SELECT 42;"]
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show input) rejected (graphHasGlobalBarrier graph)
                assertEqual "root keeps a rejected CREATE TRIGGER" rejected $
                    has (StatementId (length input)) (backwardSlice (StatementId (length stmts)) graph)
            mainTable = "CREATE TABLE main.t(k INT);"
            tempTable = "CREATE TABLE temp.t(k INT);"
            dropIt = "DROP TABLE main.t;"
            trig = "CREATE TRIGGER q AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
            conditional = "CREATE TRIGGER IF NOT EXISTS q AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
        check [mainTable, dropIt, "SELECT 1 WHERE false;", trig] True
        check ["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);", tempTable, trig] True
        check [mainTable, "BEGIN;", dropIt, "ROLLBACK;", trig] False
        check [mainTable, trig, trig] True
        check [mainTable, trig, conditional] False
        check
            [ mainTable
            , trig
            , "CREATE TABLE main.u(k INT);"
            , "CREATE TRIGGER q AFTER INSERT ON main.u BEGIN SELECT new.k; END;"
            ]
            True
        check
            [mainTable, trig, tempTable, "CREATE TRIGGER q AFTER INSERT ON temp.t BEGIN SELECT new.k; END;"]
            False
        check [mainTable, trig, "DROP TRIGGER main.q;", trig] False
    , testCase "DuckDB rollback keeps earlier transaction closes without their bodies" $ do
        let stmts =
                [ "CREATE TABLE p(k INT,l INT);"
                , "INSERT INTO p VALUES(1,7);"
                , "CREATE TABLE q(k INT PRIMARY KEY);"
                , "CREATE TABLE c(x INT REFERENCES q(k));"
                , "INSERT INTO q VALUES(10);"
                , "BEGIN;"
                , "TRUNCATE q;"
                , "COMMIT;"
                , "BEGIN;"
                , "CREATE TABLE unused(x INT);"
                , "COMMIT;"
                , "BEGIN;"
                , "DROP TABLE p;"
                , "ROLLBACK;"
                , "BEGIN;"
                , "COMMIT;"
                , "SELECT p.l,(SELECT COUNT(*) FROM q) FROM p;"
                ]
        graph <- analyzeParsed DuckDB (BSC.unlines stmts)
        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        assertEqual
            "opener has just the previous close"
            (Set.singleton (StatementId 11))
            $ dependenciesFor (StatementId 12) graph
        assertEqual
            "close has just its own opener"
            (Set.singleton (StatementId 12))
            $ dependenciesFor (StatementId 14) graph
        let retained = backwardSlice (StatementId 17) graph
        forM_ [6, 8, 9, 11, 12, 14] $ \sid -> assertBool ("retain boundary " <> show sid) (has (StatementId sid) retained)
        forM_ [10, 13, 15, 16] $ \sid -> assertBool ("prune " <> show sid) (not (has (StatementId sid) retained))
    , testCase "only selected DuckDB openers keep the previous explicit transaction" $ do
        let stmts = "BEGIN; CREATE TABLE noise(k INT); COMMIT; BEGIN; SELECT 42;"
        graph <- analyzeParsed DuckDB stmts
        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        assertEqual
            "pure SELECT does not need transaction controls"
            (Set.singleton (StatementId 5))
            (backwardSlice (StatementId 5) graph)
        assertEqual
            "the open transaction can replay without unrelated writes"
            (Set.singleton (StatementId 3))
            $ dependenciesFor (StatementId 4) graph
        sqlite <- analyzeParsed SQLite stmts
        assertEqual "unrelated dialect does not chain BEGIN" Set.empty $
            dependenciesFor (StatementId 4) sqlite
    , testCase "DuckDB autocommit parent deletes depend on the previous close only for incoming keys" $ do
        let setup child =
                [ "CREATE TABLE p(k INT PRIMARY KEY);"
                , "CREATE TABLE p_child(k INT REFERENCES p(k));"
                , "CREATE TABLE q(k INT PRIMARY KEY);"
                , child
                , "BEGIN;"
                , "TRUNCATE p;"
                , "COMMIT;"
                , "DELETE FROM q_child;"
                ]
            result = "SELECT (SELECT COUNT(*) FROM p),(SELECT COUNT(*) FROM q);"
            check child write needsClose = do
                graph <- analyzeParsed DuckDB (BSC.unlines (setup child ++ [write, result]))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "parent write depends on the previous close" needsClose $
                    has (StatementId 7) (dependenciesFor (StatementId 9) graph)
            referencing = "CREATE TABLE q_child(k INT REFERENCES q(k));"
            unrelated = "CREATE TABLE q_child(k INT);"
            delete = "DELETE FROM q;"
            merge = "MERGE INTO q USING (VALUES (9)) s(k) USING(k) WHEN MATCHED THEN DELETE;"
            insertOnly = "MERGE INTO q USING (VALUES (9)) s(k) USING(k) WHEN NOT MATCHED THEN INSERT VALUES (s.k);"
        forM_ [delete, merge] $ \write -> do
            check referencing write True
            check unrelated write False
        check referencing insertOnly False
    , testCase "DuckDB UPDATE keeps the relevant transaction closures of a dropped index" $ do
        let setup =
                [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                , "CREATE INDEX ix ON p(l);"
                , "INSERT INTO p VALUES(1,7),(2,8);"
                , "CREATE TABLE q(k INT PRIMARY KEY);"
                , "CREATE TABLE c(x INT REFERENCES q(k));"
                , "INSERT INTO q VALUES(10);"
                ]
            ending =
                ["UPDATE p SET l=9 WHERE k=1;", "SELECT p.l,(SELECT COUNT(*) FROM q) FROM p ORDER BY p.k LIMIT 1;"]
            check middle required unused = do
                let stmts = setup ++ middle ++ ending
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let retained = backwardSlice (StatementId (length stmts)) graph
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                forM_ required $ \sid -> assertBool ("retain boundary " <> show sid) (has (StatementId sid) retained)
                forM_ unused $ \sid -> assertBool ("prune " <> show sid) (not (has (StatementId sid) retained))
            release = "DROP INDEX ix;"
            side = "TRUNCATE q;"
        check ["BEGIN;", side, "COMMIT;", "BEGIN;", release] [7, 9, 10, 11] []
        check ["BEGIN;", release, side, "COMMIT;", "BEGIN;", "ROLLBACK;"] [7, 8, 10] [11, 12]
        check ["BEGIN;", side, "COMMIT;", release] [7, 9, 10] []
        check [release, "BEGIN;", side, "COMMIT;"] [7, 8] [10]
        check ["BEGIN;", side, "ROLLBACK;", "BEGIN;", release, "COMMIT;"] [9, 10, 11, 12] [8]
    , testCase "DuckDB table materialization preserves the delivered row order" $ do
        let setup =
                [ "CREATE TABLE t(id INT PRIMARY KEY,a INT,spare INT);"
                , "INSERT INTO t VALUES(1,7,0),(2,8,0);"
                , "UPDATE t SET id=20 WHERE id=1;"
                , "UPDATE t SET spare=42;"
                ]
            check body expected = do
                let stmts = setup ++ body ++ ["SELECT rowid,a FROM snap ORDER BY rowid;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 3) deps)
                assertBool "the source's spare payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check ["CREATE TABLE snap AS SELECT a FROM t;"] True
        check ["CREATE TEMP TABLE snap AS WITH v AS (SELECT a FROM t) SELECT a FROM v;"] True
        check ["CREATE TABLE snap(a INT);", "INSERT INTO snap SELECT a FROM t;"] True
        check
            [ "CREATE VIEW v AS SELECT a FROM t;"
            , "CREATE TABLE snap(a INT);"
            , "INSERT INTO snap SELECT a FROM v;"
            ]
            True
        check ["CREATE TABLE snap AS SELECT a FROM t ORDER BY a;"] False
        check ["CREATE TABLE snap(a INT);", "INSERT INTO snap SELECT COUNT(a) FROM t;"] False
        check
            [ "CREATE TABLE snap(a INT);"
            , "INSERT INTO snap VALUES(99);"
            , "CREATE TABLE IF NOT EXISTS snap AS SELECT a FROM t;"
            ]
            False
        check ["CREATE TABLE IF NOT EXISTS snap AS SELECT a FROM t;"] True
    , testCase "DuckDB multi-column CHECK binds implicit indexed UPDATE inputs" $ do
        let rows = "INSERT INTO t VALUES(1,7,0,0),(2,8,0,0);"
            upd = "UPDATE t SET z=3 WHERE id=1;"
            check def retain = do
                graph <-
                    analyzeParsed DuckDB $
                        BSC.unlines [def, rows, upd, "SELECT a FROM t LIMIT 1;", "SELECT a FROM t ORDER BY a LIMIT 1;"]
                assertEqual (BSC.unpack def) retain (has (StatementId 3) (backwardSlice (StatementId 4) graph))
                assertBool
                    "explicit sorting does not need the movement"
                    (not (has (StatementId 3) (backwardSlice (StatementId 5) graph)))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "CREATE TABLE t(id INT PRIMARY KEY,a INT,b INT,z INT,CHECK(id+b>0));" True
        check "CREATE TABLE t(id INT PRIMARY KEY,a INT,b INT,z INT,CHECK(id>0));" False
        check "CREATE TABLE t(id INT PRIMARY KEY,a INT,b INT,z INT,CHECK(id+id>0));" False
        check "CREATE TABLE t(id INT PRIMARY KEY,a INT,b INT,z INT,CHECK(z+b>=0));" False
        check "CREATE TABLE t(id INT,a INT,b INT,z INT,CHECK(id+b>0));" False
        dropped <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [ "CREATE TABLE t(id INT,a INT,b INT,z INT,CHECK(id+b>0));"
                    , "CREATE INDEX ix ON t(id);"
                    , rows
                    , "DROP INDEX ix;"
                    , "UPDATE t SET a=70 WHERE id=1;"
                    , "SELECT a FROM t LIMIT 1;"
                    ]
        assertBool
            "the release matters even for an implicit UPDATE input"
            (has (StatementId 4) (backwardSlice (StatementId 6) dropped))
    , testCase "DuckDB RETURNING can move rows by binding unassigned index inputs" $ do
        let table = "CREATE TABLE t(id INT,a INT,b INT);"
            rows = "INSERT INTO t VALUES(1,7,0),(2,8,0);"
            index = "CREATE INDEX ix ON t(id);"
            dropIndex = "DROP INDEX ix;"
            update = "UPDATE t SET b=70 WHERE id=1 RETURNING 42;"
            page = "SELECT a FROM t LIMIT 1;"
            check stmts sid expected = do
                graph <- analyzeParsed DuckDB (BSC.unlines (stmts ++ [page]))
                let slice = backwardSlice (StatementId (length stmts + 1)) graph
                assertEqual (show stmts) expected (has (StatementId sid) slice)
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check [table, index, rows, update] 4 True
        check [table, rows, update] 3 False
        check [table, index, rows, "UPDATE t SET b=70 WHERE id=1;"] 4 False
        check [table, index, rows, dropIndex, "UPDATE t SET a=70 WHERE id=1 RETURNING 42;"] 4 True
        check
            [ table
            , index
            , rows
            , dropIndex
            , "MERGE INTO t USING (SELECT 1 AS k) s ON t.id=s.k WHEN MATCHED THEN UPDATE SET a=70 RETURNING 42;"
            ]
            4
            True
    , testCase "DuckDB declared non-in-place types can move unindexed rows" $ do
        let check setup move expected = do
                let stmts = setup ++ [move, "SELECT a FROM t LIMIT 1;", "SELECT a FROM t ORDER BY a LIMIT 1;"]
                    n = length setup
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps root = backwardSlice (StatementId root) graph
                assertEqual (show setup) expected (has (StatementId (n + 1)) (deps (n + 2)))
                assertBool
                    "an explicit sort does not need the move"
                    (not (has (StatementId (n + 1)) (deps (n + 3))))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check
            ["CREATE TABLE t(a INT,b INT[]);", "INSERT INTO t VALUES(7,[1]),(8,[2]);"]
            "UPDATE t SET b=[3,4] WHERE a=7;"
            True
        check
            [ "CREATE TABLE t(a INT,b STRUCT(x INT[],y INT));"
            , "INSERT INTO t VALUES(7,{'x':[1],'y':0}),(8,{'x':[2],'y':0});"
            ]
            "UPDATE t SET b={'x':[3,4],'y':1} WHERE a=7;"
            True
        check
            [ "CREATE TABLE t(a INT,b STRUCT(x INT,y INT));"
            , "INSERT INTO t VALUES(7,{'x':1,'y':0}),(8,{'x':2,'y':0});"
            ]
            "UPDATE t SET b={'x':3,'y':1} WHERE a=7;"
            False
        check
            [ "CREATE TABLE t(a INT);"
            , "INSERT INTO t VALUES(7),(8);"
            , "ALTER TABLE t ADD COLUMN b INT[] DEFAULT [1];"
            , "ALTER TABLE t RENAME COLUMN b TO payload;"
            ]
            "UPDATE t SET payload=[3] WHERE a=7;"
            True
        check
            [ "CREATE TABLE t(a INT,b INT[]);"
            , "INSERT INTO t VALUES(7,[1]),(8,[2]);"
            , "ALTER TABLE t DROP COLUMN b;"
            , "ALTER TABLE t ADD COLUMN b INT DEFAULT 0;"
            ]
            "UPDATE t SET b=42 WHERE a=7;"
            False
    , testCase "DuckDB unordered DISTINCT ON can observe the representative's scan order" $ do
        let setup =
                [ "CREATE TABLE t(id INT PRIMARY KEY,g INT,a INT,spare INT);"
                , "INSERT INTO t VALUES(1,0,7,0),(2,0,8,0);"
                , "UPDATE t SET id=20 WHERE id=1;"
                , "UPDATE t SET spare=42;"
                ]
            check body expected = do
                let stmts = setup ++ body
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 3) deps)
                assertBool "unrelated payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check ["SELECT DISTINCT ON(g) a FROM t;"] True
        check ["SELECT DISTINCT ON(g) a FROM t ORDER BY a;"] False
        check ["SELECT DISTINCT ON(g) a FROM t UNION ALL SELECT 99 ORDER BY a;"] True
        check ["SELECT 99 AS a UNION ALL SELECT DISTINCT ON(g) a FROM t ORDER BY a;"] True
        check ["(SELECT DISTINCT ON(g) a FROM t ORDER BY a) UNION ALL SELECT 99 ORDER BY a;"] False
        check ["CREATE VIEW v AS SELECT DISTINCT ON(g) a FROM t;", "SELECT a FROM v ORDER BY a;"] True
        check ["SELECT DISTINCT ON(g) 42 FROM t;"] False
    , testCase "SQLite and DuckDB collated DISTINCT can expose a different raw value" $ do
        let check dialect key move body expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                    stmts = setup ++ body
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (dialect, body)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            bodies =
                [ (["SELECT DISTINCT (t.a) COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\";"], True)
                , (["SELECT DISTINCT g,(a COLLATE NOCASE) AS x FROM t ORDER BY g,x COLLATE \"BINARY\";"], True)
                , (["WITH u AS (SELECT a FROM t) SELECT DISTINCT a COLLATE NOCASE AS x FROM u;"], True)
                , (["CREATE VIEW v AS SELECT DISTINCT a COLLATE NOCASE AS x FROM t;", "SELECT x FROM v;"], True)
                , (["SELECT DISTINCT a COLLATE \"BINARY\" AS x FROM t ORDER BY x;"], False)
                ,
                    (
                        [ "SELECT DISTINCT a COLLATE NOCASE AS x,a COLLATE \"BINARY\" AS y FROM t ORDER BY y COLLATE \"BINARY\";"
                        ]
                    , False
                    )
                , (["SELECT DISTINCT a AS x FROM t ORDER BY x;"], False)
                , (["SELECT DISTINCT 'fixed' COLLATE NOCASE FROM t WHERE g>=0;"], False)
                , (["SELECT ALL a COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\";"], False)
                ]
        mapM_ (uncurry (check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;")) bodies
        mapM_ (uncurry (check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;")) bodies
    , testCase "SQLite and DuckDB collated grouping keys can expose a different raw value" $ do
        let check dialect key move body expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                    stmts = setup ++ body
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (dialect, body)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
            both =
                [ (["SELECT a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 1 ORDER BY x COLLATE \"BINARY\";"], True)
                , (["SELECT a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY (1) ORDER BY x COLLATE \"BINARY\";"], True)
                , (["SELECT COUNT(*),a COLLATE NOCASE AS x FROM t GROUP BY 2 ORDER BY x COLLATE \"BINARY\";"], True)
                ,
                    (
                        [ "SELECT a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY a COLLATE NOCASE ORDER BY x COLLATE \"BINARY\";"
                        ]
                    , True
                    )
                , (["SELECT a COLLATE \"BINARY\" AS x,COUNT(*) FROM t GROUP BY 1 ORDER BY x;"], False)
                , (["SELECT MIN(a) FROM t GROUP BY a COLLATE NOCASE ORDER BY 1;"], False)
                , (["SELECT a COLLATE NOCASE AS a,COUNT(*) FROM t GROUP BY a ORDER BY a COLLATE \"BINARY\";"], False)
                ]
        mapM_ (uncurry sqlite) both
        mapM_ (uncurry duck) both
        sqlite ["SELECT a,COUNT(*) FROM t GROUP BY a COLLATE NOCASE ORDER BY a COLLATE \"BINARY\";"] True
        sqlite ["SELECT g,a,COUNT(*) FROM t GROUP BY g,a COLLATE NOCASE ORDER BY g;"] True
        let multi =
                [ ("SELECT g,a COLLATE NOCASE,COUNT(*) FROM t GROUP BY g,a COLLATE NOCASE ORDER BY g;", True)
                , ("SELECT g,a COLLATE NOCASE,COUNT(*) FROM t GROUP BY 1,2 ORDER BY g;", True)
                , ("SELECT g,COUNT(*) FROM t GROUP BY g,a COLLATE NOCASE ORDER BY g;", False)
                , ("SELECT g,a COLLATE \"BINARY\",COUNT(*) FROM t GROUP BY 1,2 ORDER BY g;", False)
                ]
        mapM_ (\(sql, expected) -> sqlite [sql] expected >> duck [sql] expected) multi
        let withBinary = "SELECT g,a COLLATE NOCASE,COUNT(*) FROM t GROUP BY 1,2,a COLLATE \"BINARY\" ORDER BY g;"
        duck [withBinary] False
        sqlite [withBinary] True
        mixed <-
            analyzeParsed
                SQLite
                ( BSC.unlines
                    [ "CREATE TABLE t(k INT,g INT,a BLOB);"
                    , "INSERT INTO t VALUES(1,0,1),(2,0,1.0);"
                    , "UPDATE t SET rowid=20 WHERE k=1;"
                    , withBinary
                    ]
                )
        assertBool "SQLite binary collation also ties integer and real values" $
            has (StatementId 3) (backwardSlice (StatementId 4) mixed)
        duck
            ["SELECT a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY ALL ORDER BY x COLLATE \"BINARY\";"]
            True
        duck
            ["SELECT a COLLATE NOCASE AS x,a COLLATE \"BINARY\" AS y,COUNT(*) FROM t GROUP BY ALL ORDER BY y;"]
            False
    , testCase "SQLite and DuckDB varying aggregates can observe accumulation order" $ do
        let sqliteSetup =
                [ "CREATE TABLE t(a,spare INT);"
                , "INSERT INTO t VALUES (9223372036854775807,0),(1,0),(-1,0);"
                , "UPDATE t SET rowid=20 WHERE rowid=1;"
                , "UPDATE t SET spare=42 WHERE 0;"
                ]
            duckSetup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE,spare INT);"
                , "INSERT INTO t VALUES (1,1e308,0),(2,1e308,0),(3,-1e308,0),(4,-1e308,0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE k<0;"
                ]
            check dialect setup sql expected = do
                let stmts = setup ++ sql
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show sql) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            checkLiteral dialect setup fn = do
                let stmts = setup ++ ["SELECT " <> fn <> "(1) FROM t;"]
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let inputReads = [fact | ReadOp fact <- factOps (factsFor (StatementId (length stmts)) graph)]
                assertBool
                    (show (dialect, fn))
                    (not (null inputReads) && all ((/= ReadScanOrder) . readMode) inputReads)
            testEngine dialect setup names = do
                mapM_
                    (\fn -> check dialect setup ["SELECT " <> fn <> "(a) FROM t;"] True >> checkLiteral dialect setup fn)
                    names
                check dialect setup ["SELECT COUNT(a) FROM t;"] False
                check dialect setup ["CREATE VIEW v AS SELECT SUM(a) AS x FROM t;", "SELECT x FROM v;"] True
        testEngine SQLite sqliteSetup ["SUM", "TOTAL", "AVG"]
        testEngine DuckDB duckSetup ["SUM", "AVG", "FSUM", "FAVG", "KAHAN_SUM", "SUMKAHAN"]
    , testCase "DuckDB running statistics keep physical-order writes" $ do
        let setup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE,b DOUBLE,spare INT);"
                , "INSERT INTO t VALUES(1,1e12,1e9+3,0),(2,1e12+1,1e9+1,0),(3,1e12+2,1e9+5,0),(4,1e12+8,1e9+4,0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE k<0;"
                ]
            check expr expected = do
                let stmts = setup ++ ["SELECT " <> expr <> " FROM t;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show expr) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        mapM_
            (`check` True)
            [ "PRODUCT(a)"
            , "GEOMEAN(a)"
            , "WEIGHTED_AVG(a,b)"
            , "VAR_POP(a)"
            , "STDDEV_SAMP(a)"
            , "SEM(a)"
            , "COVAR_POP(a,b)"
            , "KURTOSIS(a)"
            , "CORR(a,b)"
            , "REGR_SLOPE(a,b)"
            ]
        check "REGR_COUNT(a,b)" False
        check "COUNT(a)" False
    , testCase "SQLite non-key bare values observe which row represents a simple group" $ do
        let setup =
                [ "CREATE TABLE t(k INT,g INT,a TEXT,spare INT);"
                , "INSERT INTO t VALUES(1,0,'aa',0),(2,0,'B',0),(3,1,'z',0);"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE g<0;"
                ]
            check body expected = do
                let stmts = setup ++ body
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check ["SELECT g,a,COUNT(*) FROM t GROUP BY g ORDER BY g;"] True
        check ["SELECT g,a FROM t GROUP BY 1 ORDER BY g;"] True
        check ["SELECT x.g,length(x.a),COUNT(*) FROM t x GROUP BY (g) ORDER BY g;"] True
        check ["SELECT g,COUNT(*) FROM t GROUP BY g HAVING a='aa' ORDER BY g;"] True
        check
            ["CREATE VIEW v AS SELECT g,a,COUNT(*) AS n FROM t GROUP BY g;", "SELECT a FROM v ORDER BY g;"]
            True
        check ["SELECT x.g,COUNT(a) FROM t x GROUP BY g ORDER BY x.g;"] False
        check ["SELECT g,COUNT(a) FROM t x GROUP BY x.g ORDER BY g;"] False
        check ["SELECT g,a,COUNT(*) FROM t GROUP BY g,a ORDER BY g,a;"] False
        check ["SELECT g AS x,COUNT(a) FROM t GROUP BY x ORDER BY x;"] True
        check ["SELECT g AS x,a,COUNT(*) FROM t GROUP BY x;"] True
        check ["SELECT g AS g,a,COUNT(*) FROM t GROUP BY g;"] True
        check ["SELECT g AS g,COUNT(a) FROM t GROUP BY g;"] False
        check ["SELECT g AS x,COUNT(a) FROM t GROUP BY g,x;"] False
        check ["SELECT g,COUNT(*) AS n FROM t GROUP BY g HAVING a='aa' ORDER BY g;"] True
        check ["SELECT g,COUNT(*) AS a FROM t GROUP BY g HAVING t.a='aa' ORDER BY g;"] True
        check ["SELECT g,COUNT(*) AS n FROM t GROUP BY g HAVING n>1 AND a='aa' ORDER BY g;"] True
        -- Without binding, a bare HAVING name might be an input that
        -- shadows the output alias. The aggregate spelling is definitive.
        check ["SELECT g,COUNT(*) AS n FROM t GROUP BY g HAVING n>1 ORDER BY g;"] True
        check ["SELECT g,COUNT(*) AS n FROM t GROUP BY g HAVING COUNT(*)>1 ORDER BY g;"] False
        check ["SELECT g,COUNT(*) AS n FROM t GROUP BY g HAVING t.g=0 ORDER BY g;"] False
        check ["SELECT g,MIN(a) FROM t GROUP BY 1 ORDER BY g;"] False
    , testCase "SQLite collated compound operations can select a different raw spelling" $ do
        let setup =
                [ "CREATE TABLE t(k INT,a TEXT,spare INT);"
                , "INSERT INTO t VALUES(1,'a',0),(2,'A',0),(3,'z',0);"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE a IS NULL;"
                ]
            check compound expected = do
                let query = "SELECT x FROM (" <> compound <> ") AS u ORDER BY x COLLATE \"BINARY\";"
                graph <- analyzeParsed SQLite (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack compound) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            left = "SELECT a COLLATE NOCASE AS x FROM t "
            right = "SELECT 'a' COLLATE NOCASE AS x "
        check (left <> "UNION SELECT 'b'") True
        check (left <> "INTERSECT SELECT 'A'") True
        check (left <> "EXCEPT SELECT 'x'") True
        check (left <> "UNION ALL SELECT 'b'") False
        check (right <> "UNION SELECT a FROM t") True
        check (right <> "INTERSECT SELECT a FROM t") False
        check (right <> "EXCEPT SELECT a FROM t") False
        check "SELECT a COLLATE \"BINARY\" AS x FROM t UNION SELECT 'b' COLLATE NOCASE" False
        check "SELECT a AS x FROM t UNION SELECT 'b' COLLATE NOCASE" False
        check "SELECT 'b' AS x UNION SELECT a COLLATE NOCASE FROM t" True
        check "SELECT ('b') AS x UNION SELECT a COLLATE NOCASE FROM t" True
        check "SELECT 'b' COLLATE BINARY AS x UNION SELECT a COLLATE NOCASE FROM t" False
        check (left <> "UNION SELECT 'b' COLLATE \"BINARY\"") True
        check "SELECT 0,a COLLATE NOCASE AS x FROM t UNION SELECT 0,'w'" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t INTERSECT SELECT 'A',0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT SELECT 'w' COLLATE \"BINARY\",0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t UNION ALL SELECT 'w',0" False
        check "SELECT a COLLATE \"BINARY\" AS x,0 FROM t UNION SELECT 'w' COLLATE NOCASE,0" False
    , testCase "DuckDB collated compound operations can return a different raw spelling" $ do
        let setup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,a TEXT,spare INT);"
                , "INSERT INTO t VALUES(1,'a',0),(2,'A',0),(3,'z',0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE a IS NULL;"
                ]
            check compound expected = do
                let query = "SELECT x FROM (" <> compound <> ") AS u ORDER BY x COLLATE \"BINARY\";"
                graph <- analyzeParsed DuckDB (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack compound) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            left = "SELECT a COLLATE NOCASE AS x FROM t "
        check (left <> "UNION SELECT ('w')") True
        check "SELECT a COLLATE \"BINARY\" AS x FROM t UNION SELECT 'w' COLLATE NOCASE" True
        check "SELECT 'w' COLLATE C AS x UNION SELECT a COLLATE NOCASE FROM t" True
        check "SELECT 'w' COLLATE NOCASE AS x UNION SELECT a FROM t" True
        check "SELECT 'w' COLLATE NOCASE AS x UNION BY NAME (SELECT a AS x FROM t ORDER BY 1)" True
        check "SELECT 'w' COLLATE NOCASE AS x UNION SELECT a COLLATE C FROM t" False
        check "SELECT 'w' COLLATE NOCASE AS x UNION ALL SELECT a FROM t" False
        check "SELECT 'a' COLLATE NOCASE AS x INTERSECT SELECT a FROM t" False
        check (left <> "UNION SELECT 'w' COLLATE \"BINARY\"") False
        check (left <> "UNION SELECT 'w' COLLATE POSIX") False
        check (left <> "UNION ALL SELECT 'w' COLLATE NOCASE") False
        check (left <> "INTERSECT SELECT 'A' COLLATE NOCASE") True
        check (left <> "EXCEPT SELECT 'x' COLLATE NOCASE") True
        check (left <> "INTERSECT SELECT 'A' COLLATE \"BINARY\"") False
        check (left <> "EXCEPT SELECT 'x' COLLATE C") False
        check "SELECT 'a' AS x INTERSECT SELECT a COLLATE NOCASE FROM t" False
        check "SELECT 'a' AS x EXCEPT SELECT a COLLATE NOCASE FROM t" False
        check ("(" <> left <> ") UNION (SELECT 'w')") True
        check ("((" <> left <> ")) INTERSECT (SELECT 'A')") True
        check ("(" <> left <> ") EXCEPT (SELECT 'x' COLLATE NOCASE)") True
        check "FROM t SELECT a COLLATE NOCASE AS x UNION (SELECT 'w')" True
        check "SELECT 'w' COLLATE C AS x UNION (FROM t SELECT a COLLATE NOCASE)" True
        check ("(" <> left <> ") UNION ALL (SELECT 'w' COLLATE NOCASE)") False
        check ("(" <> left <> ") INTERSECT (SELECT 'A' COLLATE C)") False
        check ("(" <> left <> " ORDER BY a COLLATE \"BINARY\") UNION (SELECT 'w')") False
        check "(SELECT 0,a COLLATE NOCASE AS x FROM t) UNION (SELECT 0,'w')" True
        check "FROM t SELECT a COLLATE NOCASE AS x,0 INTERSECT SELECT 'A',0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT SELECT 'w' COLLATE NOCASE,0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT SELECT 'w' COLLATE \"BINARY\",0" False
        check "SELECT a COLLATE NOCASE AS x,0 FROM t UNION ALL SELECT 'w',0" False
        check "SELECT a COLLATE NOCASE AS x,UNNEST({'p': 0, 'q': 0}) FROM t UNION SELECT 'w',0,0" False
        check (left <> "INTERSECT ALL SELECT 'A' COLLATE NOCASE") True
        check (left <> "EXCEPT ALL SELECT 'A'") True
        check "SELECT a COLLATE \"BINARY\" AS x,0 FROM t INTERSECT ALL SELECT 'A' COLLATE NOCASE,0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT ALL SELECT 'A' COLLATE \"BINARY\",0" False
        check "SELECT 'A' COLLATE NOCASE AS x,0 INTERSECT ALL SELECT a COLLATE NOCASE,0 FROM t" False
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION BY NAME SELECT 'w' AS x,0 AS y" True
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION BY NAME SELECT 0 AS y,'w' AS x" True
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION BY NAME SELECT 'w' AS x" True
        check
            "SELECT 0 AS y,'w' COLLATE C AS x UNION BY NAME SELECT a COLLATE NOCASE AS X,0 AS Y FROM t"
            True
        check
            "SELECT a COLLATE NOCASE AS x,'y' AS y FROM t UNION BY NAME SELECT 'y' COLLATE NOCASE AS y,'w' COLLATE \"BINARY\" AS x"
            False
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION ALL BY NAME SELECT 0 AS y,'w' AS x" False
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION BY NAME SELECT 0 AS y" True
        check "SELECT 0 AS y UNION BY NAME SELECT a COLLATE NOCASE AS x,0 AS y FROM t" True
        check "SELECT a COLLATE \"BINARY\" AS x,0 AS y FROM t UNION BY NAME SELECT 0 AS y" False
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION ALL BY NAME SELECT 0 AS y" False
        check "SELECT a COLLATE NOCASE AS x,0 FROM t UNION SELECT NULL,0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT SELECT (NULL),0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t INTERSECT SELECT NULL,0" False
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT ALL SELECT NULL,0" False
        check "SELECT a COLLATE NOCASE AS x FROM t UNION SELECT 1" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t EXCEPT SELECT (1.5),0" True
        check "SELECT a COLLATE NOCASE AS x,0 FROM t UNION SELECT TRUE,0" True
        check "SELECT a COLLATE NOCASE AS x,0 AS y FROM t UNION BY NAME SELECT 0 AS y,FALSE AS x" True
        check "SELECT a COLLATE \"BINARY\" AS x,0 FROM t UNION SELECT TRUE,0" False
        check "SELECT a COLLATE NOCASE AS x,0 FROM t UNION ALL SELECT TRUE,0" False
    , testCase "Parenthesized and constant sort keys can leave raw payload tied" $ do
        let check dialect key move query expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0),(3,1,'z',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, query)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
            both =
                [ ("SELECT g,a FROM t ORDER BY (1) LIMIT 1;", True)
                , ("SELECT g,a FROM t ORDER BY (g) LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY (a) COLLATE NOCASE LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY (1) COLLATE NOCASE LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY (1) COLLATE \"BINARY\" LIMIT 1;", False)
                , ("SELECT a FROM t ORDER BY CAST(NULL AS VARCHAR) LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY CAST(NULL AS VARCHAR),a LIMIT 1;", False)
                ]
        mapM_ (uncurry sqlite) both
        mapM_ (uncurry duck) both
        sqlite "SELECT a FROM t ORDER BY (NULL) LIMIT 1;" True
        sqlite "SELECT a FROM t ORDER BY '1' LIMIT 1;" True
        sqlite "SELECT a FROM t ORDER BY (1.0) LIMIT 1;" True
        sqlite "SELECT a FROM t ORDER BY NULL,a LIMIT 1;" False
    , testCase "Qualified sort names use the source rather than an output alias" $ do
        let check dialect key move rows query expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES " <> rows <> ";"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, query)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
            ties = "(1,0,'a',0),(2,0,'A',0),(3,1,'z',0)"
            sameA = "(1,0,'a',0),(2,1,'a',0),(3,2,'z',0)"
            bodies =
                [ (ties, "SELECT x.g,x.a FROM t x ORDER BY x.g LIMIT 1;", True)
                , (ties, "SELECT g,a FROM t x ORDER BY x.g LIMIT 1;", True)
                , (ties, "SELECT x.g,x.a FROM t x ORDER BY g LIMIT 1;", True)
                , (ties, "SELECT x.a FROM t x ORDER BY x.a COLLATE NOCASE LIMIT 1;", True)
                , (ties, "SELECT g AS a,a AS g FROM t x ORDER BY a LIMIT 1;", True)
                , (sameA, "SELECT g AS a,a AS g FROM t x ORDER BY x.a,g LIMIT 1;", True)
                , (sameA, "SELECT g AS a,a AS v FROM t x ORDER BY x.a,g LIMIT 1;", False)
                , (ties, "SELECT x.g,x.a FROM t x ORDER BY x.g,x.a LIMIT 1;", False)
                ]
        mapM_ (\(rows, query, expected) -> sqlite rows query expected) bodies
        mapM_ (\(rows, query, expected) -> duck rows query expected) bodies
    , testCase "Nested COLLATE annotations preserve the raw input beneath the outer comparator" $ do
        let check dialect key move query expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,'a',0),(2,'A',0),(3,'z',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE a IS NULL;"
                        ]
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, query)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
            both =
                [ ("SELECT a FROM t ORDER BY (a COLLATE \"BINARY\") COLLATE NOCASE LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY (a COLLATE NOCASE) COLLATE \"BINARY\" LIMIT 1;", False)
                ,
                    ( "SELECT DISTINCT (a COLLATE \"BINARY\") COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\";"
                    , True
                    )
                ,
                    ( "SELECT DISTINCT (a COLLATE NOCASE) COLLATE \"BINARY\" AS x FROM t ORDER BY x COLLATE \"BINARY\";"
                    , False
                    )
                ,
                    ( "SELECT (a COLLATE \"BINARY\") COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 1 ORDER BY x COLLATE \"BINARY\";"
                    , True
                    )
                ,
                    ( "SELECT MIN(('fixed' COLLATE \"BINARY\") COLLATE NOCASE) FILTER (WHERE a IS NOT NULL) FROM t;"
                    , False
                    )
                ]
        mapM_ (uncurry sqlite) both
        mapM_ (uncurry duck) both
    , testCase "Known raw sort keys and positions preserve coverage through other expressions" $ do
        let check dialect key move query expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0),(3,1,'z',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, query)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
        sqlite "SELECT g,a FROM t ORDER BY +1 LIMIT 1;" True
        sqlite "SELECT a FROM t ORDER BY +1 LIMIT 1;" False
        sqlite "SELECT g,a FROM t ORDER BY 0x0_1 LIMIT 1;" True
        sqlite "SELECT g,a FROM t ORDER BY 0x00000000000000001 LIMIT 1;" True
        sqlite "SELECT a FROM t ORDER BY +0X0000000000000000_1 LIMIT 1;" False
        sqlite "SELECT a FROM t ORDER BY 0_1 LIMIT 1;" False
        sqlite "SELECT a FROM t ORDER BY 1e0 LIMIT 1;" True
        sqlite "SELECT g,a,COUNT(*) FROM t GROUP BY ++1 ORDER BY g;" True
        sqlite "SELECT g,a,COUNT(*) FROM t GROUP BY 0x00000000000000001 ORDER BY g;" True
        sqlite "SELECT a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 0x1 ORDER BY x;" True
        duck "SELECT a FROM t ORDER BY +1 LIMIT 1;" True
        duck "SELECT a FROM t ORDER BY ++1 LIMIT 1;" True
        duck "SELECT a FROM t ORDER BY +1,a COLLATE \"BINARY\" LIMIT 1;" False
        let expressionKeys =
                [ ("SELECT a FROM t ORDER BY LOWER(a) LIMIT 1;", True)
                , ("SELECT a FROM t ORDER BY LOWER(a),a COLLATE \"BINARY\" LIMIT 1;", False)
                , ("SELECT g,a FROM t ORDER BY ABS(g) LIMIT 1;", True)
                , ("SELECT g,a FROM t ORDER BY ABS(g),g,a COLLATE \"BINARY\" LIMIT 1;", False)
                ]
        mapM_ (uncurry sqlite) expressionKeys
        mapM_ (uncurry duck) expressionKeys
        duck "SELECT DISTINCT ON (g) a FROM t ORDER BY LOWER(a);" True
        duck "SELECT DISTINCT ON (g) a FROM t ORDER BY LOWER(a),a COLLATE \"BINARY\";" False
    , testCase "Sort aliases and positions inherit the projected collation" $ do
        let check dialect key move query expected = do
                let setup =
                        [ "CREATE TABLE t(" <> key <> "g INT,a TEXT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0),(3,1,'z',0);"
                        , move
                        , "UPDATE t SET spare=42 WHERE g<0;"
                        ]
                graph <- analyzeParsed dialect (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, query)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            sqlite = check SQLite "k INT," "UPDATE t SET rowid=20 WHERE k=1;"
            duck = check DuckDB "k INT PRIMARY KEY," "UPDATE t SET k=20 WHERE k=1;"
            bodies =
                [ ("SELECT a COLLATE NOCASE AS x FROM t ORDER BY x LIMIT 1;", True)
                , ("SELECT a COLLATE NOCASE FROM t ORDER BY 1 LIMIT 1;", True)
                , ("SELECT (a COLLATE \"BINARY\") COLLATE NOCASE AS x FROM t ORDER BY x LIMIT 1;", True)
                , ("SELECT (a COLLATE NOCASE) COLLATE \"BINARY\" AS x FROM t ORDER BY 1 LIMIT 1;", False)
                , ("SELECT a COLLATE \"BINARY\" AS x FROM t ORDER BY x COLLATE NOCASE LIMIT 1;", True)
                , ("SELECT a COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\" LIMIT 1;", False)
                , ("SELECT a COLLATE NOCASE FROM t ORDER BY 1 COLLATE \"BINARY\" LIMIT 1;", False)
                , ("SELECT a COLLATE NOCASE FROM t ORDER BY t.a LIMIT 1;", False)
                , ("SELECT g,a COLLATE NOCASE AS x FROM t ORDER BY 1,2 LIMIT 1;", True)
                , ("SELECT g,a COLLATE NOCASE AS x FROM t ORDER BY 1,2,t.a COLLATE \"BINARY\" LIMIT 1;", False)
                ]
        mapM_ (uncurry sqlite) bodies
        mapM_ (uncurry duck) bodies
        duck "SELECT DISTINCT ON (g) a COLLATE NOCASE AS x FROM t ORDER BY x;" True
        duck "SELECT DISTINCT ON (g) a COLLATE NOCASE AS x FROM t ORDER BY x,t.a COLLATE \"BINARY\";" False
    , testCase "SQLite unary plus still projects the original collated value" $ do
        let setup =
                [ "CREATE TABLE t(k INT,g INT,a TEXT,spare INT);"
                , "INSERT INTO t VALUES(1,0,'a',0),(2,0,'A',0),(3,1,'z',0);"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE g<0;"
                ]
            check query expected = do
                graph <- analyzeParsed SQLite (BSC.unlines (setup ++ [query]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (BSC.unpack query) expected (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "SELECT DISTINCT (+a) COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\";" True
        check "SELECT DISTINCT (+a) COLLATE \"BINARY\" AS x FROM t ORDER BY x;" False
        check "SELECT (+a) COLLATE NOCASE AS x FROM t ORDER BY x LIMIT 1;" True
        check "SELECT (+a) COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\" LIMIT 1;" False
        check "SELECT (+a) AS x FROM t ORDER BY g LIMIT 1;" True
        check "SELECT (+a) COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 1 ORDER BY x;" True
        check "SELECT g,(+a) COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 1,2 ORDER BY g,x;" True
        check
            "SELECT x FROM (SELECT (+a) COLLATE NOCASE AS x FROM t UNION SELECT 'w') ORDER BY x COLLATE \"BINARY\";"
            True
        check
            "SELECT x FROM (SELECT (+a) COLLATE NOCASE AS x,g FROM t INTERSECT SELECT 'A',0) ORDER BY x COLLATE \"BINARY\";"
            True
        check "SELECT DISTINCT +a COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\";" True
        check "SELECT ++a COLLATE NOCASE AS x FROM t ORDER BY x LIMIT 1;" True
        check "SELECT +a COLLATE NOCASE AS x FROM t ORDER BY x COLLATE \"BINARY\" LIMIT 1;" False
        check "SELECT +a COLLATE NOCASE AS x,COUNT(*) FROM t GROUP BY 1 ORDER BY x;" True
        check "SELECT x FROM (SELECT +a COLLATE NOCASE AS x FROM t UNION SELECT NULL) ORDER BY x;" True
        let mixed =
                [ "CREATE TABLE t(k INT,a BLOB);"
                , "INSERT INTO t VALUES (1,1),(2,1.0);"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                ]
        forM_
            [ "SELECT DISTINCT a COLLATE NOCASE AS x,(+a) COLLATE \"BINARY\" AS y FROM t ORDER BY x,y;"
            , "SELECT DISTINCT (+a) COLLATE NOCASE AS x,a COLLATE \"BINARY\" AS y FROM t ORDER BY x,y;"
            ]
            $ \query -> do
                graph <- analyzeParsed SQLite (BSC.unlines (mixed ++ [query]))
                assertBool "a binary sibling does not disprove a wrapped dynamically typed value" $
                    has (StatementId 3) (backwardSlice (StatementId 4) graph)
    , testCase "SQLite INSERT SELECT can observe the delivered source order" $ do
        let setup =
                [ "CREATE TABLE t(a INT,spare INT);"
                , "INSERT INTO t VALUES(7,0),(8,0);"
                , "UPDATE t SET rowid=20 WHERE rowid=1;"
                , "UPDATE t SET spare=42;"
                ]
            check body expected = do
                let stmts = setup ++ body
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 3) deps)
                assertBool "unrelated source payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            rowidTarget = "CREATE TABLE dst(a INT);"
            keyedTarget = "CREATE TABLE dst(k INT PRIMARY KEY,a INT) WITHOUT ROWID;"
            rowidResult = "SELECT rowid,a FROM dst ORDER BY rowid;"
            keyResult = "SELECT k,a FROM dst ORDER BY k;"
        check [rowidTarget, "INSERT INTO dst SELECT a FROM t;", rowidResult] True
        check
            [ "CREATE TABLE dst(k INTEGER PRIMARY KEY AUTOINCREMENT,a INT);"
            , "WITH w AS (SELECT a FROM t) INSERT INTO dst(a) SELECT a FROM w;"
            , "SELECT k,a FROM dst ORDER BY k;"
            ]
            True
        check [keyedTarget, "INSERT OR IGNORE INTO dst SELECT 1,a FROM t;", keyResult] True
        check [keyedTarget, "INSERT OR REPLACE INTO dst SELECT 1,a FROM t;", keyResult] True
        check
            [ keyedTarget
            , "INSERT INTO dst SELECT 1,a FROM t WHERE 1=1 ON CONFLICT(k) DO UPDATE SET a=excluded.a;"
            , keyResult
            ]
            True
        check [rowidTarget, "INSERT INTO dst SELECT a FROM t ORDER BY a;", rowidResult] False
        check [rowidTarget, "INSERT INTO dst SELECT COUNT(a) FROM t;", rowidResult] False
    , testCase "SQLite bare aggregate values can observe the representative's scan order" $ do
        let setup =
                [ "CREATE TABLE t(a INT,b INT,spare INT);"
                , "INSERT INTO t VALUES(7,3,0),(8,3,0);"
                , "UPDATE t SET rowid=20 WHERE rowid=1;"
                , "UPDATE t SET spare=42;"
                ]
            check body expected = do
                let stmts = setup ++ body
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 3) deps)
                assertBool "unrelated source payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check ["SELECT MIN(b),a FROM t;"] True
        check ["SELECT a+100,MAX(b)+4 FROM t ORDER BY 1;"] True
        check ["SELECT COUNT(*),a FROM t;"] True
        check ["SELECT COUNT(*) FROM t HAVING a=8;"] True
        check ["SELECT MIN(b),a FROM t UNION ALL SELECT 0,0 ORDER BY 2;"] True
        check ["CREATE VIEW v AS SELECT MAX(b) AS m,a FROM t;", "SELECT a FROM v ORDER BY a;"] True
        check ["SELECT MIN(b),COUNT(*) FROM t;"] False
        check ["SELECT MIN(b,0),a FROM t ORDER BY a;"] False
        check ["SELECT MIN(b) OVER (),a FROM t ORDER BY a;"] False
        check ["SELECT a,(SELECT MIN(b) FROM t AS inner_t ORDER BY 1) FROM t ORDER BY a;"] False
        check ["SELECT b,COUNT(*) FROM t GROUP BY b ORDER BY b;"] False
    , testCase "SQLite and DuckDB positional windows observe order within peers" $ do
        let check dialect body expected = do
                let pk = if dialect == SQLite then "INTEGER" else "INT"
                    stmts =
                        [ "CREATE TABLE t(k " <> pk <> " PRIMARY KEY,g INT,a INT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,7,0),(2,0,8,0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=42;"
                        ]
                            ++ body
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (dialect, body)) expected (has (StatementId 3) deps)
                assertBool "unrelated source payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB] $ \dialect -> do
            check dialect ["SELECT a,ROW_NUMBER() OVER () FROM t ORDER BY a;"] True
            check dialect ["SELECT a,LAG(a) OVER (PARTITION BY g) FROM t ORDER BY a;"] True
            check dialect ["SELECT a,LEAD(a) OVER (ORDER BY g) FROM t ORDER BY a;"] True
            check
                dialect
                ["SELECT a,COALESCE(NTH_VALUE(a,2) OVER w,0) FROM t WINDOW w AS (ORDER BY g) ORDER BY a;"]
                True
            check dialect ["SELECT a FROM t ORDER BY ROW_NUMBER() OVER (ORDER BY g);"] True
            check dialect ["SELECT a,NTILE(2) OVER () FROM t UNION ALL SELECT 99,0 ORDER BY 1;"] True
            check
                dialect
                ["CREATE VIEW v AS SELECT a,ROW_NUMBER() OVER () AS n FROM t;", "SELECT a,n FROM v ORDER BY a;"]
                True
            check dialect ["SELECT a,RANK() OVER (ORDER BY g),DENSE_RANK() OVER () FROM t ORDER BY a;"] False
            check dialect ["SELECT a,COUNT(a) OVER (),MIN(a) OVER (ORDER BY g) FROM t ORDER BY a;"] False
            check
                dialect
                ["CREATE VIEW v AS SELECT a,ROW_NUMBER() OVER () AS n FROM t;", "SELECT COUNT(*) FROM v;"]
                False
        check DuckDB ["SELECT a FROM t QUALIFY ROW_NUMBER() OVER (ORDER BY g)=1 ORDER BY a;"] True
    , testCase "sequence-sensitive aggregates retain only the relevant physical writes" $ do
        let check dialect body expected = do
                let pk = if dialect == SQLite then "INTEGER" else "INT"
                    stmts =
                        [ "CREATE TABLE t(k " <> pk <> " PRIMARY KEY,g INT,a INT,spare INT,\"true\" INT);"
                        , "INSERT INTO t VALUES(1,0,7,0,7),(2,0,8,0,8);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=42;"
                        ]
                            ++ body
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (dialect, body)) expected (has (StatementId 3) deps)
                assertBool "unrelated source payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB] $ \dialect -> do
            check dialect ["SELECT GROUP_CONCAT(a) FROM t;"] True
            check dialect ["SELECT g,GROUP_CONCAT(a ORDER BY g) FROM t GROUP BY g ORDER BY g;"] True
            check dialect ["SELECT COUNT(a) FROM t HAVING GROUP_CONCAT(a)='8,7';"] True
            check
                dialect
                [ "SELECT a,GROUP_CONCAT(42) OVER(ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                ]
                True
            check dialect ["SELECT MIN(a),MAX(a),COUNT(a) FROM t;"] False
            check dialect ["SELECT GROUP_CONCAT(42) FILTER (WHERE a>0) FROM t;"] False
        check SQLite ["CREATE VIEW v AS SELECT JSON_GROUP_ARRAY(a) AS j FROM t;", "SELECT j FROM v;"] True
        check SQLite ["SELECT JSON_ARRAY(a) FROM t ORDER BY a;"] False
        check SQLite ["SELECT GROUP_CONCAT(+TRUE) FROM t;"] True
        check DuckDB ["SELECT FIRST(a),LAST(a),ARRAY_AGG(a ORDER BY g),ARG_MAX(a,g) FROM t;"] True
        check DuckDB ["SELECT ARG_MAX_NULLS_LAST(a,g),ARG_MIN_NULLS_LAST(a,g) FROM t;"] True
        check DuckDB ["SELECT APPROX_TOP_K(a,1) FROM t;"] True
        check DuckDB ["SELECT RESERVOIR_QUANTILE(a,0.5,2) FROM t;"] True
        check DuckDB ["SELECT APPROX_TOP_K(42,1),RESERVOIR_QUANTILE(42,0.5,2),COUNT(a) FROM t;"] False
        check
            DuckDB
            ["SELECT APPROX_TOP_K(42,1) OVER(),RESERVOIR_QUANTILE(42,0.5,2) OVER(),COUNT(a) OVER() FROM t;"]
            False
        check
            DuckDB
            [ "SELECT a,APPROX_TOP_K(42,1) OVER(ORDER BY g ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
            ]
            True
        check DuckDB ["SELECT LIST_VALUE(a) FROM t ORDER BY a;"] False
    , testCase "DuckDB match selection and RETURNING preserve their input orders" $ do
        let setup =
                [ "CREATE TABLE lhs(k INT PRIMARY KEY,g INT,ts INT,a INT);"
                , "CREATE TABLE rhs(k INT PRIMARY KEY,g INT,ts INT,a INT,spare INT);"
                , "INSERT INTO lhs VALUES(101,1,10,0),(102,2,12,0);"
                , "INSERT INTO rhs VALUES(1,1,9,7,0),(2,1,9,8,0),(3,2,11,9,0);"
                , "UPDATE lhs SET k=200 WHERE k=101;"
                , "UPDATE rhs SET k=20 WHERE k=1;"
                , "UPDATE rhs SET spare=42;"
                ]
            check body expected = checkWithTarget body expected False
            checkWithTarget body expected targetKept = do
                let stmts = setup ++ body
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show body) expected (has (StatementId 6) deps)
                assertEqual "existing dependency on the direct target" targetKept (has (StatementId 5) deps)
                assertBool "unrelated source payload remains removable" (not (has (StatementId 7) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            target = "SELECT g,a FROM lhs ORDER BY g,a;"
        check ["SELECT l.g,r.a FROM lhs l ASOF LEFT JOIN rhs r ON l.ts>=r.ts ORDER BY l.g;"] True
        check ["SELECT l.g,r.a FROM lhs l ASOF RIGHT JOIN rhs r ON l.ts>=r.ts ORDER BY l.g,r.a;"] True
        check ["SELECT l.g,r.a FROM lhs l ASOF JOIN rhs r USING (g,ts) ORDER BY l.g;"] True
        check
            [ "CREATE VIEW v AS SELECT g,ts,a FROM rhs;"
            , "SELECT l.g,r.a FROM lhs l ASOF JOIN v r ON l.ts>=r.ts AND l.g=r.g ORDER BY l.g;"
            ]
            True
        check ["SELECT l.g,r.a FROM lhs l JOIN rhs r ON l.g=r.g ORDER BY l.g,r.a;"] False
        check ["UPDATE lhs SET a=r.a FROM rhs r WHERE lhs.g=r.g;", target] True
        check ["WITH r AS (SELECT g,a FROM rhs) UPDATE lhs SET a=r.a FROM r WHERE lhs.g=r.g;", target] True
        check ["MERGE INTO lhs USING rhs r ON lhs.g=r.g WHEN MATCHED THEN UPDATE SET a=r.a;", target] True
        checkWithTarget
            ["MERGE INTO lhs USING rhs r ON lhs.g=r.g WHEN MATCHED THEN DELETE;", target]
            False
            True
        checkWithTarget ["DELETE FROM lhs USING rhs r WHERE lhs.g=r.g;", target] False True
    , testCase "DuckDB PIVOT and UNPIVOT read their actual source inputs" $ do
        let setup ty =
                [ "CREATE TABLE t(k INT PRIMARY KEY,p INT,g INT,a " <> ty <> ",spare INT);"
                , "INSERT INTO t VALUES(1,1,0,7,0),(2,1,0,8,0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42;"
                ]
            check = checkType "INT"
            checkType ty pivot keepsKey keepsPayload = do
                graph <- analyzeParsed DuckDB (BSC.unlines (setup ty ++ [pivot]))
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show pivot) keepsKey (has (StatementId 3) deps)
                assertEqual "implicit grouping or passthrough payload" keepsPayload (has (StatementId 4) deps)
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        check "PIVOT t ON g USING FIRST(a) GROUP BY p;" True False
        check "PIVOT t ON g USING LAST(a), LIST(a) GROUP BY p;" True False
        check "PIVOT t ON g IN (0) USING FIRST(a ORDER BY g) + 100 GROUP BY p;" True False
        check "PIVOT t ON g USING MIN(a), COUNT(a) GROUP BY p;" False False
        check "PIVOT t ON g USING SUM(a), COUNT(a) GROUP BY p;" True False
        check "PIVOT t ON g USING SUM(a);" True True
        check "PIVOT t ON g;" True True
        check "UNPIVOT t ON a INTO NAME n VALUE v;" True True
        checkType "FLOAT" "PIVOT t ON g USING MIN(a),MAX(a) GROUP BY p;" True False
        checkType "FLOAT" "PIVOT t ON g IN (0) USING COUNT(*) GROUP BY a;" True False
        checkType "FLOAT" "PIVOT t ON g USING COUNT(*) GROUP BY p;" False False
        checkType "FLOAT" "PIVOT t ON a USING COUNT(*) GROUP BY p;" False False
    , testCase "DuckDB MODE and APPROX_QUANTILE can observe physical input order" $ do
        let setup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,p INT,a INT,spare INT);"
                , "INSERT INTO t VALUES(1,0,0,10,0),(2,0,0,20,0),(3,1,1,30,0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE k<0;"
                ]
            check tailSql retain = do
                let stmts = setup ++ tailSql
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show tailSql) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_
            [ "SELECT MODE(a) FILTER (WHERE g=0) FROM t;"
            , "SELECT MODE(a) OVER (PARTITION BY g) FROM t;"
            , "SELECT MODE(a) OVER (ROWS BETWEEN 1 PRECEDING AND 1 PRECEDING) FROM t;"
            , "PIVOT t ON g USING MODE(a) GROUP BY p;"
            ]
            \query -> check [query] True
        forM_
            [ "SELECT MODE(7),COUNT(a) FROM t;"
            , "SELECT MODE(a) OVER (ROWS CURRENT ROW) FROM t;"
            , "SELECT MODE(a) OVER w FROM t WINDOW w AS (ROWS CURRENT ROW);"
            ]
            \query -> check [query] False
        check
            [ "CREATE VIEW v AS SELECT MODE(a) FILTER (WHERE g=0) AS n FROM t HAVING n=20;"
            , "SELECT EXISTS(SELECT 1 FROM v);"
            ]
            True
        check ["CREATE VIEW v AS SELECT MODE(a) AS n FROM t;", "SELECT COUNT(*) FROM v;"] False
        forM_
            [ "SELECT APPROX_QUANTILE(a,0.5) FROM t;"
            , "SELECT APPROX_QUANTILE(a,0.5) OVER () FROM t;"
            , "SELECT APPROX_QUANTILE(a,0.5) OVER (ROWS BETWEEN 1 PRECEDING AND 1 PRECEDING) FROM t;"
            , "PIVOT t ON g USING APPROX_QUANTILE(a,0.5) GROUP BY p;"
            ]
            \query -> check [query] True
        forM_
            [ "SELECT APPROX_QUANTILE(7,CAST(0.5 AS FLOAT)),COUNT(a) FROM t;"
            , "SELECT APPROX_QUANTILE(a,0.5) OVER (ROWS CURRENT ROW) FROM t;"
            , "SELECT APPROX_QUANTILE(a,0.5) OVER w FROM t WINDOW w AS (ROWS CURRENT ROW);"
            ]
            \query -> check [query] False
        check
            [ "CREATE VIEW v AS SELECT APPROX_QUANTILE(a,0.5) AS n FROM t HAVING n>15;"
            , "SELECT COUNT(*) FROM v;"
            ]
            True
        check
            ["CREATE VIEW v AS SELECT APPROX_QUANTILE(a,0.5) AS n FROM t;", "SELECT COUNT(*) FROM v;"]
            False
    , testCase "DuckDB FILL can read tied neighbours outside a single-row frame" $ do
        let setup =
                [ "CREATE TABLE t(k INT PRIMARY KEY,id INT,x INT,a DOUBLE,spare INT);"
                , "INSERT INTO t VALUES(1,1,0,1.0,0),(2,2,0,2.0,0),(3,3,1,NULL,0),(4,4,2,4.0,0);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "UPDATE t SET spare=42 WHERE id<0;"
                ]
            check tailSql retain = do
                let stmts = setup ++ tailSql
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show tailSql) retain (has (StatementId 3) deps)
                assertBool "unrelated payload remains removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_
            [ "SELECT id,FILL(a) OVER (ORDER BY x) AS n FROM t;"
            , "SELECT id,FILL(a) OVER (ORDER BY x ROWS CURRENT ROW) AS n FROM t;"
            , "SELECT id,FILL(a) OVER w AS n FROM t WINDOW w AS (ORDER BY x);"
            ]
            \query -> check [query] True
        check
            [ "CREATE VIEW v AS SELECT id,FILL(a) OVER (ORDER BY x ROWS CURRENT ROW) AS n FROM t QUALIFY n>=3 AND id=3;"
            , "SELECT COUNT(*) FROM v;"
            ]
            True
        check ["SELECT id,FILL(7) OVER (ORDER BY x) AS n FROM t;"] False
        check
            ["CREATE VIEW v AS SELECT FILL(a) OVER (ORDER BY x) AS n FROM t;", "SELECT COUNT(*) FROM v;"]
            False
    , testCase "Scan-order reads follow only the CTE bodies bound at the source" $ do
        let setup =
                [ "CREATE TABLE l(k INT PRIMARY KEY,ts INT);"
                , "CREATE TABLE r(k INT PRIMARY KEY,ts INT,a INT);"
                , "CREATE TABLE u(k INT PRIMARY KEY,a INT);"
                , "INSERT INTO l VALUES(1,10),(2,12);"
                , "INSERT INTO r VALUES(1,9,7),(2,9,8),(3,11,9);"
                , "INSERT INTO u VALUES(1,101),(2,102);"
                , "UPDATE l SET k=20 WHERE k=1;"
                , "UPDATE r SET k=20 WHERE k=1;"
                , "UPDATE u SET k=20 WHERE k=1;"
                ]
            check q = do
                g <- analyzeParsed DuckDB (BSC.unlines (setup ++ [q]))
                let deps = backwardSlice (StatementId 10) g
                assertBool (show q) (has (StatementId 8) deps)
                assertBool "direct left input remains precise" (not (has (StatementId 7) deps))
                assertBool "outside and shadowed writes remain removable" (not (has (StatementId 9) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier g))
        check
            "WITH x AS(SELECT ts,a FROM r) SELECT l.ts,x.a FROM l ASOF LEFT JOIN x ON l.ts>=x.ts ORDER BY l.ts,x.a;"
        check
            "WITH a AS(SELECT ts,a FROM r),b AS(SELECT ts,a FROM a),c AS(SELECT ts,a FROM b) SELECT l.ts,c.a FROM l ASOF LEFT JOIN c ON l.ts>=c.ts ORDER BY l.ts,c.a;"
        check
            "WITH x AS(SELECT 9 AS ts,a FROM u),y AS(WITH x AS(SELECT ts,a FROM r) SELECT ts,a FROM x) SELECT l.ts,y.a FROM l ASOF LEFT JOIN y ON l.ts>=y.ts ORDER BY l.ts,y.a;"
        check
            "WITH RECURSIVE x(ts,a) AS(SELECT ts,a FROM r UNION ALL SELECT ts,a FROM x WHERE FALSE) SELECT l.ts,x.a FROM l ASOF LEFT JOIN x ON l.ts>=x.ts ORDER BY l.ts,x.a;"
        check
            "WITH x AS(SELECT ts,a FROM r) SELECT l.ts,x.a,u.a FROM l ASOF LEFT JOIN x ON l.ts>=x.ts CROSS JOIN u ORDER BY l.ts,x.a,u.a;"
    , testCase "Simple sorts can leave tied source rows with different payload" $ do
        let check dialect body expected = do
                let pk = if dialect == SQLite then "INTEGER" else "INT"
                    stmts =
                        [ "CREATE TABLE t(k " <> pk <> " PRIMARY KEY,g INT,a INT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,7,0),(2,0,8,0),(3,0,9,0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=99;"
                        ]
                            ++ body
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show (dialect, body)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            materialized = "SELECT rowid,a FROM dst ORDER BY rowid;"
        forM_ [SQLite, DuckDB] $ \dialect -> do
            check dialect ["SELECT a FROM t ORDER BY g LIMIT 1;"] True
            check dialect ["SELECT a FROM t ORDER BY g LIMIT 1 OFFSET 1;"] True
            check dialect ["SELECT g,a FROM t ORDER BY 1 LIMIT 1;"] True
            check dialect ["SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"] False
            check dialect ["SELECT a AS visible FROM t ORDER BY visible LIMIT 1;"] False
            check dialect ["SELECT a AS visible FROM t ORDER BY a LIMIT 1;"] False
            check dialect ["SELECT a AS g,g AS payload FROM t ORDER BY g LIMIT 1;"] True
            check dialect ["WITH v AS(SELECT g,a FROM t) SELECT a FROM v ORDER BY g LIMIT 1;"] True
            check dialect ["CREATE TABLE dst AS SELECT a FROM t ORDER BY g;", materialized] True
            check
                dialect
                ["CREATE TABLE dst(a INT);", "INSERT INTO dst SELECT a FROM t ORDER BY g;", materialized]
                True
        check SQLite ["SELECT (SELECT a FROM t ORDER BY g);"] True
        check DuckDB ["SELECT DISTINCT ON(g) a FROM t ORDER BY g;"] True
        check DuckDB ["SELECT DISTINCT ON(g) a FROM t ORDER BY g,a;"] False
    , testCase "SQLite and DuckDB ROWS frames observe peer order" $ do
        let check dialect expr expected = do
                let pk = if dialect == SQLite then "INTEGER" else "INT"
                    stmts =
                        [ "CREATE TABLE t(k " <> pk <> " PRIMARY KEY,g INT,a INT,spare INT);"
                        , "INSERT INTO t VALUES(1,0,7,0),(2,0,8,0),(3,0,9,0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=99;"
                        , expr
                        ]
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, expr)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB] $ \dialect -> do
            check
                dialect
                "SELECT a,COUNT(*) OVER(ORDER BY g ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                True
            check
                dialect
                "SELECT a,COUNT(a) OVER(ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                True
            check
                dialect
                "SELECT a,COUNT(a) OVER w FROM t WINDOW b AS(ORDER BY g), w AS(b ROWS 1 PRECEDING) ORDER BY a;"
                True
            check
                dialect
                "SELECT a,MIN(a) OVER(w ROWS 1 PRECEDING) FROM t WINDOW w AS(ORDER BY g) ORDER BY a;"
                True
            check
                dialect
                "SELECT a,COUNT(a) OVER(ORDER BY g ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) FROM t ORDER BY a;"
                False
            check dialect "SELECT a,COUNT(a) OVER(ORDER BY g ROWS CURRENT ROW) FROM t ORDER BY a;" False
            check
                dialect
                "SELECT a,COUNT(a) OVER(ORDER BY g RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                False
            check
                dialect
                "SELECT a,SUM(a) OVER(ORDER BY g RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                True
            check
                dialect
                "SELECT a,COUNT(a) OVER(ORDER BY g GROUPS BETWEEN 1 PRECEDING AND CURRENT ROW) FROM t ORDER BY a;"
                False
            check dialect "SELECT a,RANK() OVER(ORDER BY g ROWS 1 PRECEDING) FROM t ORDER BY a;" False
    , testCase "Explicit non-binary collations can expose the selected raw value" $ do
        let check dialect expr expected = do
                let pk = if dialect == SQLite then "INTEGER" else "INT"
                    stmts =
                        [ "CREATE TABLE t(k " <> pk <> " PRIMARY KEY,a VARCHAR,spare INT);"
                        , "INSERT INTO t VALUES(1,'a',0),(2,'A',0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=99;"
                        , expr
                        ]
                graph <- analyzeParsed dialect (BSC.unlines stmts)
                let deps = backwardSlice (StatementId 5) graph
                assertEqual (show (dialect, expr)) expected (has (StatementId 3) deps)
                assertBool "unrelated payload is still removable" (not (has (StatementId 4) deps))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        forM_ [SQLite, DuckDB] $ \dialect -> do
            check dialect "SELECT a FROM t ORDER BY a COLLATE NOCASE LIMIT 1;" True
            check dialect "SELECT a FROM t ORDER BY a COLLATE NOCASE, a COLLATE \"BINARY\" LIMIT 1;" False
            check dialect "SELECT MIN(a COLLATE NOCASE) FROM t;" True
            check dialect "SELECT MAX((a COLLATE NOCASE)) FROM t;" True
            check dialect "SELECT a,MIN(a COLLATE NOCASE) OVER () FROM t ORDER BY a;" True
            check dialect "SELECT MIN(a COLLATE \"BINARY\") FROM t;" False
            check dialect "SELECT MIN('same' COLLATE NOCASE) FILTER (WHERE a IS NOT NULL) FROM t;" False
        check SQLite "SELECT (SELECT a FROM t ORDER BY a COLLATE RTRIM);" True
        check DuckDB "SELECT MIN(a COLLATE C),MAX(a COLLATE POSIX) FROM t;" False
        check DuckDB "SELECT MIN(a COLLATE NOACCENT),MAX(a COLLATE NFC) FROM t;" True
    , testCase "unresolved column qualifiers do not bind to every table" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE actual (id INT);"
                    , "SELECT missing.id FROM actual;"
                    ]
        graph <- analyze PostgreSQL sql
        let readFacts = readsFor (StatementId 2) graph
        assertBool
            "an unresolved qualifier emits no column use"
            (all (null . readColumns) readFacts)
        assertBool
            "the table-level read is still recorded"
            (hasRead ["actual"] (opsFor (StatementId 2) graph))
        assertBool
            "the query still depends on the table definition"
            (has (StatementId 1) (dependenciesFor (StatementId 2) graph))
    , testCase "invalid SQL units retain conservative dependency barriers" $ do
        let sql = BSC.pack "SELECT FROM ; CREATE TABLE t (id INT); SELECT id FROM t;"
        result <- parseSQL (defaultParseOptions SQLite) sql
        parsed <- case result of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right value -> pure value
        case parsedUnits parsed of
            [invalid, _, _] -> do
                assertBool "invalid SQL has no parser facts" (isNothing (unitFacts invalid))
                assertBool "invalid SQL exposes its parse error" (isJust (unitParseError invalid))
                let graph =
                        analyzeStatements
                            (parsedInitialSession parsed)
                            (parsedUnits parsed)
                assertBool "invalid SQL is counted as a conservative barrier" (graphBarrierStatements graph > 0)
            units -> assertFailure ("expected three parser units, got " ++ show (length units))
    , testCase "SQLite and MySQL identifier folding is case-insensitive" $ do
        sqliteGraph <-
            analyze
                SQLite
                (BSC.unlines ["CREATE TABLE main.\"MiXeD\" (id INT);", "SELECT * FROM main.mixed;"])
        let mysqlOptions =
                (defaultParseOptions MySQL)
                    { parseServerConfig =
                        (parseServerConfig (defaultParseOptions MySQL))
                            { serverLowerCaseTableNames = 1
                            }
                    }
        mysqlGraph <-
            analyzeWith
                mysqlOptions
                (BSC.unlines ["CREATE TABLE `Db`.`MiXeD` (id INT);", "SELECT * FROM db.mixed;"])
        assertBool
            "SQLite quoted identifier case folds"
            (has (StatementId 1) (dependenciesFor (StatementId 2) sqliteGraph))
        assertBool
            "MySQL backtick identifier case folds when lower_case_table_names = 1"
            (has (StatementId 1) (dependenciesFor (StatementId 2) mysqlGraph))
    , testCase "nested CTEs shadow base tables lexically" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE base (id INT);"
                    , "CREATE TABLE inside_cte (id INT);"
                    , "CREATE TABLE nested_cte (id INT);"
                    , "WITH base AS (SELECT id FROM inside_cte)"
                    , "SELECT id FROM base WHERE EXISTS ("
                    , "  WITH base AS (SELECT id FROM nested_cte)"
                    , "  SELECT id FROM base"
                    , ");"
                    ]
        graph <- analyze PostgreSQL sql
        let deps = dependenciesFor (StatementId 4) graph
        assertEqual
            "CTE references are not external table reads"
            (Set.fromList ["inside_cte", "nested_cte"])
            (readSources (StatementId 4) graph)
        assertBool
            "the nested query does not bind to the shadowed base table"
            (not (has (StatementId 1) deps))
        assertBool
            "both CTE definitions remain dependencies"
            (has (StatementId 2) deps && has (StatementId 3) deps)
    , testCase "physical row locators need write history even through a view" $ do
        forM_ [(DuckDB, "rowid"), (PostgreSQL, "ctid")] $ \(dialect, col) -> do
            let setup =
                    [ "CREATE TABLE t(a INT,k INT UNIQUE);"
                    , "INSERT INTO t VALUES(1,11),(2,22);"
                    , "CREATE TABLE noise(a INT);"
                    , "UPDATE t SET k=k+33;"
                    , "UPDATE t SET k=k+44;"
                    ]
                view = "CREATE VIEW v AS SELECT a," <> col <> " AS p FROM t;"
                check extra observe = do
                    let stmts = setup ++ extra
                    graph <- analyzeParsed dialect (BSC.unlines stmts)
                    let deps = backwardSlice (StatementId (length stmts)) graph
                    assertBool
                        "only the input table is scoped"
                        (not (graphHasGlobalBarrier graph || has (StatementId 3) deps))
                    forM_ [4, 5] $ \sid -> assertEqual (show (dialect, extra, sid)) observe (has (StatementId sid) deps)
            check ["SELECT a," <> col <> " FROM t;"] True
            check [view, "SELECT p FROM v;"] True
            check [view, "SELECT a FROM v;"] False
            check ["SELECT a FROM t;"] False
    , testCase "PostgreSQL row versions and command IDs depend on more than table contents" $ do
        let check suffix observe = do
                let stmts =
                        [ "CREATE TABLE noise(a INT);"
                        , "CREATE TABLE t(k INT, v INT);"
                        , "INSERT INTO noise VALUES(1);"
                        , "INSERT INTO t VALUES(1,2);"
                        ]
                            ++ suffix
                graph <- analyzeParsed PostgreSQL (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertEqual (show suffix) observe (graphHasGlobalBarrier graph)
                assertEqual "earlier commands" observe (has (StatementId 3) deps)
        forM_ ["cmin", "cmax", "xmin", "xmax", "tableoid"] $ \col -> do
            let view = "CREATE VIEW v AS SELECT k," <> col <> " AS n FROM t;"
            check ["SELECT *," <> col <> " FROM t;"] True
            check [view, "SELECT n FROM v;"] True
            check [view, "SELECT k FROM v;"] False
            check ["INSERT INTO t VALUES(2,4) RETURNING " <> col <> ";"] True
            check ["SELECT k AS " <> col <> " FROM t;"] False
            check ["INSERT INTO t AS q VALUES(2,4) RETURNING q." <> col <> ";"] True
            check
                ["INSERT INTO t SELECT 2,d." <> col <> " FROM (SELECT 3 AS " <> col <> ") d RETURNING k;"]
                False
        check ["SELECT * FROM t;"] False
        check ["SELECT t.\"XMIN\" FROM (SELECT k AS \"XMIN\" FROM t) t;"] False
    , testCase "INSERT target alias cannot hide a same-named table in the source query" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE q(k INT,v INT);"
                    , "INSERT INTO q VALUES(1,0);"
                    , "UPDATE q SET v=42;"
                    , "CREATE TABLE t(x INT,y INT);"
                    , "INSERT INTO t AS q SELECT k,q.v FROM q RETURNING q.y;"
                    ]
        graph <- analyzeParsed PostgreSQL sql
        assertBool "ordinary RETURNING stays precise" (not (graphHasGlobalBarrier graph))
        assertBool "qualified source input" (has (StatementId 3) (backwardSlice (StatementId 5) graph))
    , testCase "PostgreSQL xmax can observe a rolled-back update or a row lock" $ do
        forM_ [["SAVEPOINT s;", "UPDATE t SET v=2;", "ROLLBACK TO s;"], ["SELECT k FROM t FOR UPDATE;"]] $ \history -> do
            let stmts =
                    ["CREATE TABLE t(k INT,v INT);", "INSERT INTO t VALUES(1,0);", "BEGIN;"]
                        ++ history
                        ++ ["SELECT k FROM t WHERE xmax=0;"]
            graph <- analyzeParsed PostgreSQL (BSC.unlines stmts)
            let deps = backwardSlice (StatementId (length stmts)) graph
            assertBool
                "all prior row-version changes"
                (all (\n -> has (StatementId n) deps) [1 .. length stmts])
    , testCase "PostgreSQL INSERT RETURNING ctid observes aborted inserts on the target only" $ do
        graph <-
            analyzeParsed
                PostgreSQL
                ( BSC.unlines
                    [ "CREATE TABLE noise(k INT);"
                    , "CREATE TABLE t(k INT);"
                    , "BEGIN;"
                    , "SAVEPOINT s;"
                    , "INSERT INTO t VALUES(1);"
                    , "ROLLBACK TO s;"
                    , "INSERT INTO t VALUES(2) RETURNING NEW.ctid;"
                    ]
                )
        let deps = backwardSlice (StatementId 7) graph
        assertBool "target history" (has (StatementId 5) deps)
        assertBool "table-local only" (not (graphHasGlobalBarrier graph || has (StatementId 1) deps))
    , testCase "a rolled-back PostgreSQL update can change a later ctid even with a wildcard" $ do
        forM_
            [ ["SELECT *,ctid FROM t;"]
            , ["CREATE VIEW v AS SELECT *,ctid AS p FROM t;", "SELECT p FROM v;"]
            ]
            $ \query -> do
                let stmts =
                        [ "CREATE TABLE t(a INT);"
                        , "INSERT INTO t VALUES(1);"
                        , "BEGIN;"
                        , "SAVEPOINT s;"
                        , "UPDATE t SET a=2;"
                        , "ROLLBACK TO s;"
                        , "UPDATE t SET a=3;"
                        ]
                            ++ query
                graph <- analyzeParsed PostgreSQL (BSC.unlines stmts)
                let deps = backwardSlice (StatementId (length stmts)) graph
                assertBool "retains physical history, not just live row values" (has (StatementId 5) deps)
    , testCase "a declared DuckDB rowid column shadows the physical locator" $ do
        graph <-
            analyzeParsed
                DuckDB
                "CREATE TABLE t(rowid INT,k INT UNIQUE); INSERT INTO t VALUES(1,11); UPDATE t SET k=22; SELECT rowid FROM t;"
        assertBool "ordinary column" (not (has (StatementId 3) (backwardSlice (StatementId 4) graph)))
    , testCase "DuckDB bare niladic spellings can resolve to a column" $ do
        forM_ ["current_date", "current_timestamp", "localtime", "current_catalog", "session_user"] $ \name ->
            forM_
                [ ["SELECT k," <> name <> " FROM t;"]
                , ["SELECT k FROM t WHERE " <> name <> ">5;"]
                , ["UPDATE t SET k=" <> name <> "+1;", "SELECT k FROM t;"]
                ]
                $ \query -> do
                    let stmts =
                            [ "CREATE TABLE t(k INT,\"" <> name <> "\" INT,spare INT);"
                            , "INSERT INTO t VALUES(1,2,3);"
                            , "UPDATE t SET \"" <> name <> "\"=11;"
                            , "UPDATE t SET spare=12;"
                            ]
                                ++ query
                    graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                    let deps = backwardSlice (StatementId (length stmts)) graph
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertBool (show (name, query)) (has (StatementId 3) deps)
                    assertBool "unrelated column is still removable" (not (has (StatementId 4) deps))
    , testCase "DuckDB's niladic fallback does not read an unrelated column" $ do
        graph <-
            analyzeParsed DuckDB $
                BSC.unlines
                    [ "CREATE TABLE t(k INT,spare INT);"
                    , "INSERT INTO t VALUES(1,2);"
                    , "UPDATE t SET spare=11;"
                    , "CREATE VIEW v AS SELECT k,spare FROM t;"
                    , "SELECT k,current_catalog FROM v;"
                    ]
        assertBool "no matching input" (not (has (StatementId 3) (backwardSlice (StatementId 5) graph)))
    , testCase "DuckDB niladic names can denote rows, but deferred functions still fence" $ do
        let setup = "CREATE TABLE t(k INT,v INT); INSERT INTO t VALUES(1,2); UPDATE t SET v=11; "
        rows <- analyzeParsed DuckDB (setup <> "SELECT k,current_user FROM t AS current_user;")
        assertBool "alias reads full row" (has (StatementId 3) (backwardSlice (StatementId 4) rows))
        deferred <-
            analyzeParsed
                DuckDB
                (setup <> "CREATE VIEW v AS SELECT k,current_date AS z FROM t; SELECT k,z FROM v;")
        assertBool "deferred built-in remains guarded" (graphHasGlobalBarrier deferred)
    , testCase "DROP and CREATE start a fresh table and column generation" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (old_col INT);"
                    , "INSERT INTO t VALUES (1);"
                    , "DROP TABLE t;"
                    , "CREATE TABLE t (new_col INT);"
                    , "SELECT new_col FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps = dependenciesFor (StatementId 5) graph
        assertBool "query uses the recreated generation" (has (StatementId 4) deps)
        assertBool "old data writes do not leak into the new generation" (not (has (StatementId 2) deps))
        assertBool
            "old column definitions do not leak into the new generation"
            (not (has (StatementId 1) deps))
    , testCase "only a copied generation needs its DROP before name reuse" $ do
        let check dialect copy expected = do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT); INSERT INTO t VALUES(1);"
                            , "CREATE TABLE snap(k INT);"
                            , copy
                            , "DROP TABLE t; CREATE TABLE IF NOT EXISTS t(k INT); INSERT INTO t VALUES(2);"
                            , "SELECT snap.k,t.k FROM snap,t;"
                            ]
                let deps = backwardSlice (StatementId 8) graph
                assertEqual (show (dialect, copy)) expected (has (StatementId 5) deps)
        forM_ [DuckDB, SQLite, PostgreSQL, MySQL, MariaDB] $ \dialect -> do
            check dialect "INSERT INTO snap SELECT k FROM t;" True
            check dialect "INSERT INTO snap VALUES(1);" False
            check dialect "UPDATE t SET k=k+1;" False
    , testCase "trigger writes keep both generations until either name is reused" $ do
        forM_ [SQLite, MySQL, MariaDB] $ \dialect -> do
            let trigger = case dialect of
                    SQLite -> "CREATE TRIGGER tr AFTER INSERT ON t BEGIN INSERT INTO dest VALUES(11); END;"
                    _ -> "CREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW INSERT INTO dest VALUES(11);"
            forM_ ["t", "dest"] $ \name -> do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT);"
                            , "CREATE TABLE dest(k INT);"
                            , trigger
                            , "INSERT INTO t VALUES(7);"
                            , "DROP TABLE " <> name <> ";"
                            , "CREATE TABLE IF NOT EXISTS " <> name <> "(k INT);"
                            , "INSERT INTO " <> name <> " VALUES(99);"
                            , "SELECT t.k,dest.k FROM t,dest;"
                            ]
                let deps = backwardSlice (StatementId 8) graph
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool (show (dialect, name)) (has (StatementId 5) deps)
    , testCase "retained trigger declarations keep their old target release even without firing" $ do
        forM_ ["", "DROP TRIGGER tr;"] $ \dropTrigger -> do
            graph <-
                analyzeParsed SQLite $
                    BSC.unlines
                        [ "CREATE TABLE t(k INT);"
                        , "CREATE TABLE dest(k INT);"
                        , "INSERT INTO dest VALUES(1);"
                        , "CREATE TRIGGER tr AFTER DELETE ON t BEGIN INSERT INTO dest VALUES(11); END;"
                        , dropTrigger
                        , "INSERT INTO t VALUES(7);"
                        , "DROP TABLE dest;"
                        , "CREATE TABLE IF NOT EXISTS dest(k INT);"
                        , "SELECT t.k,dest.k FROM t,dest;"
                        ]
            let extra = if BSC.null dropTrigger then 0 else 1
            assertBool "the old row must not survive" $
                has (StatementId (6 + extra)) (backwardSlice (StatementId (8 + extra)) graph)
    , testCase "trigger writes preserve late reads without coupling a self-write" $ do
        let check input body expected = do
                graph <-
                    analyzeParsed SQLite $
                        BSC.unlines
                            [ "CREATE TABLE t(k INT);"
                            , "CREATE TABLE src(k INT);"
                            , "CREATE TRIGGER tr AFTER INSERT ON t BEGIN UPDATE t SET k=k+1; " <> body <> " END;"
                            , "INSERT INTO t VALUES(7);"
                            , "DROP TABLE " <> input <> ";"
                            , "CREATE TABLE " <> input <> "(k INT);"
                            , "SELECT t.k,src.k FROM t,src;"
                            ]
                let deps = backwardSlice (StatementId 7) graph
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "only a surviving read needs the release" expected (has (StatementId 5) deps)
        check "src" "SELECT k FROM src;" True
        check "src" "" False
        check "t" "" False
    , testCase "PostgreSQL column statistics are targeted schema changes" $ do
        forM_
            [("DEFAULT", Nothing), ("-1", Just (-1)), ("+42", Just 42), ("0", Just 0), ("10001", Just 10001)]
            $ \(token, target) -> do
                graph <-
                    analyzeParsed
                        PostgreSQL
                        ( BSC.unlines
                            [ "CREATE TABLE noise(k INT);"
                            , "CREATE TABLE t(k INT, v INT);"
                            , "ALTER TABLE t ALTER COLUMN k SET STATISTICS " <> token <> ";"
                            , "SELECT v FROM t;"
                            ]
                        )
                let deps = backwardSlice (StatementId 4) graph
                assertBool "known column" (not (graphHasGlobalBarrier graph))
                assertBool
                    "prune noise but keep targeted metadata"
                    (not (has (StatementId 1) deps) && has (StatementId 3) deps)
                assertEqual
                    "statistics target"
                    [SetColumnStatistics target]
                    [ effect
                    | AlterTableOp op <- opsFor (StatementId 3) graph
                    , AlterColumn (Ident "k") _ [] Nothing effect <- alterTableChanges op
                    ]
    , testCase "PostgreSQL invalid column statistics retain the failing ALTER" $ do
        forM_
            [ "t ALTER k SET STATISTICS -2"
            , "t ALTER missing SET STATISTICS 1"
            , "v ALTER k SET STATISTICS DEFAULT"
            ]
            $ \action -> do
                graph <-
                    analyzeParsed
                        PostgreSQL
                        ("CREATE TABLE t(k INT); CREATE VIEW v AS SELECT k FROM t; ALTER TABLE " <> action <> "; SELECT 42;")
                assertBool (show action) (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL virtual column statistics can fail even for constant expressions" $ do
        forM_ ["1", "v+1"] $ \expression -> do
            graph <-
                analyzeParsed
                    PostgreSQL
                    ( BSC.unlines
                        [ "CREATE TABLE t(v INT,k INT GENERATED ALWAYS AS (" <> expression <> ") VIRTUAL);"
                        , "ALTER TABLE t ALTER k SET STATISTICS DEFAULT;"
                        , "SELECT 42;"
                        ]
                    )
            assertBool "do not erase the failing ALTER" (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL column statistics use a dialect-specific integer production" $ do
        let rejected dialect value = do
                parsed <-
                    parseSQL (defaultParseOptions dialect) ("ALTER TABLE t ALTER k SET STATISTICS " <> value <> ";")
                case parsed of
                    Right result | [unit] <- parsedUnits result -> assertBool (show (dialect, value)) (isJust (unitParseError unit))
                    _ -> assertFailure (show value)
        forM_ [DuckDB, SQLite, MySQL, MariaDB, ClickHouse] $ \dialect -> rejected dialect "12"
        forM_ ["1.0", "1+1", "2147483648", "(1)", "NULL", "'1'", ""] (rejected PostgreSQL)
    , testCase "PostgreSQL NOT VALID installs the constraint without checking old data" $ do
        let check = "CHECK (k > 0)"
            reference = "FOREIGN KEY (k) REFERENCES p(k)"
        forM_ [check, reference] $ \declaration -> do
            let setup =
                    [ "CREATE TABLE noise(a INT);"
                    , "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "INSERT INTO p VALUES(1);"
                    , "CREATE TABLE t(k INT);"
                    , "INSERT INTO t VALUES(-1);"
                    , "ALTER TABLE t ADD CONSTRAINT c " <> declaration <> " NOT VALID;"
                    ]
            graph <- analyzeParsed PostgreSQL (BSC.unlines (setup ++ ["SELECT k FROM t;"]))
            let changes sid g = concat [alterTableChanges op | AlterTableOp op <- opsFor (StatementId sid) g]
            assertBool
                "installation still checks key compatibility and expression types"
                (graphHasGlobalBarrier graph)
            case changes 6 graph of
                [AddConstraint (CheckConstraint _ _ ConstraintNotValid _ _)] -> assertEqual "check" check declaration
                [AddConstraint (ForeignKeyConstraint fk)] -> do
                    assertBool "pending foreign key" (foreignKeyNotValid fk)
                bad -> assertFailure (show bad)
            checked <-
                analyzeParsed PostgreSQL (BSC.unlines (setup ++ ["INSERT INTO t VALUES(-2);", "SELECT 42;"]))
            assertBool "new rows can still fail enforcement" (graphHasGlobalBarrier checked)
            validation <-
                analyzeParsed
                    PostgreSQL
                    (BSC.unlines (setup ++ ["ALTER TABLE t VALIDATE CONSTRAINT c;", "SELECT 42;"]))
            assertEqual "validation fact" [ValidateConstraint (Ident "c")] (changes 7 validation)
            assertBool "validation can fail on old rows" (graphHasGlobalBarrier validation)
    , testCase "PostgreSQL VALIDATE checks the kind and identity of the named constraint" $ do
        forM_ [("c", False), ("pk", True), ("missing", True), ("c, DROP CONSTRAINT c", True)] $ \(name, fenced) -> do
            let script =
                    "CREATE TABLE t(k INT,CONSTRAINT c CHECK (k>0), CONSTRAINT pk PRIMARY KEY(k)); ALTER TABLE t VALIDATE CONSTRAINT "
                        <> name
                        <> "; SELECT 42;"
            graph <- analyzeParsed PostgreSQL script
            assertEqual (show name) fenced (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL named CHECK and foreign-key renames preserve constraint identity" $ do
        forM_
            [
                ( "CREATE TABLE t(a INT, CONSTRAINT old_c CHECK(a>0));"
                , 2
                )
            ,
                ( "CREATE TABLE p(a INT, CONSTRAINT pk PRIMARY KEY(a)); CREATE TABLE t(a INT, CONSTRAINT old_c FOREIGN KEY(a) REFERENCES p(a));"
                , 3
                )
            ]
            $ \(setup, renameSid) -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        setup <> " ALTER TABLE t RENAME CONSTRAINT old_c TO new_c; ALTER TABLE t DROP CONSTRAINT new_c;"
                let ops =
                        [change | AlterTableOp op <- opsFor (StatementId renameSid) graph, change <- alterTableChanges op]
                assertEqual "typed rename action" [RenameConstraint (Ident "old_c") (Ident "new_c")] ops
                assertBool
                    "ordinary named rename and subsequent drop need no global fence"
                    (not (graphHasGlobalBarrier graph))
                assertBool
                    "drop depends on renamed identity"
                    (has (StatementId renameSid) (dependenciesFor (StatementId (renameSid + 1)) graph))
    , testCase "PostgreSQL named key rename moves its backing index slot" $ do
        forM_ ["PRIMARY KEY", "UNIQUE"] $ \kind -> do
            graph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "CREATE SCHEMA s;"
                        , "CREATE TABLE s.t(a INT, CONSTRAINT old_key " <> kind <> "(a));"
                        , "ALTER TABLE s.t RENAME CONSTRAINT old_key TO new_key;"
                        , "CREATE TABLE s.old_key(a INT);"
                        , "CREATE TABLE IF NOT EXISTS s.new_key(a INT);"
                        ]
            assertBool
                "old slot release depends on rename"
                (has (StatementId 3) (dependenciesFor (StatementId 4) graph))
            assertBool
                "new slot occupancy depends on rename"
                (has (StatementId 3) (dependenciesFor (StatementId 5) graph))
            assertBool
                "exact ordinary backing slot rename needs no global fence"
                (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL rollback restores the previous named backing index slot" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE SCHEMA s;"
                    , "CREATE TABLE s.t(a INT, CONSTRAINT old_key UNIQUE(a));"
                    , "BEGIN;"
                    , "ALTER TABLE s.t RENAME CONSTRAINT old_key TO new_key;"
                    , "ROLLBACK;"
                    , "CREATE TABLE IF NOT EXISTS s.old_key(a INT);"
                    , "CREATE TABLE s.new_key(a INT);"
                    , "SELECT a FROM s.new_key;"
                    ]
        let restored = dependenciesFor (StatementId 6) graph
        assertBool "the original backing declaration occupies its old slot" (has (StatementId 2) restored)
        assertBool "the restored occupancy retains rollback" (has (StatementId 5) restored)
        assertBool
            "the new slot can be created after rollback"
            (has (StatementId 7) (dependenciesFor (StatementId 8) graph))
        assertBool "ordinary restoration needs no global fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL unknown and colliding constraint renames are fenced" $ do
        forM_
            [ "CREATE TABLE t(a INT, CONSTRAINT c CHECK(a>0), CONSTRAINT d CHECK(a<10)); ALTER TABLE t RENAME CONSTRAINT c TO d;"
            , "CREATE TABLE t(a INT, CONSTRAINT c CHECK(a>0)); ALTER TABLE t RENAME CONSTRAINT missing TO d;"
            , "CREATE TABLE t(a INT, CONSTRAINT c CHECK(a>0)); CREATE TABLE child() INHERITS(t); ALTER TABLE t RENAME CONSTRAINT c TO d;"
            , "CREATE TABLE t(a INT, CONSTRAINT c UNIQUE(a)); CREATE TABLE u(a INT); CREATE INDEX d ON u(a); ALTER TABLE t RENAME CONSTRAINT c TO d;"
            ]
            $ \sql -> do
                graph <- analyzeParsed PostgreSQL sql
                assertBool "rename is not guessed" (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL table constraint rename syntax is standalone and dialect-specific" $ do
        let rejected dialect sql = do
                parsed <- parseSQL (defaultParseOptions dialect) sql
                case parsed of
                    Right result | [unit] <- parsedUnits result -> assertBool (show (dialect, sql)) (isJust (unitParseError unit))
                    _ -> assertFailure (show dialect)
        forM_ [DuckDB, SQLite, MySQL, MariaDB, ClickHouse] $ \dialect ->
            rejected dialect "ALTER TABLE t RENAME CONSTRAINT c TO d;"
        rejected PostgreSQL "ALTER TABLE t RENAME CONSTRAINT c TO d, DROP CONSTRAINT d;"
    , testCase "PostgreSQL table validation syntax stays dialect and constraint specific" $ do
        let rejected dialect sql = do
                parsed <- parseSQL (defaultParseOptions dialect) sql
                case parsed of
                    Right result | [unit] <- parsedUnits result -> assertBool (show (dialect, sql)) (isJust (unitParseError unit))
                    _ -> assertFailure (show sql)
        forM_ [DuckDB, SQLite, MySQL, MariaDB, ClickHouse] $ \dialect -> do
            rejected dialect "ALTER TABLE t ADD CONSTRAINT c CHECK (a>0) NOT VALID;"
            rejected dialect "ALTER TABLE t VALIDATE CONSTRAINT c;"
        rejected PostgreSQL "ALTER TABLE t ADD CONSTRAINT c UNIQUE (a) NOT VALID;"
        rejected PostgreSQL "ALTER TABLE t ADD CONSTRAINT c PRIMARY KEY (a) NOT VALID;"
    , testCase "PostgreSQL parent cascades are schema writes to surviving children" $ do
        forM_
            [ "DROP TABLE s.p CASCADE;"
            , "DROP SCHEMA s CASCADE;"
            , "ALTER TABLE s.p DROP COLUMN k CASCADE;"
            , "ALTER TABLE s.p DROP CONSTRAINT pk CASCADE;"
            ]
            $ \release -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE SCHEMA s;"
                            , "CREATE TABLE s.p(k INT CONSTRAINT pk PRIMARY KEY);"
                            , "CREATE TABLE c(k INT REFERENCES s.p(k));"
                            , "CREATE TABLE spare(x INT);"
                            , release
                            , "INSERT INTO c VALUES(11);"
                            , "SELECT k FROM c;"
                            ]
                let deps = backwardSlice (StatementId 7) graph
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool (show release) (has (StatementId 5) deps)
                assertBool "unrelated relation" (not (has (StatementId 4) deps))
    , testCase "PostgreSQL standalone foreign-key indexes release the child on CASCADE" $ do
        let check target referenced expected = do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY,x INT);"
                            , "CREATE UNIQUE INDEX ix ON p(x,k);"
                            , "CREATE UNIQUE INDEX spare ON p(x);"
                            , "CREATE TABLE c(k INT,x INT," <> referenced <> ");"
                            , "DROP INDEX " <> target <> " CASCADE;"
                            , if expected then "INSERT INTO c VALUES(11,2);" else "INSERT INTO c VALUES(NULL,NULL);"
                            , "SELECT k FROM c;"
                            ]
                let deps = backwardSlice (StatementId 7) graph
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "only the matching support matters" expected (has (StatementId 5) deps)
        check "ix" "FOREIGN KEY(k,x) REFERENCES p(k,x)" True
        check "spare" "FOREIGN KEY(k,x) REFERENCES p(k,x)" False
        check "ix" "FOREIGN KEY(k) REFERENCES p" False
    , testCase "PostgreSQL disputed foreign-key support does not pick an arbitrary key" $ do
        forM_ ["DROP INDEX ix CASCADE;", "ALTER TABLE p DROP CONSTRAINT uq CASCADE;", "DROP INDEX ix;"] $ \remove -> do
            graph <-
                analyzeParsed PostgreSQL $
                    BSC.unlines
                        [ "CREATE TABLE p(k INT);"
                        , "CREATE UNIQUE INDEX ix ON p(k);"
                        , "ALTER TABLE p ADD CONSTRAINT uq UNIQUE(k);"
                        , "CREATE TABLE c(k INT REFERENCES p(k) ON DELETE CASCADE);"
                        , remove
                        , "DELETE FROM p;"
                        , "SELECT k FROM c;"
                        ]
            assertBool (show remove) (graphHasGlobalBarrier graph)
    , testCase "PostgreSQL detached ALTER references can retain the old parent" $ do
        forM_
            [ "ALTER TABLE c ADD CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k);"
            , "ALTER TABLE c ADD COLUMN x INT CONSTRAINT fk REFERENCES p(k);"
            ]
            $ \add -> do
                graph <-
                    analyzeParsed PostgreSQL $
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT);"
                            , add
                            , "ALTER TABLE c DROP CONSTRAINT fk;"
                            , "DROP TABLE p;"
                            , "CREATE TABLE p(k INT);"
                            , "SELECT p.k,c.k FROM p,c;"
                            ]
                assertBool (show add) (has (StatementId 5) (backwardSlice (StatementId 7) graph))
    , testCase "a copied PostgreSQL view must be released before DROP RESTRICT" $ do
        graph <-
            analyzeParsed PostgreSQL $
                BSC.unlines
                    [ "CREATE TABLE t(k INT); INSERT INTO t VALUES(1);"
                    , "CREATE VIEW v AS SELECT k FROM t; CREATE VIEW w AS SELECT k FROM v;"
                    , "CREATE TABLE snap AS SELECT k FROM w;"
                    , "DROP VIEW w; DROP VIEW v; DROP TABLE t;"
                    , "CREATE TABLE IF NOT EXISTS t(k INT); INSERT INTO t VALUES(2);"
                    , "SELECT snap.k,t.k FROM snap,t;"
                    ]
        let deps = backwardSlice (StatementId 11) graph
        forM_ [6, 7, 8] $ \i -> assertBool ("keep release " ++ show i) (has (StatementId i) deps)
    , testCase "MySQL and MariaDB bare rename destinations use the active database" $ do
        forM_ [MySQL, MariaDB] $ \dialect ->
            forM_ ["ALTER TABLE a.t RENAME TO ", "RENAME TABLE a.t TO "] $ \op ->
                forM_ [("u", "b.u", "a.u"), ("a.u", "a.u", "b.u")] $ \(target, owner, other) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE DATABASE a;"
                                , "CREATE DATABASE b;"
                                , "USE b;"
                                , "CREATE TABLE a.t(k INT);"
                                , "INSERT INTO a.t VALUES(7);"
                                , "CREATE TABLE " <> other <> "(k INT);"
                                , "INSERT INTO " <> other <> " VALUES(99);"
                                , op <> target <> ";"
                                , "SELECT k FROM " <> owner <> ";"
                                ]
                    graph <- analyzeParsed dialect sql
                    let deps = backwardSlice (StatementId 9) graph
                    assertBool "precise rename" (not (graphHasGlobalBarrier graph))
                    assertBool (show (dialect, op, target, deps)) (all (\n -> has (StatementId n) deps) [4, 5, 8])
                    assertBool "unrelated owner" (not (has (StatementId 7) deps))
    , testCase "MySQL-family cross-database moves reject views and tables with triggers" $ do
        forM_ [MySQL, MariaDB] $ \dialect ->
            forM_
                [ ["CREATE VIEW a.t AS SELECT 7 AS k;"]
                , ["CREATE TABLE a.t(k INT);", "CREATE TRIGGER a.tr BEFORE INSERT ON a.t FOR EACH ROW SET NEW.k=7;"]
                ]
                $ \setup ->
                    forM_ [("u", True), ("b.u", True), ("a.u", False)] $ \(target, blocked) -> do
                        let sql =
                                ["CREATE DATABASE a;", "CREATE DATABASE b;", "USE b;"]
                                    ++ setup
                                    ++ ["RENAME TABLE a.t TO " <> target <> ";", "SELECT 42;"]
                        graph <- analyzeParsed dialect (BSC.unlines sql)
                        assertEqual (show (dialect, setup, target)) blocked (graphHasGlobalBarrier graph)
    , testCase "A bare MySQL-family rename also moves temporary tables and MariaDB sequences" $ do
        let check (dialect, definition, rename, query) = do
                let sql = BSC.unlines ["CREATE DATABASE a;", "CREATE DATABASE b;", "USE b;", definition, rename, query]
                graph <- analyzeParsed dialect sql
                let deps = backwardSlice (StatementId 6) graph
                assertBool "precise rename" (not (graphHasGlobalBarrier graph))
                assertBool (show (dialect, rename, deps)) (has (StatementId 4) deps && has (StatementId 5) deps)
        mapM_
            check
            [ (MySQL, "CREATE TEMPORARY TABLE a.t(k INT);", "ALTER TABLE a.t RENAME TO u;", "SELECT k FROM b.u;")
            , (MariaDB, "CREATE TEMPORARY TABLE a.t(k INT);", "RENAME TABLE a.t TO u;", "SELECT k FROM b.u;")
            ,
                ( MariaDB
                , "CREATE SEQUENCE a.t START WITH 7;"
                , "RENAME TABLE a.t TO u;"
                , "SELECT next_not_cached_value FROM b.u;"
                )
            ]
    , testCase "MariaDB ALTER TABLE planner preserves exact column order across phase rules (#712)" $ do
        let planSQL dialect initCols alterSQL = do
                parsed <- parseSQL (defaultParseOptions dialect) alterSQL >>= either (assertFailure . show) pure
                let alterOps =
                        [ a
                        | unit <- parsedUnits parsed
                        , Just fs <- [unitFacts unit]
                        , AlterTableOp a <- factOps (factSemantics fs)
                        ]
                case alterOps of
                    [alter] -> pure (planMySQLAlterColumns (parsedInitialSession parsed) (map Ident initCols) alter)
                    other -> assertFailure ("expected 1 AlterTableOp, got " <> show other)
            expectOrder label initCols alterSQL expected = do
                res <- planSQL MariaDB initCols alterSQL
                assertEqual label (Right (Just (map Ident expected))) res
            expectReject dialect label initCols alterSQL = do
                res <- planSQL dialect initCols alterSQL
                case res of
                    Left _ -> pure ()
                    other -> assertFailure (label <> ": expected rejection, got " <> show other)
        expectOrder
            "ADD d, ADD c AFTER d"
            ["a", "b"]
            "ALTER TABLE t ADD COLUMN d INT, ADD COLUMN c INT AFTER d;"
            ["a", "b", "d", "c"]
        expectOrder
            "CHANGE b d, ADD c AFTER d"
            ["a", "b"]
            "ALTER TABLE t CHANGE COLUMN b d INT, ADD COLUMN c INT AFTER d;"
            ["a", "d", "c"]
        expectOrder
            "ADD c AFTER d, CHANGE b d"
            ["a", "b"]
            "ALTER TABLE t ADD COLUMN c INT AFTER d, CHANGE COLUMN b d INT;"
            ["a", "d", "c"]
        expectOrder
            "RENAME b d, ADD c AFTER d"
            ["a", "b"]
            "ALTER TABLE t RENAME COLUMN b TO d, ADD COLUMN c INT AFTER d;"
            ["a", "d", "c"]
        expectOrder
            "ADD IF NOT EXISTS a AFTER missing, ADD c"
            ["a", "b"]
            "ALTER TABLE t ADD COLUMN IF NOT EXISTS a INT AFTER missing, ADD COLUMN c INT;"
            ["a", "b", "c"]
        expectOrder
            "DROP b, ADD IF NOT EXISTS b"
            ["a", "b"]
            "ALTER TABLE t DROP COLUMN b, ADD COLUMN IF NOT EXISTS b INT;"
            ["a"]
        expectOrder
            "CHANGE b d, ADD IF NOT EXISTS b"
            ["a", "b"]
            "ALTER TABLE t CHANGE COLUMN b d INT, ADD COLUMN IF NOT EXISTS b INT;"
            ["a", "d"]
        expectOrder
            "two ADD FIRST place second first"
            ["a", "b"]
            "ALTER TABLE t ADD COLUMN c INT FIRST, ADD COLUMN d INT FIRST;"
            ["d", "c", "a", "b"]
        expectOrder
            "mutual moves use stable field identity"
            ["a", "b", "c"]
            "ALTER TABLE t CHANGE COLUMN a a INT AFTER b, CHANGE COLUMN b b INT AFTER a;"
            ["a", "b", "c"]
        forM_ ["missing", "c"] $ \indexColumn -> do
            res <-
                planSQL
                    MariaDB
                    ["a", "b"]
                    ("ALTER TABLE t ADD COLUMN c INT FIRST, ADD INDEX ix(" <> indexColumn <> ");")
            assertEqual "mixed index action is outside the column-only planner" (Right Nothing) res
        expectReject
            MariaDB
            "forward ADD anchor"
            ["a", "b"]
            "ALTER TABLE t ADD COLUMN c INT AFTER d, ADD COLUMN d INT;"
        expectReject
            MariaDB
            "CHANGE after self (old)"
            ["a", "b"]
            "ALTER TABLE t CHANGE COLUMN b d INT AFTER b;"
        expectReject
            MariaDB
            "CHANGE after self (new)"
            ["a", "b"]
            "ALTER TABLE t CHANGE COLUMN b d INT AFTER d;"
        expectReject
            MySQL
            "MySQL single-action AFTER missing"
            ["a", "x"]
            "ALTER TABLE t CHANGE COLUMN a c BIGINT AFTER b;"
        expectReject
            MySQL
            "MySQL single-action AFTER self"
            ["a", "b"]
            "ALTER TABLE t MODIFY COLUMN b INT AFTER b;"
    , testCase "SQLite ALTER TABLE RENAME TO rejects the resolved view, not an unbound namesake" $ do
        let check setup alter raises = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                assertEqual "the independent result keeps only a rejected rename" raises $
                    has mutation (backwardSlice root graph)
            source = "CREATE TABLE src(a INT);"
            view = "CREATE VIEW t AS SELECT a FROM src;"
            tempView = "CREATE TEMP VIEW t AS SELECT a FROM src;"
            table = "CREATE TABLE t(a INT);"
            tempTable = "CREATE TEMP TABLE t(a INT);"
            rename = "ALTER TABLE t RENAME TO moved;"
            mainRename = "ALTER TABLE main.t RENAME TO moved;"
            tempRename = "ALTER TABLE temp.t RENAME TO moved;"
        check [source, view] rename True
        check [source, view, tempTable] rename False
        check [source, view, tempTable] mainRename True
        check [source, table, tempView] rename True
        check [source, table, tempView] mainRename False
        check [source, table, tempView] tempRename True
        check [source, view, "DROP VIEW t;", table] rename False
        check
            [source, view, "SAVEPOINT s;", "DROP VIEW t;", table, "ROLLBACK TO s;", "RELEASE s;"]
            rename
            True
    , testCase "SQLite ALTER TABLE preserves errors at a just-dropped exact source" $ do
        let check setup alter raises = do
                let stmts = setup ++ [alter, "SELECT 42;"]
                    root = StatementId (length stmts)
                    mutation = StatementId (length stmts - 1)
                graph <- analyzeParsed SQLite (BSC.unlines stmts)
                assertEqual (show (setup, alter)) raises (graphHasGlobalBarrier graph)
                assertEqual "cut to an independent result" raises $
                    has mutation (backwardSlice root graph)
            tab = "CREATE TABLE t(a INT,b INT);"
            temp = "CREATE TEMP TABLE t(a INT,b INT);"
            dropMain = "DROP TABLE main.t;"
            dropTemp = "DROP TABLE temp.t;"
            addMain = "ALTER TABLE main.t ADD COLUMN c INT;"
            addTemp = "ALTER TABLE temp.t ADD COLUMN c INT;"
            addBare = "ALTER TABLE t ADD COLUMN c INT;"
        check [tab, dropMain] addMain True
        check [temp, dropTemp] addTemp True
        check [tab, dropMain] "ALTER TABLE main.t DROP COLUMN b;" True
        check [tab, dropMain] "ALTER TABLE main.t RENAME COLUMN a TO c;" True
        check [temp, dropTemp] "ALTER TABLE temp.t RENAME TO moved;" True
        check [tab, temp, dropMain] addBare False
        check [tab, temp, dropTemp] addBare False
        check [tab, dropMain, tab] addMain False
        check [tab, "SAVEPOINT r;", dropMain, "ROLLBACK TO r;", "RELEASE r;"] addMain False
        check [tab, dropMain, "SELECT 0;"] addMain True
        check [tab, dropMain, "CREATE TABLE unrelated(k INT);"] addMain False
        check [tab, dropMain, "SELECT 0;"] "ALTER TABLE main.t RENAME COLUMN a TO c;" True
        check [temp, dropTemp, "SELECT 0;"] "ALTER TABLE temp.t RENAME TO moved;" True
        check [tab, dropMain, "CREATE TABLE unrelated(k INT);"] "ALTER TABLE main.t RENAME TO moved;" False
        check
            [temp, "BEGIN;", dropTemp, "ROLLBACK;", "SELECT 0;"]
            "ALTER TABLE temp.t RENAME COLUMN a TO c;"
            False
    , testCase "Table rename facts carry statement-level IF EXISTS into both rename forms" $ do
        forM_ [("ALTER TABLE ", RequireRenameSource), ("ALTER TABLE IF EXISTS ", RenameSourceIfExists)] $ \(prefix, requirement) ->
            forM_ ["RENAME TO u;", "RENAME COLUMN k TO moved;"] $ \action -> do
                graph <- analyze DuckDB (prefix <> "memory.main.t " <> action)
                assertEqual
                    "missing source policy"
                    [requirement]
                    [policy | RenameOp policy _ <- opsFor (StatementId 1) graph]
    , testCase "table rename preserves its schema and generation" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE accounting.old_name (id INT);"
                    , "INSERT INTO accounting.old_name VALUES (1);"
                    , "ALTER TABLE accounting.old_name RENAME TO new_name;"
                    , "SELECT id FROM accounting.new_name;"
                    ]
        graph <- analyze PostgreSQL sql
        assertBool
            "rename target retains the source schema"
            ( RenameRelation
                (ref ["accounting", "old_name"])
                (objectName ["accounting", "new_name"])
                (RenameInSourceSchema IndexTableSchema)
                `elem` renamesFor (StatementId 3) graph
            )
        assertBool
            "later query resolves against the renamed generation"
            (hasRead ["accounting", "new_name"] (opsFor (StatementId 4) graph))
        assertBool
            "later query depends on rename"
            (has (StatementId 3) (dependenciesFor (StatementId 4) graph))
    , testCase "temporary tables shadow unqualified names, not explicit schemas" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE main.items (id INT);"
                    , "CREATE TABLE temp.items (id INT);"
                    , "SELECT * FROM items;"
                    , "SELECT * FROM main.items;"
                    ]
        graph <- analyze SQLite sql
        let unqualified = dependenciesFor (StatementId 3) graph
            qualified = dependenciesFor (StatementId 4) graph
        assertBool
            "unqualified lookup uses the temporary object"
            (has (StatementId 2) unqualified && not (has (StatementId 1) unqualified))
        assertBool
            "explicit schema lookup excludes the temporary object"
            (has (StatementId 1) qualified && not (has (StatementId 2) qualified))
    , testCase "INSERT SELECT writes its target and only reads its source" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE destination (id INT);"
                    , "CREATE TABLE source (id INT);"
                    , "INSERT INTO destination (id) SELECT id FROM source;"
                    , "SELECT id FROM source;"
                    ]
        graph <- analyze PostgreSQL sql
        let writes = writesFor (StatementId 3) graph
            deps = dependenciesFor (StatementId 3) graph
        assertBool
            "only the insert target is modified"
            ( hasWrite
                ["destination"]
                (InsertWrite ConflictError)
                (opsFor (StatementId 3) graph)
            )
        assertEqual
            "the SELECT input is the only source read"
            (Set.singleton "source")
            (readSources (StatementId 3) graph)
        assertEqual
            "only explicit target columns are written"
            [Ident "id"]
            (concatMap dataWriteColumns writes)
        assertEqual
            "source reads do not depend on the insert"
            (Set.singleton (StatementId 2))
            (dependenciesFor (StatementId 4) graph)
        assertBool
            "both relation definitions are necessary"
            (has (StatementId 1) deps && has (StatementId 2) deps)
    , testCase "DuckDB TRUNCATE observes incoming foreign-key rows before replacement" $ do
        let setup =
                [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                , "INSERT INTO p VALUES(1,7);"
                , "INSERT INTO c VALUES(1,11);"
                , "CREATE TABLE saved AS SELECT x FROM c;"
                ]
            tailSql = ["TRUNCATE p;", "SELECT (SELECT COUNT(*) FROM p),saved.x FROM saved;"]
            check prefix mustKeep mayRemove = do
                let stmts = prefix ++ tailSql
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                let retained = backwardSlice (StatementId (length stmts)) graph
                forM_ mustKeep $ \sid -> assertBool ("keep " <> show sid) (has (StatementId sid) retained)
                forM_ mayRemove $ \sid -> assertBool ("drop " <> show sid) (not (has (StatementId sid) retained))
        forM_ ["DELETE FROM c;", "TRUNCATE c;", "UPDATE c SET x=NULL;"] $ \cleanup ->
            check (setup ++ [cleanup, "UPDATE c SET z=999;"]) [6] [7]
        check (setup ++ ["BEGIN;", "DELETE FROM c;"]) [6, 7] []
        check (setup ++ ["BEGIN;", "DELETE FROM c;", "COMMIT;"]) [6, 7, 8] []
        check
            [ "CREATE TABLE p(k INT PRIMARY KEY,x INT REFERENCES p(k));"
            , "INSERT INTO p VALUES(1,NULL);"
            , "INSERT INTO p VALUES(2,1);"
            , "CREATE TABLE saved AS SELECT x FROM p WHERE k=2;"
            , "UPDATE p SET x=NULL WHERE k=2;"
            ]
            [5]
            []
    , testCase "DuckDB transactional parent key writes retain opening foreign-key values" $ do
        let setup =
                [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                , "INSERT INTO p VALUES(1,7);"
                , "INSERT INTO c VALUES(NULL,11);"
                , "UPDATE c SET x=1;"
                , "BEGIN;"
                , "UPDATE c SET x=NULL;"
                ]
            check statement keeps avoids = do
                let stmts = setup ++ [statement, "SELECT * FROM p;"]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let retained = backwardSlice (StatementId (length stmts)) graph
                forM_ keeps $ \sid -> assertBool ("retain " <> show sid) (has (StatementId sid) retained)
                forM_ avoids $ \sid -> assertBool ("prune " <> show sid) (not (has (StatementId sid) retained))
        forM_ ["DELETE FROM p;", "DELETE FROM p WHERE k=1;", "UPDATE p SET k=3;"] $ \statement ->
            check statement [5, 6, 7] []
        check "UPDATE p SET l=3;" [] [5, 6, 7]
    , testCase "DuckDB parent UPDATE reinsertion observes child keys without assigning the parent key" $ do
        let check payload first assigned extra updateSuffix cleanup expected = do
                let setup =
                        [ "CREATE TABLE p(k INT PRIMARY KEY,l " <> payload <> ");"
                        , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                        ]
                            ++ extra
                            ++ [ "INSERT INTO p VALUES(1," <> first <> ");"
                               , "INSERT INTO c VALUES(1,11);"
                               , "CREATE TABLE saved AS SELECT x FROM c;"
                               ]
                    stmts =
                        setup
                            ++ [ cleanup
                               , "UPDATE p SET l=" <> assigned <> updateSuffix <> ";"
                               , "SELECT CAST(p.l AS VARCHAR),saved.x FROM p,saved;"
                               ]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let cut = backwardSlice (StatementId (length stmts)) graph
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual (show (payload, extra, updateSuffix, cleanup)) expected $
                    has (StatementId (length setup + 1)) cut
        check "INT[]" "[7]" "[9]" [] "" "DELETE FROM c;" True
        check "INT[1]" "[7]" "[9]" [] "" "DROP TABLE c;" True
        check "INT" "7" "9" [] "" "DELETE FROM c;" False
        check "INT" "7" "9" ["CREATE INDEX ix ON p(l);"] "" "DELETE FROM c;" True
        check "INT" "7" "9" ["CREATE INDEX ix ON p(l);", "DROP INDEX ix;"] "" "DELETE FROM c;" False
        check "INT" "7" "9" [] " RETURNING 42" "DELETE FROM c;" True
    , testCase "DuckDB MERGE checks incoming foreign keys only for existing-row actions" $ do
        let setup =
                [ "CREATE TABLE p(k INT PRIMARY KEY,l INT[],n INT);"
                , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                , "INSERT INTO p VALUES(1,[7],7);"
                , "INSERT INTO c VALUES(NULL,11);"
                , "UPDATE c SET x=1;"
                ]
            check cleanup arm suffix mustKeep mayRemove = do
                let stmts =
                        setup
                            ++ cleanup
                            ++ [ "MERGE INTO p USING (VALUES(1),(2)) s(k) ON p.k=s.k " <> arm <> suffix <> ";"
                               , "SELECT k,l,n FROM p ORDER BY k;"
                               ]
                graph <- analyzeParsed DuckDB (BSC.unlines stmts)
                let retained = backwardSlice (StatementId (length stmts)) graph
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                forM_ mustKeep $ \sid -> assertBool ("retain " <> show sid) (has (StatementId sid) retained)
                forM_ mayRemove $ \sid -> assertBool ("prune " <> show sid) (not (has (StatementId sid) retained))
            release = ["TRUNCATE c;"]
            pending = "BEGIN;" : release
            insertArm = " WHEN NOT MATCHED THEN INSERT VALUES (s.k,[9],9)"
        check pending "WHEN MATCHED THEN DELETE" "" [5, 6, 7] []
        check pending "WHEN MATCHED THEN UPDATE SET k=3" "" [5, 6, 7] []
        check release ("WHEN MATCHED THEN UPDATE SET l=[9]" <> insertArm) "" [6] []
        check release "WHEN MATCHED THEN UPDATE SET n=9" " RETURNING 42" [6] []
        check pending ("WHEN MATCHED THEN UPDATE SET n=9" <> insertArm) "" [] [5, 6, 7]
        check pending insertArm " RETURNING 42" [] [5, 6, 7]
        check release "WHEN MATCHED THEN DELETE" "" [6] []
    , testCase "TRUNCATE records a table write" $ do
        let sql = BSC.unlines ["CREATE TABLE items (id INT);", "TRUNCATE TABLE items;"]
        graph <- analyze PostgreSQL sql
        let writes = writesFor (StatementId 2) graph
        assertBool
            "TRUNCATE modifies its target table"
            ( any
                (\write -> dataWriteTarget write == ref ["items"] && isTruncateKind (dataWriteKind write))
                writes
            )
        assertBool
            "TRUNCATE depends on the table definition"
            (has (StatementId 1) (dependenciesFor (StatementId 2) graph))
    , testCase "releasing an earlier savepoint preserves newer MySQL-family savepoints" $ do
        forM_ [(MySQL, True), (MariaDB, True), (PostgreSQL, False), (SQLite, False)] $ \(dialect, retained) -> do
            graph <-
                analyze dialect "BEGIN; SAVEPOINT a; SAVEPOINT b; RELEASE SAVEPOINT a; ROLLBACK TO SAVEPOINT b;"
            assertEqual (show dialect) retained (has (StatementId 3) (dependenciesFor (StatementId 5) graph))
    , testCase "savepoint rollback restores reaching writes and session settings fence state" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (x INT);"
                    , "BEGIN;"
                    , "INSERT INTO t VALUES (1);"
                    , "SAVEPOINT s;"
                    , "UPDATE t SET x = 2;"
                    , "ROLLBACK TO SAVEPOINT s;"
                    , "SELECT * FROM t;"
                    , "ROLLBACK;"
                    , "SELECT * FROM t;"
                    , "SET search_path TO tenant;"
                    , "SELECT * FROM t;"
                    ]
        graph <- analyze PostgreSQL sql
        let savepointTx = factPostTx (factsFor (StatementId 6) graph)
            beginTx = factPreTx (factsFor (StatementId 2) graph)
            rollbackTx = factPostTx (factsFor (StatementId 8) graph)
            afterSavepointRollback = dependenciesFor (StatementId 7) graph
            afterTransactionRollback = dependenciesFor (StatementId 9) graph
            afterSessionChange = dependenciesFor (StatementId 11) graph
        assertBool
            "BEGIN is recorded as a pre-transaction effect"
            (TxBegin BeginWarn `elem` beginTx)
        assertBool
            "ROLLBACK is recorded as a post-transaction effect"
            (TxRollbackAll `elem` rollbackTx)
        assertBool
            "ROLLBACK TO is recognized from this statement, not the whole script"
            (TxRollbackTo (Ident "s") `elem` savepointTx)
        assertBool
            "savepoint snapshot retains the earlier write"
            (has (StatementId 3) afterSavepointRollback)
        assertBool
            "savepoint rollback removes the later write from reaching state"
            (not (has (StatementId 5) afterSavepointRollback))
        assertBool
            "full rollback removes transaction writes from reaching state"
            ( not (has (StatementId 3) afterTransactionRollback)
                && not (has (StatementId 5) afterTransactionRollback)
            )
        assertBool
            "session setting is a barrier for later statements"
            (has (StatementId 10) afterSessionChange)
    , testCase "runtime tuning uses keyed session dependencies" $ do
        let sql =
                BSC.unlines
                    [ "PRAGMA automatic_index = OFF;"
                    , "CREATE TABLE t(a INTEGER);"
                    , "PRAGMA reverse_unordered_selects = ON;"
                    , "SELECT a FROM t;"
                    , "PRAGMA automatic_index = ON;"
                    , "SELECT a FROM t;"
                    ]
        graph <- analyze SQLite sql
        let deps n = dependenciesFor (StatementId n) graph
            depends a b = has (StatementId a) (deps b)
        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
        assertEqual
            "scope records the setting key"
            [SessionConfigKeyScope "automatic_index"]
            (map barrierScope (factBarriers (factsFor (StatementId 1) graph)))
        assertBool "a bare CREATE TABLE is independent" (not (depends 1 2))
        assertBool "settings for different keys stay independent" (not (depends 1 3))
        assertBool "execution depends on both active keys" (depends 1 4 && depends 3 4)
        assertBool
            "the later execution uses the updated key"
            (not (depends 1 6) && depends 3 6 && depends 5 6)
    , testCase "unknown statement syntax becomes a conservative global barrier" $ do
        let sql = BSC.unlines ["CREATE TABLE t (id INT);", "CREATE EXTENSION hstore;", "SELECT * FROM t;"]
        graph <- analyze PostgreSQL sql
        assertBool
            "unknown statement depends on all preceding state"
            (has (StatementId 1) (dependenciesFor (StatementId 2) graph))
        assertBool
            "the unknown statement is a global barrier"
            (any ((== GlobalScope) . barrierScope) (factBarriers (factsFor (StatementId 2) graph)))
        assertBool
            "following reads remain fenced by unknown effects"
            (has (StatementId 2) (dependenciesFor (StatementId 3) graph))
        assertBool
            "barrier metrics include the unsupported operation"
            (graphBarrierStatements graph > 0 && graphBarrierActions graph > 0)
    , testCase "opaque effects preserve hidden sources and scalar writes" $
        mapM_
            ( \(dialect, operation, relation) -> do
                graph <-
                    analyzeParsed dialect $
                        BSC.unlines
                            [ "CREATE TABLE t (a INT);"
                            , operation
                            , "INSERT INTO t VALUES (42);"
                            , "SELECT 0;"
                            , "SELECT * FROM " <> relation <> ";"
                            ]
                let readDeps = backwardSlice (StatementId 5) graph
                assertBool
                    ("hidden reads retain the opaque operation: " ++ BSC.unpack operation)
                    (has (StatementId 2) readDeps)
                assertBool
                    ("hidden reads retain writes after the opaque operation: " ++ BSC.unpack operation)
                    (has (StatementId 3) readDeps)
            )
            -- INHERITS is fully modeled rather than opaque.
            [ (PostgreSQL, "CREATE EXTENSION hstore;", "hidden_view")
            , (PostgreSQL, "GRANT SELECT ON t TO PUBLIC;", "hidden_view")
            , (PostgreSQL, "SELECT mutate_t();", "t")
            , (SQLite, "PRAGMA recursive_triggers=0;", "hidden_view")
            ]
    , testCase "view reads retain indexes created after the view" $ do
        graph <-
            analyze SQLite $
                BSC.unlines
                    [ "CREATE TABLE t (x INT);"
                    , "CREATE VIEW v AS SELECT * FROM t;"
                    , "CREATE INDEX ix ON t (x);"
                    , "INSERT INTO t VALUES (42);"
                    , "SELECT * FROM v;"
                    ]
        assertEqual
            "view sources include their current data and index state"
            (Set.fromList [StatementId 1, StatementId 2, StatementId 3, StatementId 4])
            (dependenciesFor (StatementId 5) graph)
    , testCase "unmodeled writes through known views fence subsequent reads" $ do
        graph <-
            analyze
                PostgreSQL
                "CREATE TABLE t (x INT); CREATE VIEW v AS SELECT * FROM t; INSERT INTO v VALUES (42); SELECT * FROM t;"
        assertEqual
            "view writes retain the known source and view"
            (Set.fromList [StatementId 1, StatementId 2])
            (dependenciesFor (StatementId 3) graph)
        assertEqual
            "base-table reads retain the conservative view write"
            (Set.fromList [StatementId 1, StatementId 3])
            (dependenciesFor (StatementId 4) graph)
        assertBool "catalog-sensitive view writes count as barriers" (graphBarrierStatements graph > 0)
    , testCase "transaction rollback restores column and index ownership" $ do
        graph <-
            analyze
                SQLite
                "CREATE TABLE t (x INT); CREATE INDEX ix ON t (x); BEGIN; ALTER TABLE t RENAME TO u; ROLLBACK; SELECT x FROM t;"
        assertEqual
            "the restored table and index, not the rename, reach the read directly"
            (Set.fromList [StatementId 1, StatementId 2, StatementId 5])
            (dependenciesFor (StatementId 6) graph)
    , testCase "DuckDB duplicate OR REPLACE INDEX retains the original catalog definition" $ do
        graph <-
            analyze
                DuckDB
                "CREATE TABLE a(x INT); CREATE TABLE b(x INT); CREATE INDEX ix ON a(x); CREATE OR REPLACE INDEX ix ON b(x); INSERT INTO a VALUES (1);"
        assertBool
            "duplicate depends on the existing index"
            (has (StatementId 3) (dependenciesFor (StatementId 4) graph))
        assertBool
            "write still sees the original index"
            (has (StatementId 3) (dependenciesFor (StatementId 5) graph))
        assertBool "the native duplicate error is a barrier" (graphHasGlobalBarrier graph)
        assertBool
            "a later observation cannot skip the rejected duplicate"
            (has (StatementId 4) (dependenciesFor (StatementId 5) graph))
    , testCase "table writes retain related indexes, triggers, and column definitions" $ do
        let table =
                TableDef
                    { tableName = objectName ["t"]
                    , tableTemporary = False
                    , tableRollbackPolicy = Just RollbackDefinitionAndRows
                    , tableColumns = [ColumnDef (Ident "id") False NoColumnDefault False [] []]
                    , tableConstraints = []
                    , tableSources = []
                    , tableFromQuery = False
                    , tableQueryTypeReferences = []
                    , tableLike = []
                    , tablePartitionParent = Nothing
                    , tableInheritParents = []
                    , tableOnCommit = Nothing
                    , tableIfNotExists = False
                    , tableOrReplace = False
                    , tableSqliteStorage = Nothing
                    , tableSqliteVirtualModule = Nothing
                    , tableStorageReadOrigin = Nothing
                    , tableCheckAlterPolicy = Nothing
                    , tableWritesMayChangeLayout = False
                    , tableKeyColumns = Set.empty
                    }
            index =
                IndexDef
                    { indexRef = NamedIndex (objectName ["ix_t_id"])
                    , indexTable = ref ["t"]
                    , indexColumns = [Ident "id"]
                    , indexUnique = False
                    , indexShape = PlainIndex
                    , indexIfNotExists = False
                    , indexPreserveOnDuplicate = False
                    , indexSchemaPlacement = IndexTableSchema
                    }
            trigger =
                TriggerDef
                    (NamedTrigger (objectName ["tr_t"]))
                    (ref ["t"])
                    TriggerAfter
                    [TriggerInsert]
                    False
                    []
                    (TriggerInline [])
                    Nothing
                    False
                    NewTrigger
                    Nothing
            graph =
                buildGraph
                    defaultSessionInit
                    [ (StatementId 1, emptySemanticFacts {factOps = [DefineTableOp table]})
                    , (StatementId 2, emptySemanticFacts {factOps = [DefineIndexOp index]})
                    , (StatementId 3, emptySemanticFacts {factOps = [DefineTriggerOp trigger]})
                    ,
                        ( StatementId 4
                        , emptySemanticFacts
                            { factOps =
                                [ WriteDataOp
                                    ( DataWrite
                                        { dataWriteTarget = ref ["t"]
                                        , dataWriteKind = InsertWrite ConflictError
                                        , dataWriteColumns = [Ident "id"]
                                        , dataWriteUnqualifiedColumns = []
                                        , dataWriteExplicitTargetGroups = []
                                        , dataWriteReads = []
                                        , dataWriteOnly = False
                                        , dataWriteOutput = NoDmlOutput
                                        }
                                    )
                                ]
                            }
                        )
                    ,
                        ( StatementId 5
                        , emptySemanticFacts
                            { factOps = [ReadOp (ReadFact (ref ["t"]) ReadData [Ident "id"] False)]
                            }
                        )
                    ]
            writeDeps = dependenciesFor (StatementId 4) graph
            readDeps = dependenciesFor (StatementId 5) graph
        assertBool
            "table writes depend on index and trigger definitions"
            (has (StatementId 2) writeDeps && has (StatementId 3) writeDeps)
        assertBool
            "reads depend on index and latest column reaching definition"
            (has (StatementId 2) readDeps && has (StatementId 4) readDeps)
    , testCase "DuckDB dependency extraction handles table references and closures" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE duck_src (id INT);"
                    , "CREATE TABLE duck_target AS SELECT * FROM duck_src;"
                    , "CREATE TABLE duck_other (id INT);"
                    , "SELECT id FROM duck_target;"
                    ]
        graph <- analyze DuckDB sql
        let depsS2 = dependenciesFor (StatementId 2) graph
            depsS4 = dependenciesFor (StatementId 4) graph
        assertBool "duck_target creation depends on duck_src" (has (StatementId 1) depsS2)
        assertBool "SELECT from duck_target depends on duck_target" (has (StatementId 2) depsS4)
        assertBool
            "SELECT from duck_target has no dependency on duck_other"
            (not (has (StatementId 3) depsS4))
    , testCase "ClickHouse dependency extraction preserves unquoted case and engine dependencies" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE EventsLog (EventId UInt64) ENGINE = MergeTree() ORDER BY EventId;"
                    , "CREATE TABLE OtherLog (OtherId UInt64) ENGINE = MergeTree() ORDER BY OtherId;"
                    , "SELECT EventId FROM EventsLog;"
                    ]
        graph <- analyze ClickHouse sql
        let depsS3 = dependenciesFor (StatementId 3) graph
        assertEqual
            "ClickHouse preserves unquoted table and column identifier case"
            ["EventId"]
            (definedColumns ["EventsLog"] (opsFor (StatementId 1) graph))
        assertBool "SELECT EventId depends on EventsLog" (has (StatementId 1) depsS3)
        assertBool "SELECT EventId has no dependency on OtherLog" (not (has (StatementId 2) depsS3))
    , testCase "triggers do not create global serialization barriers across unrelated tables" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t_target (id INT);"
                    , "CREATE TABLE t_log (msg TEXT);"
                    , "CREATE TABLE t_unrelated (x INT);"
                    , "CREATE TRIGGER tr_target AFTER INSERT ON t_target BEGIN INSERT INTO t_log VALUES ('new'); END;"
                    , "SELECT x FROM t_unrelated;"
                    ]
        graph <- analyze SQLite sql
        let unrelatedDeps = dependenciesFor (StatementId 5) graph
        assertBool "SELECT from unrelated depends on unrelated" (has (StatementId 3) unrelatedDeps)
        assertBool
            "SELECT from unrelated does not depend on trigger"
            (not (has (StatementId 4) unrelatedDeps))
        assertBool
            "SELECT from unrelated does not depend on t_target"
            (not (has (StatementId 1) unrelatedDeps))
        assertBool
            "SELECT from unrelated does not depend on t_log"
            (not (has (StatementId 2) unrelatedDeps))
    , testCase "transactions do not create global serialization barriers across unrelated tables" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t_unrelated (id INT);"
                    , "BEGIN;"
                    , "CREATE TABLE t_in_tx (val INT);"
                    , "INSERT INTO t_in_tx VALUES (42);"
                    , "COMMIT;"
                    , "SELECT id FROM t_unrelated;"
                    ]
        graph <- analyze PostgreSQL sql
        let queryDeps = dependenciesFor (StatementId 6) graph
        assertBool "Query depends on t_unrelated" (has (StatementId 1) queryDeps)
        assertBool "Query does not depend on BEGIN" (not (has (StatementId 2) queryDeps))
        assertBool "Query does not depend on t_in_tx" (not (has (StatementId 3) queryDeps))
        assertBool "Query does not depend on INSERT" (not (has (StatementId 4) queryDeps))
        assertBool "Query does not depend on COMMIT" (not (has (StatementId 5) queryDeps))
    , testCase "PostgreSQL ON COMMIT preserves the opener and closing action across a copied result" $ do
        forM_ ["DROP", "DELETE ROWS"] $ \policy -> do
            let reopen = ["CREATE TEMP TABLE t(k INT);" | policy == "DROP"]
                script =
                    [ "CREATE TEMP TABLE noise(z INT);"
                    , "BEGIN;"
                    , "CREATE TEMP TABLE t(k INT) ON COMMIT " <> policy <> ";"
                    , "INSERT INTO t VALUES(1);"
                    , "CREATE TEMP TABLE u AS SELECT k FROM t;"
                    , "COMMIT;"
                    , "BEGIN;"
                    ]
                        ++ reopen
                        ++ ["INSERT INTO t VALUES(2);", "SELECT u.k,t.k FROM u,t;"]
            graph <- analyzeParsed PostgreSQL (BSC.unlines script)
            let deps = backwardSlice (StatementId (length script)) graph
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "drop unrelated setup" (not (has (StatementId 1) deps))
            assertBool
                "create, copy, and close the first transaction"
                (all (\n -> has (StatementId n) deps) [2 .. 6])
            assertBool
                "keep the opener while DELETE ROWS remains active"
                (policy == "DROP" || has (StatementId 7) deps)
    , testCase "implicit PostgreSQL transaction boundaries depend on the client's submission mode" $ do
        let check policy =
                analyzeParsed
                    PostgreSQL
                    ( BSC.unlines
                        [ "CREATE TEMP TABLE t(k INT) ON COMMIT " <> policy <> ";"
                        , "INSERT INTO t VALUES(1);"
                        , "SELECT k FROM t;"
                        ]
                    )
        cleared <- check "DELETE ROWS"
        assertBool
            "a single batch still sees the inserted row"
            (has (StatementId 2) (backwardSlice (StatementId 3) cleared))
        dropped <- check "DROP"
        assertBool "ambiguous name lifetime" (graphHasGlobalBarrier dropped)
    , testCase "PostgreSQL batch rollback must not reach an earlier committed definition" $ do
        forM_ [[], ["BEGIN;"]] $ \opener -> do
            let script =
                    opener
                        ++ [ "CREATE TEMP TABLE t(k INT);"
                           , "COMMIT;"
                           , "BEGIN;"
                           , "INSERT INTO t VALUES(1);"
                           , "ROLLBACK;"
                           , "SELECT k FROM t;"
                           ]
            graph <- analyzeParsed PostgreSQL (BSC.unlines script)
            let deps = backwardSlice (StatementId (length script)) graph
                kept i = has (StatementId (i + length opener)) deps
            assertBool "both closes and the second opener" (all kept [1, 2, 3, 5])
            assertBool "not the rolled-back write" (not (kept 4))
            assertBool "not globally fenced" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL conditional redefinition depends on which batch rolled back" $ do
        let check prefix =
                analyzeParsed
                    PostgreSQL
                    ( BSC.unlines
                        ( ["CREATE TEMP TABLE t(k INT);"]
                            ++ prefix
                            ++ [ "BEGIN;"
                               , "INSERT INTO t VALUES(1);"
                               , "ROLLBACK;"
                               , "CREATE TEMP TABLE IF NOT EXISTS t(k INT);"
                               , "SELECT k FROM t;"
                               ]
                        )
                    )
        ambiguous <- check []
        assertBool "the first table can disappear in a batch" (graphHasGlobalBarrier ambiguous)
        committed <- check ["COMMIT;"]
        assertBool "an earlier explicit close proves existence" (not (graphHasGlobalBarrier committed))
        assertBool
            "skip the redundant replacement"
            (not (has (StatementId 6) (backwardSlice (StatementId 7) committed)))
    , testCase
        "PostgreSQL copied temporary rows must not keep a later implicit table in the old transaction"
        $ do
            graph <-
                analyzeParsed
                    PostgreSQL
                    ( BSC.unlines
                        [ "BEGIN;"
                        , "CREATE TEMP TABLE t(k INT) ON COMMIT DELETE ROWS;"
                        , "INSERT INTO t VALUES(1);"
                        , "CREATE TEMP TABLE u AS SELECT k FROM t;"
                        , "DROP TABLE t;"
                        , "COMMIT;"
                        , "CREATE TEMP TABLE z(k INT) ON COMMIT DELETE ROWS;"
                        , "INSERT INTO z VALUES(2);"
                        , "SELECT u.k,z.k FROM u LEFT JOIN z ON TRUE;"
                        ]
                    )
            let deps = backwardSlice (StatementId 9) graph
            assertBool
                "close the copied source's transaction before z is created"
                (all (\n -> has (StatementId n) deps) [1, 6, 8])
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
    , testCase "PostgreSQL batch rollback restores the pre-overwrite write frontier" $ do
        forM_ ["UPDATE t SET k=2;", "TRUNCATE t;"] $ \overwrite -> do
            graph <-
                analyzeParsed
                    PostgreSQL
                    ( BSC.unlines
                        [ "BEGIN;"
                        , "CREATE TEMP TABLE noise(x INT);"
                        , "CREATE TEMP TABLE t(k INT);"
                        , "INSERT INTO t VALUES(1);"
                        , "UPDATE t SET k=8;"
                        , "COMMIT;"
                        , overwrite
                        , "BEGIN;"
                        , "INSERT INTO t VALUES(4);"
                        , "ROLLBACK;"
                        , "SELECT k FROM t;"
                        ]
                    )
            let deps = backwardSlice (StatementId 11) graph
            assertBool
                "both possible values and the two boundaries"
                (all (\n -> has (StatementId n) deps) [4, 5, 6, 7, 8, 10])
            assertBool
                "not unrelated setup or aborted insert"
                (not (has (StatementId 2) deps || has (StatementId 9) deps))
    , testCase "ON COMMIT DELETE ROWS clears write dependencies after rollback and commit" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TEMP TABLE t (x INT) ON COMMIT DELETE ROWS;"
                    , "BEGIN;"
                    , "INSERT INTO t VALUES (1);"
                    , "ROLLBACK;"
                    , "BEGIN;"
                    , "INSERT INTO t VALUES (2);"
                    , "SELECT x FROM t;"
                    , "COMMIT;"
                    , "SELECT x FROM t;"
                    ]
        graph <- analyze PostgreSQL sql
        let beforeCommit = dependenciesFor (StatementId 7) graph
            afterCommit = dependenciesFor (StatementId 9) graph
        assertBool "the active write is needed before commit" (has (StatementId 6) beforeCommit)
        assertBool "the active write is cleared on commit" (not (has (StatementId 6) afterCommit))
        assertBool "the temporary table still exists" (has (StatementId 1) afterCommit)
    , testCase "MERGE statement extracts precise writes on target and reads on source" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE target_tbl (id INT, val INT);"
                    , "CREATE TABLE source_tbl (id INT, val INT);"
                    , "CREATE TABLE untouched_tbl (id INT);"
                    , "MERGE INTO target_tbl USING source_tbl ON target_tbl.id = source_tbl.id WHEN MATCHED THEN UPDATE SET val = source_tbl.val;"
                    ]
        graph <- analyze PostgreSQL sql
        let mergeDeps = dependenciesFor (StatementId 4) graph
        assertBool
            "MERGE has a write on target_tbl"
            (hasWrite ["target_tbl"] (MergeWrite [MergeSets [Ident "val"]]) (opsFor (StatementId 4) graph))
        assertBool
            "MERGE has a read on source_tbl"
            (hasStatementRead ["source_tbl"] (StatementId 4) graph)
        assertBool "MERGE depends on target_tbl definition" (has (StatementId 1) mergeDeps)
        assertBool "MERGE depends on source_tbl definition" (has (StatementId 2) mergeDeps)
        assertBool "MERGE does not depend on untouched_tbl" (not (has (StatementId 3) mergeDeps))
    ]
