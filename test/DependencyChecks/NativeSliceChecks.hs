module DependencyChecks.NativeSliceChecks (nativeSliceChecks, duckdbNativeSliceChecks) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Occam.Core (
    CatalogOp (WriteDataOp),
    DataWrite (dataWriteExplicitTargetGroups),
    ExplicitWriteTargetGroup (..),
    Ident (Ident),
    OracleOutcome (..),
    SemanticFacts (factOps),
    StatementId (..),
 )
import Occam.Dependency (analyzeStatements, cascadeWrites)
import Occam.Facts (StatementFacts (factSemantics))
import Occam.Oracle.DuckDB (
    DuckDBError (..),
    duckdbContractOracleTimeout,
    executeDuckDBCandidateDetailedTimeout,
    generateDuckDBContractTimeout,
 )
import Occam.Oracle.Sqlite (
    SqliteError (..),
    executeSqliteCandidateDetailedTimeout,
    generateSqliteContractTimeout,
    sqliteContractOracleTimeout,
 )
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (..),
    StatementUnit (..),
    defaultParseOptions,
    parseSQL,
 )
import Occam.Reducer (cutRemovedStatementIds)
import Occam.Slicer (backwardSlice)
import SemanticAlignmentChecks.SliceAssertions (parseAndSlice, relaxedBackwardSlice)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

nativeSliceChecks :: TestTree
nativeSliceChecks =
    testGroup
        "Execute raw dependency slices"
        [ testCase "SQLite savepoint rollback retains the committed value" $
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise (x INT);"
                , "CREATE TABLE t (x INT);"
                , "INSERT INTO t VALUES (42);"
                , "SAVEPOINT s;"
                , "UPDATE t SET x = 99;"
                , "ROLLBACK TO s;"
                , "RELEASE s;"
                , "SELECT x AS answer FROM t;"
                ]
                "SELECT 42 AS answer;"
                [1]
                [(3, "SELECT 0 AS answer WHERE 0;")]
        , testCase "SQLite trigger write keeps the trigger and firing insert" $
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise (x INT);"
                , "CREATE TABLE input (x INT);"
                , "CREATE TABLE audit (x INT);"
                , "CREATE TRIGGER log_insert AFTER INSERT ON input BEGIN INSERT INTO audit VALUES (NEW.x); END;"
                , "INSERT INTO input VALUES (42);"
                , "SELECT x AS answer FROM audit;"
                ]
                "SELECT 42 AS answer;"
                [1]
                [(4, "SELECT 0 AS answer WHERE 0;"), (5, "SELECT 0 AS answer WHERE 0;")]
        , testCase "SQLite foreign-key cascade keeps enforcement and parent delete" $
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise (x INT);"
                , "CREATE TABLE parent (id INT PRIMARY KEY);"
                , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE);"
                , "PRAGMA foreign_keys = 1;"
                , "INSERT INTO parent VALUES (42);"
                , "INSERT INTO child VALUES (42);"
                , "DELETE FROM parent WHERE id = 42;"
                , "SELECT pid AS answer FROM child;"
                ]
                "SELECT 0 AS answer WHERE 0;"
                [1]
                [(4, "SELECT 42 AS answer;"), (7, "SELECT 42 AS answer;")]
        , testCase "SQLite preserves native ALTER TABLE RENAME TO errors on views" $
            forM_
                [ (["CREATE TABLE src(a INT);", "CREATE VIEW t AS SELECT a FROM src;"], "t")
                ,
                    ( ["CREATE TABLE src(a INT);", "CREATE VIEW t AS SELECT a FROM src;", "CREATE TEMP TABLE t(a INT);"]
                    , "main.t"
                    )
                ,
                    ( ["CREATE TABLE src(a INT);", "CREATE TABLE t(a INT);", "CREATE TEMP VIEW t AS SELECT a FROM src;"]
                    , "temp.t"
                    )
                ]
                \(setup, target) -> do
                    let input = setup ++ ["ALTER TABLE " <> target <> " RENAME TO moved;", "SELECT 42;"]
                        diagnostic = "may not be altered"
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "retain the rejected rename" (Set.member (StatementId (length input - 1)) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite table rename ignores the same-named view in a different namespace" $
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE src(a INT);"
                , "CREATE VIEW t AS SELECT a FROM src;"
                , "CREATE TEMP TABLE t(a INT);"
                , "INSERT INTO temp.t VALUES(42);"
                , "ALTER TABLE temp.t RENAME TO moved;"
                , "SELECT a AS answer FROM temp.moved;"
                ]
                "SELECT 42 AS answer;"
                [1]
                [(5, "SELECT 0 AS answer WHERE 0;")]
        , testCase "SQLite ON CONFLICT cannot target a view even with INSTEAD OF triggers" $ do
            let setup =
                    [ "CREATE TABLE t(a INT,b INT);"
                    , "CREATE VIEW v AS SELECT a,b FROM t;"
                    , "CREATE TRIGGER vi INSTEAD OF INSERT ON v BEGIN INSERT INTO t VALUES(NEW.a,NEW.b); END;"
                    , "CREATE TRIGGER vu INSTEAD OF UPDATE ON v BEGIN UPDATE t SET b=NEW.b WHERE a=OLD.a; END;"
                    ]
                terminal = "SELECT 42 AS result;"
                replace = "INSERT OR REPLACE INTO v(a,b) VALUES(1,2) ON CONFLICT(a) DO UPDATE SET b=9;"
                doNothing = "INSERT INTO v(a,b) SELECT 1,2 WHERE FALSE ON CONFLICT DO NOTHING;"
                checkError dml = do
                    let input = setup ++ [dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError "cannot UPSERT a view" (BSC.unlines input)
                    checkSQLiteError "cannot UPSERT a view" (replay kept)
                phaseGroups dml = do
                    parsed <- parseSQL (defaultParseOptions SQLite) dml >>= either (assertFailure . show) pure
                    pure
                        [ dataWriteExplicitTargetGroups write
                        | unit <- parsedUnits parsed
                        , Just facts <- [unitFacts unit]
                        , WriteDataOp write <- factOps (factSemantics facts)
                        ]
                inputColumns = ExplicitTargetColumns [Ident "a", Ident "b"]
            forM_ [replace, doNothing, "REPLACE INTO v VALUES(1,2) ON CONFLICT(a) DO NOTHING;"] checkError
            phaseGroups replace
                >>= assertEqual
                    "each possible replacement and conflict effect has the original binding groups"
                    (replicate 3 [inputColumns, ConflictColumns [Ident "b"] [Ident "a"]])
            phaseGroups doNothing
                >>= assertEqual
                    "DO NOTHING still has an authored conflict group"
                    [[inputColumns, ConflictColumns [] []]]
            checkNativeSlice
                SQLite
                ( ["CREATE TABLE noise(spare INT);"]
                    ++ setup
                    ++ ["INSERT OR REPLACE INTO v VALUES(7,8);", "SELECT a,b FROM t;"]
                )
                "SELECT 7 AS a,8 AS b;"
                [1]
                []
        , testCase "SQLite rejects a missing plain UPSERT arbiter on the bound table" $ do
            let terminal = "SELECT 42 AS result;"
                checkError setup dml diagnostic = do
                    let input = setup ++ [dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError
                [ "CREATE TABLE main.t(a INT PRIMARY KEY,b INT);"
                , "CREATE TEMP TABLE t(a INT PRIMARY KEY,b INT,absent INT UNIQUE);"
                ]
                "INSERT OR IGNORE INTO main.t VALUES(1,2) ON CONFLICT(absent) DO UPDATE SET b=9;"
                "no such column: absent"
            checkError
                ["CREATE TABLE t(a INT PRIMARY KEY,b INT) WITHOUT ROWID;"]
                "INSERT INTO t VALUES(1,2) ON CONFLICT(rowid) DO NOTHING;"
                "no such column: rowid"
            forM_ ["TRUE", "FALSE", "NULL"] $ \literal ->
                checkNativeSlice
                    SQLite
                    [ "CREATE TABLE t(a INT);"
                    , "CREATE UNIQUE INDEX i ON t(" <> literal <> ");"
                    , "INSERT INTO t VALUES(1) ON CONFLICT(" <> literal <> ") DO NOTHING;"
                    , terminal
                    ]
                    terminal
                    [1, 2, 3]
                    []
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INTEGER PRIMARY KEY, g INT GENERATED ALWAYS AS (a % 10) UNIQUE);"
                , "INSERT INTO t(a) VALUES(1);"
                , "INSERT INTO t(a) VALUES(11) ON CONFLICT(g) DO NOTHING;"
                , "INSERT INTO t(a) VALUES(1) ON CONFLICT(rowid) DO NOTHING;"
                , "SELECT a,g FROM t;"
                ]
                "SELECT 1 AS a,1 AS g;"
                [1]
                []
        , testCase "SQLite DROP COLUMN rejects a live view of a just-dropped source" $ do
            let input =
                    [ "CREATE TABLE main.t(a INT,b INT);"
                    , "CREATE VIEW main.inner_v AS SELECT 1 AS a;"
                    , "CREATE VIEW main.outer_v AS SELECT a FROM main.inner_v;"
                    , "DROP VIEW main.inner_v;"
                    , "SELECT 17 WHERE FALSE;"
                    , "ALTER TABLE main.t DROP COLUMN b;"
                    , "SELECT 42;"
                    ]
                diagnostic = "error in view outer_v: no such table: main.inner_v"
            (kept, replay) <- nativeSlice SQLite input
            assertBool "prune the unrelated read before the error" (Set.notMember (StatementId 5) kept)
            checkSQLiteError diagnostic (BSC.unlines input)
            checkSQLiteError diagnostic (replay kept)
            let earlier =
                    [ "CREATE VIEW first_src AS SELECT 3 AS a;"
                    , "CREATE VIEW first_reader AS SELECT a FROM first_src;"
                    , "DROP VIEW first_src;"
                    ]
                        ++ input
                firstError = "error in view first_reader: no such table: main.first_src"
            (earlierKept, earlierReplay) <- nativeSlice SQLite earlier
            checkSQLiteError firstError (BSC.unlines earlier)
            checkSQLiteError firstError (earlierReplay earlierKept)
            checkNativeSlice
                SQLite
                ( "CREATE TEMP TABLE t(a INT,b INT);"
                    : take 4 (drop 1 input)
                    ++ ["ALTER TABLE temp.t DROP COLUMN b;", "SELECT 42;"]
                )
                "SELECT 42;"
                [1, 2, 3, 4, 5, 6]
                []
            checkNativeSlice
                SQLite
                (take 5 input ++ ["CREATE VIEW main.inner_v AS SELECT 2 AS a;"] ++ drop 5 input)
                "SELECT 42;"
                [1, 2, 3, 4, 5, 6, 7]
                []
        , testCase "SQLite view writes require a matching INSTEAD OF event" $ do
            let setup =
                    [ "CREATE TABLE t(a INT,b INT);"
                    , "INSERT INTO t VALUES(1,2);"
                    , "CREATE VIEW main.v AS SELECT a,b FROM t;"
                    , "CREATE TRIGGER vi INSTEAD OF INSERT ON main.v BEGIN INSERT INTO t VALUES(NEW.a,NEW.b); END;"
                    , "CREATE TRIGGER vu INSTEAD OF UPDATE OF b ON main.v BEGIN UPDATE t SET b=NEW.b WHERE a=OLD.a; END;"
                    ]
                checkError prior dml = do
                    let input = prior ++ ["SELECT 17 WHERE FALSE;", dml, "SELECT 42;"]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError "cannot modify v because it is a view" (BSC.unlines input)
                    checkSQLiteError "cannot modify v because it is a view" (replay kept)
            checkError setup "UPDATE main.v SET a=9 WHERE FALSE;"
            checkError setup "DELETE FROM main.v;"
            checkError
                ( take 2 setup
                    ++ [ "CREATE TEMP VIEW v AS SELECT a,b FROM main.t;"
                       , "CREATE TEMP TRIGGER vu INSTEAD OF UPDATE OF b ON temp.v BEGIN SELECT NEW.b; END;"
                       ]
                )
                "INSERT INTO temp.v VALUES(7,8);"
            checkNativeSlice
                SQLite
                ( ["CREATE TABLE noise(spare INT);"]
                    ++ setup
                    ++ [ "REPLACE INTO main.v VALUES(7,8);"
                       , "UPDATE main.v SET b=9 WHERE a=7;"
                       , "SELECT a,b FROM t ORDER BY a;"
                       ]
                )
                "SELECT 1 AS a,2 AS b UNION ALL SELECT 7,9 ORDER BY a;"
                [1]
                [(7, "SELECT 1 AS a,2 AS b;"), (8, "SELECT 1 AS a,2 AS b UNION ALL SELECT 7,8 ORDER BY a;")]
        , testCase "SQLite freshly defined views without triggers reject writes" $ do
            let terminal = "SELECT 42 AS result;"
                setup = ["CREATE TABLE t(a INT);", "INSERT INTO t VALUES(1);"]
                checkError viewDef dml diagnostic = do
                    let input = setup ++ [viewDef, "SELECT 17 WHERE FALSE;", dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
                view = "CREATE VIEW v AS SELECT a FROM t;"
            checkError view "INSERT OR REPLACE INTO v VALUES(7);" "cannot modify v because it is a view"
            checkError view "UPDATE main.v SET a=8 WHERE FALSE;" "because it is a view"
            checkError
                "CREATE TEMP VIEW v AS SELECT a FROM main.t;"
                "DELETE FROM temp.v;"
                "because it is a view"
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INT);"
                , view
                , "CREATE TRIGGER vi INSTEAD OF INSERT ON v BEGIN INSERT INTO t VALUES(NEW.a); END;"
                , "INSERT INTO v VALUES(7);"
                , "SELECT a FROM t;"
                ]
                "SELECT 7 AS a;"
                [1]
                []
        , testCase "SQLite preserves errors on a qualified name vacated by a rename" $ do
            let terminal = "SELECT 42 AS result;"
                checkError setup sql diagnostic = do
                    let input = setup ++ ["SELECT 17 WHERE FALSE;", sql, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError
                ["CREATE TABLE t(a INT);", "ALTER TABLE main.t RENAME TO moved;"]
                "INSERT INTO main.t VALUES(7);"
                "no such table: main.t"
            checkError
                ["CREATE TEMP TABLE t(a INT);", "ALTER TABLE temp.t RENAME TO moved;"]
                "UPDATE temp.t SET a=8 WHERE FALSE;"
                "no such table: temp.t"
            checkError
                ["CREATE TABLE t(a INT);", "ALTER TABLE main.t RENAME TO moved;"]
                "DROP TABLE main.t;"
                "no such table: main.t"
            checkError
                ["CREATE TABLE t(a INT);", "ALTER TABLE main.t RENAME TO moved;"]
                "ALTER TABLE main.t RENAME COLUMN a TO b;"
                "no such table: main.t"
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INT);"
                , "ALTER TABLE main.t RENAME TO moved;"
                , "INSERT INTO main.moved VALUES(4);"
                , "CREATE TABLE main.t(a INT);"
                , "INSERT INTO main.t VALUES(7);"
                , "SELECT moved.a,t.a AS b FROM main.moved,main.t;"
                ]
                "SELECT 4 AS a,7 AS b;"
                [1]
                []
        , testCase "SQLite writes preserve errors in an exact known-missing relation slot" $ do
            let terminal = "SELECT 42 AS result;"
                checkError setup dml diagnostic = do
                    let input = setup ++ ["SELECT 17 WHERE FALSE;", dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError
                ["CREATE TABLE t(a INT);", "DROP TABLE main.t;"]
                "INSERT INTO main.t VALUES(7);"
                "no such table: main.t"
            checkError
                ["CREATE TABLE main.t(a INT);", "CREATE TEMP TABLE t(a INT);", "DROP TABLE temp.t;"]
                "UPDATE temp.t SET a=8 WHERE FALSE;"
                "no such table: temp.t"
            checkError
                ["CREATE TABLE owner(a INT);", "CREATE INDEX main.t ON owner(a);"]
                "DELETE FROM main.t WHERE FALSE;"
                "no such table: main.t"
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE main.t(a INT);"
                , "CREATE TEMP TABLE t(a INT);"
                , "DROP TABLE main.t;"
                , "INSERT INTO t VALUES(7);"
                , "SELECT a FROM temp.t;"
                ]
                "SELECT 7 AS a;"
                [1]
                []
        , testCase "SQLite rejects missing written columns but retains real rowid aliases" $ do
            let table = "CREATE TABLE t(k INT PRIMARY KEY,a INT);"
                seed = "INSERT INTO t(k,a) VALUES (1,2);"
                terminal = "SELECT 42 AS result;"
                checkError declaration dml diagnostic = do
                    let input = [declaration, seed, dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError table "INSERT OR REPLACE INTO t(k,missing) VALUES (1,5);" "has no column named missing"
            checkError table "UPDATE t SET (a,missing)=(9,7) WHERE FALSE;" "no such column: missing"
            checkError
                table
                "INSERT INTO t(k,a) VALUES(2,7) ON CONFLICT(k) DO UPDATE SET missing=9 WHERE FALSE;"
                "no such column: missing"
            checkError
                "CREATE TABLE t(k INT PRIMARY KEY,a INT) WITHOUT ROWID;"
                "UPDATE t SET rowid=9 WHERE FALSE;"
                "no such column: rowid"
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , table
                , seed
                , "UPDATE t SET _rowid_=8 WHERE k=1;"
                , "INSERT INTO t(oid,k,a) VALUES (9,2,4);"
                , "SELECT rowid,k,a FROM t ORDER BY rowid;"
                ]
                "SELECT 8 AS rowid,1 AS k,2 AS a UNION ALL SELECT 9,2,4 ORDER BY rowid;"
                [1]
                []
            checkNativeSlice
                SQLite
                [ "CREATE TABLE t(k INT PRIMARY KEY,rowid INT) WITHOUT ROWID;"
                , "INSERT INTO t(k,rowid) VALUES (1,5);"
                , "UPDATE t SET rowid=7 WHERE k=1;"
                , "SELECT rowid FROM t;"
                ]
                "SELECT 7 AS rowid;"
                []
                []
        , testCase "SQLite rejects authored generated write targets before any mutation" $ do
            let table = "CREATE TABLE t(k INTEGER PRIMARY KEY,a INT,g INT AS(a+1) STORED,UNIQUE(g));"
                seed = "INSERT INTO t(k,a) VALUES (1,2);"
                terminal = "SELECT 42 AS result;"
                checkError dml diagnostic = do
                    let input = [table, seed, dml, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
                replace = "INSERT OR REPLACE INTO t(k,g) VALUES (1,5);"
            checkError "INSERT OR IGNORE INTO t(g) SELECT 9 WHERE FALSE;" "cannot INSERT into generated column"
            checkError replace "cannot INSERT into generated column"
            checkError "UPDATE t SET (g,a)=(9,7) WHERE FALSE;" "cannot UPDATE generated column"
            checkError
                "INSERT INTO t(k,a) VALUES(2,7) ON CONFLICT(k) DO UPDATE SET g=9 WHERE FALSE;"
                "cannot UPDATE generated column"
            parsed <- parseSQL (defaultParseOptions SQLite) replace >>= either (assertFailure . show) pure
            let explicit = [ExplicitTargetColumns [Ident "k", Ident "g"]]
                phaseTargets =
                    [ dataWriteExplicitTargetGroups write
                    | unit <- parsedUnits parsed
                    , Just facts <- [unitFacts unit]
                    , WriteDataOp write <- factOps (factSemantics facts)
                    ]
            assertEqual
                "replacement's deleting and inserting phases bind the same written columns"
                [explicit, explicit]
                phaseTargets
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , table
                , seed
                , "INSERT OR REPLACE INTO t(k,a,a) VALUES (1,8,9);"
                , "UPDATE t SET a=10,a=11 WHERE k=1;"
                , "INSERT INTO t(k,a) VALUES(2,11) ON CONFLICT(g) DO UPDATE SET a=13;"
                , "SELECT k,a,g FROM t;"
                ]
                "SELECT 1 AS k,13 AS a,14 AS g;"
                [1]
                []
        , testCase "SQLite requires a primary key on tables actually created WITHOUT ROWID" $ do
            let terminal = "SELECT 42 AS result;"
                checkError setup ddl = do
                    let input = setup ++ [ddl, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError "PRIMARY KEY missing" (BSC.unlines input)
                    checkSQLiteError "PRIMARY KEY missing" (replay kept)
            checkError [] "CREATE TABLE t(a INT) WITHOUT ROWID;"
            checkError [] "CREATE TABLE IF NOT EXISTS t(a INT UNIQUE) WITHOUT ROWID, STRICT;"
            checkError
                ["CREATE TEMP TABLE t(k INT);"]
                "CREATE TABLE IF NOT EXISTS main.t(a INT UNIQUE) WITHOUT ROWID;"
            checkNativeSlice
                SQLite
                [ "CREATE VIEW t AS SELECT 3 AS old;"
                , "CREATE TABLE IF NOT EXISTS t(a INT) WITHOUT ROWID;"
                , terminal
                ]
                terminal
                [1, 2]
                []
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(k INT,a INT,PRIMARY KEY(k,a)) WITHOUT ROWID;"
                , "INSERT INTO t VALUES (2,7);"
                , "SELECT k,a FROM t;"
                ]
                "SELECT 2 AS k,7 AS a;"
                [1]
                []
        , testCase "SQLite binds CREATE TABLE columns and keys only after a conditional skip" $ do
            let terminal = "SELECT 42 AS result;"
                checkError prior ddl diagnostic = do
                    let input = prior ++ [ddl, terminal]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError [] "CREATE TABLE t(a INT,\"A\" INT);" "duplicate column name"
            checkError
                []
                "CREATE TABLE IF NOT EXISTS t(a INT PRIMARY KEY,b INT PRIMARY KEY);"
                "more than one primary key"
            checkError [] "CREATE TABLE t(a INT,UNIQUE(missing));" "no such column: missing"
            checkError
                []
                "CREATE TABLE t(a INT,b INT AS(a+1),PRIMARY KEY(b));"
                "generated columns cannot be part of the PRIMARY KEY"
            checkError [] "CREATE TABLE t(g AS(1));" "must have at least one non-generated column"
            checkError
                ["CREATE TEMP TABLE t(ok INT);"]
                "CREATE TABLE IF NOT EXISTS main.t(a INT,\"A\" INT);"
                "duplicate column name"
            forM_ ["CREATE TABLE t(ok INT);", "CREATE VIEW t AS SELECT 3 AS ok;"] $ \prior ->
                checkNativeSlice
                    SQLite
                    [prior, "CREATE TABLE IF NOT EXISTS t(a INT,\"A\" INT);", terminal]
                    terminal
                    [1, 2]
                    []
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INT,b INT AS(a+1) STORED,UNIQUE(b,b));"
                , "INSERT INTO t(a) VALUES(3);"
                , "SELECT a,b FROM t;"
                ]
                "SELECT 3 AS a,4 AS b;"
                [1]
                []
        , testCase "SQLite 3.54 constraint and NOT NULL conflict slices match native execution" $ do
            checkNativeSlice
                SQLite
                [ "CREATE TABLE t(a INT,b INT);"
                , "INSERT INTO t VALUES(1,10);"
                , "ALTER TABLE t ALTER COLUMN b SET NOT NULL ON CONFLICT IGNORE;"
                , "UPDATE t SET b=20;"
                , "UPDATE t SET b=NULL;"
                , "SELECT b AS answer FROM t;"
                ]
                "SELECT 20 AS answer;"
                []
                [(4, "SELECT 10 AS answer;")]
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE t(a INT,b INT DEFAULT 7);"
                , "ALTER TABLE t ALTER COLUMN b SET NOT NULL ON CONFLICT REPLACE;"
                , "INSERT INTO t VALUES(1,NULL);"
                , "SELECT b AS answer FROM t;"
                ]
                "SELECT 7 AS answer;"
                [1]
                []
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE t(a INT,b INT);"
                , "ALTER TABLE t ADD CONSTRAINT c CHECK(b>0);"
                , "ALTER TABLE t DROP CONSTRAINT c;"
                , "ALTER TABLE t DROP COLUMN b;"
                , "INSERT INTO t VALUES(42);"
                , "SELECT a AS answer FROM t;"
                ]
                "SELECT 42 AS answer;"
                [1]
                []
        , testCase "SQLite ALTER TABLE keeps the native error after a qualified source is dropped" $
            forM_
                [ ("CREATE TABLE t(a INT,b INT);", "main.t")
                , ("CREATE TEMP TABLE t(a INT,b INT);", "temp.t")
                ]
                \(create, target) ->
                    forM_
                        ["ADD COLUMN c INT", "DROP COLUMN b", "RENAME COLUMN a TO c", "RENAME TO moved"]
                        \change -> do
                            let input =
                                    [ create
                                    , "DROP TABLE " <> target <> ";"
                                    , "ALTER TABLE " <> target <> " " <> change <> ";"
                                    , "SELECT 42;"
                                    ]
                                diagnostic = "no such table"
                            (retained, render) <- nativeSlice SQLite input
                            assertBool "retain the rejected statement" (Set.member (StatementId 3) retained)
                            checkSQLiteError diagnostic (BSC.unlines input)
                            checkSQLiteError diagnostic (render retained)
        , testCase "SQLite replay preserves exact released-relation errors across ordinary reads" $ do
            let readOnly = "SELECT 1 WHERE false;"
                checkError setup release action diagnostic = do
                    let input = [setup, release, readOnly, action, "SELECT 42 AS k;"]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            forM_
                [ ("CREATE TABLE t(k INT);", "TABLE", "main.t", "no such table: main.t")
                , ("CREATE TEMP TABLE t(k INT);", "TABLE", "temp.t", "no such table: temp.t")
                , ("CREATE VIEW t AS SELECT 1 AS k;", "VIEW", "main.t", "no such view: main.t")
                , ("CREATE TEMP VIEW t AS SELECT 1 AS k;", "VIEW", "temp.t", "no such view: temp.t")
                ]
                $ \(setup, kind, slot, diagnostic) -> do
                    let d = "DROP " <> kind <> " " <> slot <> ";"
                    checkError setup d d diagnostic
                    checkNativeSlice
                        SQLite
                        [setup, d, readOnly, "DROP " <> kind <> " IF EXISTS " <> slot <> ";", "SELECT 42 AS k;"]
                        "SELECT 42 AS k;"
                        [4]
                        []
            checkError
                "CREATE TABLE t(k INT);"
                "DROP TABLE main.t;"
                "ALTER TABLE main.t ADD COLUMN x INT;"
                "no such table: main.t"
            checkError
                "CREATE TEMP TABLE t(k INT,x INT);"
                "DROP TABLE temp.t;"
                "ALTER TABLE temp.t DROP COLUMN x;"
                "no such table: temp.t"
        , testCase "SQLite replay keeps exact table and column rename errors across ordinary reads"
            $ forM_
                [ ("CREATE TABLE t(k INT);", "main.t")
                , ("CREATE TEMP TABLE t(k INT);", "temp.t")
                ]
            $ \(setup, slot) ->
                forM_ ["RENAME TO moved", "RENAME COLUMN k TO x"] $ \action -> do
                    let dropIt = "DROP TABLE " <> slot <> ";"
                        rename = "ALTER TABLE " <> slot <> " " <> action <> ";"
                        input = [setup, dropIt, "SELECT 1 WHERE false;", rename, "SELECT 42 AS k;"]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError "no such table" (BSC.unlines input)
                    checkSQLiteError "no such table" (replay kept)
                    checkNativeSlice
                        SQLite
                        [setup, "BEGIN;", dropIt, "ROLLBACK;", "SELECT 1 WHERE false;", rename, "SELECT 42 AS k;"]
                        "SELECT 42 AS k;"
                        [6]
                        []
        , testCase "SQLite replay retains missing exact indexes and triggers across ordinary reads" $ do
            let matrix =
                    [ ("CREATE TABLE main.t(k INT);", "CREATE INDEX main.z ON t(k);", "INDEX", "main.z", "no such index")
                    , ("CREATE TABLE temp.t(k INT);", "CREATE INDEX temp.z ON t(k);", "INDEX", "temp.z", "no such index")
                    ,
                        ( "CREATE TABLE main.t(k INT);"
                        , "CREATE TRIGGER main.z AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
                        , "TRIGGER"
                        , "main.z"
                        , "no such trigger"
                        )
                    ,
                        ( "CREATE TABLE temp.t(k INT);"
                        , "CREATE TEMP TRIGGER z AFTER INSERT ON temp.t BEGIN SELECT new.k; END;"
                        , "TRIGGER"
                        , "temp.z"
                        , "no such trigger"
                        )
                    ]
            forM_ matrix $ \(table, define, kind, slot, diagnostic) -> do
                let dropIt = "DROP " <> kind <> " " <> slot <> ";"
                    before = [table, define, dropIt, "SELECT 1 WHERE false;"]
                    input = before ++ [dropIt, "SELECT 42 AS k;"]
                (kept, replay) <- nativeSlice SQLite input
                checkSQLiteError diagnostic (BSC.unlines input)
                checkSQLiteError diagnostic (replay kept)
                checkNativeSlice
                    SQLite
                    (before ++ ["DROP " <> kind <> " IF EXISTS " <> slot <> ";", "SELECT 42 AS k;"])
                    "SELECT 42 AS k;"
                    [5]
                    []
        , testCase "SQLite replay keeps wrong-class DROP errors in table/view/index slots" $ do
            let matrix =
                    [ (["CREATE TABLE main.t(k INT);"], "INDEX", "main.t", "no such index")
                    , (["CREATE TEMP VIEW t AS SELECT 1;"], "INDEX", "temp.t", "no such index")
                    ,
                        ( ["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);"]
                        , "TABLE"
                        , "main.t"
                        , "no such table"
                        )
                    , (["CREATE TABLE temp.u(k INT);", "CREATE INDEX temp.t ON u(k);"], "VIEW", "temp.t", "no such view")
                    ]
            forM_ matrix $ \(setup, kind, slot, diagnostic) -> do
                let input = setup ++ ["DROP " <> kind <> " " <> slot <> ";", "SELECT 42 AS k;"]
                (kept, replay) <- nativeSlice SQLite input
                checkSQLiteError diagnostic (BSC.unlines input)
                checkSQLiteError diagnostic (replay kept)
                checkNativeSlice
                    SQLite
                    (setup ++ ["DROP " <> kind <> " IF EXISTS " <> slot <> ";", "SELECT 42 AS k;"])
                    "SELECT 42 AS k;"
                    [length setup + 1]
                    []
        , testCase "SQLite replay preserves table alterations rejected by an exact index slot" $ do
            forM_
                [ (["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);"], "main.t")
                , (["CREATE TABLE temp.u(k INT);", "CREATE INDEX temp.t ON u(k);"], "temp.t")
                ]
                $ \(setup, slot) ->
                    forM_ ["ADD COLUMN x INT", "DROP COLUMN k", "RENAME TO moved", "RENAME COLUMN k TO x"] $ \change -> do
                        let input = setup ++ ["ALTER TABLE " <> slot <> " " <> change <> ";", "SELECT 42 AS k;"]
                            diagnostic = "no such table: " <> T.pack (BSC.unpack slot)
                        (kept, replay) <- nativeSlice SQLite input
                        checkSQLiteError diagnostic (BSC.unlines input)
                        checkSQLiteError diagnostic (replay kept)
            checkNativeSlice
                SQLite
                [ "CREATE TABLE main.u(k INT);"
                , "CREATE INDEX main.t ON u(k);"
                , "CREATE TEMP TABLE t(k INT);"
                , "INSERT INTO temp.t VALUES (7);"
                , "ALTER TABLE t ADD COLUMN x INT DEFAULT 5;"
                , "ALTER TABLE temp.t RENAME COLUMN x TO y;"
                , "SELECT k,y FROM temp.t;"
                ]
                "SELECT 7 AS k, 5 AS y;"
                [1, 2]
                []
        , testCase "SQLite replay retains known CREATE TRIGGER owner and duplicate-name errors" $ do
            let mainTable = "CREATE TABLE main.t(k INT);"
                tempTable = "CREATE TABLE temp.t(k INT);"
                trig = "CREATE TRIGGER q AFTER INSERT ON main.t BEGIN SELECT new.k; END;"
                checkError setup diagnostic = do
                    let input = setup ++ ["SELECT 42 AS k;"]
                    (kept, replay) <- nativeSlice SQLite input
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (replay kept)
            checkError [mainTable, "DROP TABLE main.t;", "SELECT 1 WHERE false;", trig] "no such table: main.t"
            checkError
                ["CREATE TABLE main.u(k INT);", "CREATE INDEX main.t ON u(k);", tempTable, trig]
                "no such table: main.t"
            checkError [mainTable, trig, trig] "trigger q already exists"
            checkError
                [ mainTable
                , trig
                , "CREATE TABLE main.u(k INT);"
                , "CREATE TRIGGER q AFTER INSERT ON main.u BEGIN SELECT new.k; END;"
                ]
                "trigger q already exists"
            checkNativeSlice
                SQLite
                [ mainTable
                , trig
                , "CREATE TABLE main.u(k INT);"
                , "CREATE TRIGGER IF NOT EXISTS q AFTER INSERT ON main.u BEGIN SELECT new.k; END;"
                , tempTable
                , "CREATE TRIGGER q AFTER INSERT ON temp.t BEGIN SELECT new.k; END;"
                , "SELECT 42 AS k;"
                ]
                "SELECT 42 AS k;"
                [4, 6]
                []
        , testCase "SQLite replay retains invalid CREATE INDEX owner qualification and key NULL ordering" $ do
            let setup = ["CREATE TABLE main.t(k INT);", "CREATE TABLE temp.t(k INT);"]
            forM_ ["CREATE INDEX ", "CREATE INDEX IF NOT EXISTS "] $ \header -> do
                let checkError suffix diagnostic = do
                        let input = setup ++ [header <> suffix, "SELECT 42 AS k;"]
                        (kept, replay) <- nativeSlice SQLite input
                        checkSQLiteError diagnostic (BSC.unlines input)
                        checkSQLiteError diagnostic (replay kept)
                checkError "i ON main.t(k);" "syntax error"
                checkError "temp.i ON temp.t(k);" "syntax error"
                checkError "main.i ON t(k NULLS FIRST);" "unsupported use of NULLS FIRST"
                checkError "temp.i ON t(k DESC NULLS LAST);" "unsupported use of NULLS LAST"
            checkNativeSlice
                SQLite
                [ "CREATE TABLE main.[main.t](k INT);"
                , "CREATE INDEX main.i ON [main.t](k COLLATE BINARY DESC);"
                , "SELECT 42 AS k;"
                ]
                "SELECT 42 AS k;"
                [2]
                []
        , testCase "SQLite preserves the tied payload in an ordered UNION ALL page" $
            checkTiedUnionPage
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL SELECT 9,'z' ORDER BY 1 LIMIT 1;"
        , testCase "SQLite complete sort keeps distinct integer and real result values in BLOB" $
            checkStoredPeerByExecution
                SQLite
                "BLOB"
                "1"
                "1.0"
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"
        , testCase "SQLite representations differ in DISTINCT, grouped output and extrema" $
            forM_
                [ "SELECT DISTINCT g,a FROM t;"
                , "SELECT a,COUNT(*) FROM t GROUP BY a COLLATE BINARY;"
                , "SELECT MIN(a),MAX(a) FROM t;"
                , "SELECT COUNT(*) FROM t HAVING typeof(MIN(a)) = 'real';"
                ]
                (checkStoredPeerByExecution SQLite "BLOB" "1" "1.0" "UPDATE t SET rowid=20 WHERE k=1;")
        , testCase "SQLite quoted BLOB and STRICT ANY preserve the storage class of numeric peers" $
            forM_
                [ ("CREATE TABLE t(k INT PRIMARY KEY,g INT,a ANY,spare INT) STRICT;", [], "rowid")
                , ("CREATE TABLE t(k INT PRIMARY KEY,g INT,a [BLOB],spare INT);", [], "rowid")
                , ("CREATE TABLE t(k INT PRIMARY KEY,g INT,a VARBLOB,spare INT);", [], "rowid")
                , ("CREATE TABLE t(k INT PRIMARY KEY,g INT,a \"FLOAT BLOB\",spare INT);", [], "rowid")
                , ("CREATE TABLE t(k INT PRIMARY KEY,g INT,a \"ANY\",spare INT) WITHOUT ROWID, STRICT;", [], "k")
                ,
                    ( "CREATE TABLE t(k INT PRIMARY KEY,g INT,spare INT) STRICT;"
                    , ["ALTER TABLE t ADD COLUMN a ANY;"]
                    , "rowid"
                    )
                ]
                \(definition, extra, key) ->
                    forM_
                        [ ["SELECT g,a FROM t ORDER BY g,a LIMIT 1;"]
                        ,
                            [ "CREATE VIEW v AS SELECT DISTINCT a FROM t;"
                            , "SELECT typeof(a),CAST(a AS TEXT) FROM v;"
                            ]
                        ,
                            [ "CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING typeof(n)='real';"
                            , "SELECT COUNT(*) FROM v;"
                            ]
                        ]
                        \queries -> do
                            let setup =
                                    [definition] ++ extra ++ ["INSERT INTO t(k,g,a,spare) VALUES(1,0,1,0),(2,0,1.0,0);"]
                                move = "UPDATE t SET " <> key <> "=20 WHERE k=1;"
                                moveId = length setup + 1
                                input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                            checkNativeSlice
                                SQLite
                                input
                                (BSC.unlines (setup ++ [move] ++ queries))
                                [moveId + 1]
                                [(moveId, BSC.unlines (setup ++ queries))]
        , testCase "SQLite window extrema retain the chosen integer or real value" $
            forM_
                [ ["SELECT MIN(a) OVER () AS q FROM t ORDER BY q;"]
                ,
                    [ "CREATE VIEW v AS SELECT MAX(a) OVER w AS q FROM t WINDOW w AS (PARTITION BY g);"
                    , "SELECT q FROM v ORDER BY q;"
                    ]
                ]
                ( checkStoredPeerTailByExecution
                    SQLite
                    "BLOB"
                    "1"
                    "1.0"
                    "UPDATE t SET rowid=20 WHERE k=1;"
                )
        , testCase "SQLite set operations retain the selected integer or real representative" $
            forM_
                [ "SELECT a FROM t UNION SELECT NULL;"
                , "SELECT NULL UNION SELECT a FROM t;"
                , "SELECT a FROM t INTERSECT SELECT 1;"
                , "SELECT a FROM t EXCEPT SELECT NULL;"
                ]
                (checkStoredPeerByExecution SQLite "BLOB" "1" "1.0" "UPDATE t SET rowid=20 WHERE k=1;")
        , testCase "SQLite view membership observes physical order inside HAVING" $ do
            let input =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,a INT,spare INT);"
                    , "INSERT INTO t VALUES(1,10,0),(2,20,0),(3,30,0);"
                    , "UPDATE t SET rowid=20 WHERE k=1;"
                    , "UPDATE t SET spare=42 WHERE a<0;"
                    , "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING GROUP_CONCAT(a)='20,30,10';"
                    , "SELECT COUNT(*) AS answer FROM v;"
                    ]
            checkNativeSlice SQLite input "SELECT 1 AS answer;" [4] [(3, "SELECT 0 AS answer;")]
        , testCase "SQLite view existence retains the move preventing HAVING overflow" $ do
            let input =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,a INTEGER,spare INT);"
                    , "INSERT INTO t VALUES(1,9223372036854775807,0),(2,1,0),(3,-1,0);"
                    , "UPDATE t SET rowid=20 WHERE k=1;"
                    , "UPDATE t SET spare=42 WHERE k<0;"
                    , "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING SUM(a)>0;"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS answer;"
                    ]
            checkNativeSlice SQLite input "SELECT 1 AS answer;" [4] []
            (retained, render) <- nativeSlice SQLite input
            assertBool "necessary physical move" (Set.member (StatementId 3) retained)
            checkSQLiteError "integer overflow" (render (Set.delete (StatementId 3) retained))
        , testCase "SQLite view membership observes physical order through a HAVING alias" $ do
            let input =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,a INT,spare INT);"
                    , "INSERT INTO t VALUES(1,10,0),(2,20,0),(3,30,0);"
                    , "UPDATE t SET rowid=20 WHERE k=1;"
                    , "UPDATE t SET spare=42 WHERE a<0;"
                    , "CREATE VIEW v AS SELECT GROUP_CONCAT(a) AS n FROM t HAVING n='20,30,10';"
                    , "SELECT COUNT(*) AS answer FROM v;"
                    ]
            checkNativeSlice SQLite input "SELECT 1 AS answer;" [4] [(3, "SELECT 0 AS answer;")]
        , testCase "SQLite an unused projected SUM can still overflow in a view" $
            forM_
                [
                    ( "CREATE VIEW v AS SELECT SUM(a) AS n FROM t;"
                    , "SELECT COUNT(*) AS answer FROM v;"
                    , "SELECT 1 AS answer;"
                    )
                ,
                    ( "CREATE VIEW v AS SELECT SUM(a) OVER w AS n FROM t WINDOW w AS (PARTITION BY g);"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS answer;"
                    , "SELECT 1 AS answer;"
                    )
                ,
                    ( "CREATE VIEW v AS SELECT SUM(a) OVER (ORDER BY g ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) AS n FROM t;"
                    , "SELECT COUNT(*) AS answer FROM v;"
                    , "SELECT 3 AS answer;"
                    )
                ]
                \(definition, consumer, reference) -> do
                    let input =
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a INTEGER,spare INT);"
                            , "INSERT INTO t VALUES(1,0,9223372036854775807,0),(2,0,1,0),(3,0,-1,0);"
                            , "UPDATE t SET rowid=20 WHERE k=1;"
                            , "UPDATE t SET spare=42 WHERE k<0;"
                            , definition
                            , consumer
                            ]
                    checkNativeSlice SQLite input reference [4] []
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "necessary physical move" (Set.member (StatementId 3) retained)
                    checkSQLiteError "integer overflow" (render (Set.delete (StatementId 3) retained))
        , testCase "SQLite a view count observes the stored representative used by HAVING" $
            forM_ ["SELECT COUNT(*) FROM v;", "SELECT EXISTS(SELECT 1 FROM v);"] \consumer ->
                checkStoredPeerTailByExecution
                    SQLite
                    "BLOB"
                    "1"
                    "1.0"
                    "UPDATE t SET rowid=20 WHERE k=1;"
                    [ "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING typeof(MIN(a)) = 'real';"
                    , consumer
                    ]
        , testCase "SQLite a view count observes an unshadowed HAVING output alias" $
            checkStoredPeerTailByExecution
                SQLite
                "BLOB"
                "1"
                "1.0"
                "UPDATE t SET rowid=20 WHERE k=1;"
                [ "CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING typeof(n) = 'real';"
                , "SELECT COUNT(*) FROM v;"
                ]
        , testCase "SQLite sorted UNION ALL keeps equal numeric keys with different result storage" $
            forM_
                [ "SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY 1,2 LIMIT 1;"
                , "SELECT 9,NULL UNION ALL SELECT g,a FROM t ORDER BY 1,2;"
                ]
                (checkStoredPeerByExecution SQLite "BLOB" "1" "1.0" "UPDATE t SET rowid=20 WHERE k=1;")
        , testCase "SQLite VALUES comparison determines a set arm's surviving raw spelling" $ do
            let setup =
                    [ "CREATE TABLE noise(x INT);"
                    , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
                    , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
                    ]
                query =
                    "SELECT column1 AS g,column2 AS a FROM (VALUES (9,'fixed' COLLATE NOCASE) UNION SELECT g,a FROM t) ORDER BY g,a COLLATE BINARY LIMIT 1;"
                input = setup ++ ["UPDATE t SET rowid=20 WHERE k=1;", query]
            -- Native SQLite releases can choose opposite spellings;
            -- this reduction must preserve whichever one was chosen.
            checkNativeSlice SQLite input (BSC.unlines input) [1] [(4, BSC.unlines (setup ++ [query]))]
        , testCase "SQLite a left string literal can use a right set collation" $
            checkTiedCompoundByExecution
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT g,a FROM (SELECT 9 AS g,'fixed' AS a UNION SELECT g,a COLLATE NOCASE FROM t) ORDER BY g,a COLLATE BINARY LIMIT 1;"
        , testCase "SQLite resolves a named compound sort after VALUES" $
            checkTiedCompoundByExecution
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "VALUES (9,'fixed') UNION ALL SELECT g,a FROM t ORDER BY g;"
        , testCase "SQLite named result order observes raw peers through a VALUES chain" $
            checkTiedCompoundByExecution
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "VALUES (9,'fixed') UNION ALL SELECT 8,'keep' UNION ALL SELECT g,a FROM t ORDER BY g;"
        , testCase "SQLite UNION ALL VALUES keeps the tied payload of a paged sibling" $
            checkNativeSlice
                SQLite
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
                , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
                , "UPDATE t SET rowid=20 WHERE k=1;"
                , "VALUES (9,'fixed'),(8,'keep') UNION ALL SELECT g,a FROM t ORDER BY 1 LIMIT 1;"
                ]
                "SELECT 0 AS column1,'A' AS column2;"
                [1]
                [(4, "SELECT 0 AS column1,'a' AS column2;")]
        , testCase "SQLite keeps a UNION ALL peer move beside a scalar-only arm" $
            checkTiedUnionPage
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL SELECT 9,(SELECT 'fixed') ORDER BY 1 LIMIT 1;"
        , testCase "SQLite leaves room for a source-free TRUE in an ordered UNION ALL page" $
            checkTiedUnionPage
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT 9 AS g,TRUE AS a UNION ALL SELECT g,a FROM t ORDER BY 1 LIMIT 1;"
        , testCase "SQLite preserves the ordered peer sequence without LIMIT" $
            checkStandaloneOrderedPeers SQLite "UPDATE t SET rowid=20 WHERE k=1;"
        , testCase "SQLite ordered pagination keeps a correlated scalar payload" $
            checkTiedScalarSubqueryPage SQLite "UPDATE t SET rowid=20 WHERE k=1;"
        , testCase "SQLite pagination preserves a computed value from tied rows" $
            checkTiedProjectedPage SQLite "UPDATE t SET rowid=20 WHERE k=1;" "a||''" "'fixed'"
        , testCase "SQLite keeps the comparison implied by a constant UNION ALL arm" $
            checkTiedUnionPage
                SQLite
                "UPDATE t SET rowid=20 WHERE k=1;"
                "SELECT 9 AS g,UPPER('z' COLLATE NOCASE) AS a UNION ALL SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"
        , testCase "SQLite pagination keeps row choice beside a pure constant expression" $
            checkTiedProjectedPage SQLite "UPDATE t SET rowid=20 WHERE k=1;" "a" "UPPER('fixed')"
        , testCase "SQLite integer SUM observes a row move before intermediate overflow" $ do
            let input =
                    [ "CREATE TABLE noise(x INT);"
                    , "CREATE TABLE t(a INTEGER);"
                    , "INSERT INTO t VALUES (9223372036854775807),(1),(-1);"
                    , "UPDATE t SET rowid=20 WHERE rowid=1;"
                    , "SELECT SUM(a) AS answer FROM t;"
                    ]
            checkNativeSlice SQLite input "SELECT 9223372036854775807 AS answer;" [1] []
            (retained, render) <- nativeSlice SQLite input
            assertBool "necessary physical move" (Set.member (StatementId 4) retained)
            checkSQLiteError "integer overflow" (render (Set.delete (StatementId 4) retained))
        , testCase "SQLite refuses a column drop while the released view has a live reader" $ do
            let input =
                    [ "CREATE TABLE noise(x INT);"
                    , "CREATE TABLE t(a INT,b INT);"
                    , "INSERT INTO t VALUES(1,2);"
                    , "CREATE VIEW src AS SELECT a,b FROM t;"
                    , "CREATE VIEW reader AS SELECT a FROM src;"
                    , "DROP VIEW src;"
                    , "ALTER TABLE t DROP COLUMN b;"
                    , "SELECT a FROM t;"
                    ]
                diagnostic = "error in view reader: no such table: main.src"
            (retained, render) <- nativeSlice SQLite input
            assertBool "irrelevant statement retained" (Set.notMember (StatementId 1) retained)
            assertBool
                "live reader and source release remain"
                (all ((`Set.member` retained) . StatementId) [5, 6])
            checkSQLiteError diagnostic (BSC.unlines input)
            checkSQLiteError diagnostic (render retained)
            withoutReader <-
                executeSqliteCandidateDetailedTimeout 5000000 (render (Set.delete (StatementId 5) retained))
            case withoutReader of
                Right _ -> pure ()
                _ ->
                    assertFailure
                        ("Dropping the live reader should remove the native error, got " <> show withoutReader)
        , testCase "SQLite retains native failures when ADD/DROP would change table keys" $
            forM_
                [
                    ( "CREATE TABLE t(k INT);"
                    , "ALTER TABLE t ADD COLUMN q INTEGER PRIMARY KEY;"
                    , "Cannot add a PRIMARY KEY column"
                    )
                , ("CREATE TABLE t(k INT);", "ALTER TABLE t ADD COLUMN q TEXT UNIQUE;", "Cannot add a UNIQUE column")
                ,
                    ( "CREATE TABLE t(k INTEGER PRIMARY KEY,p INT);"
                    , "ALTER TABLE t DROP COLUMN k;"
                    , "cannot drop PRIMARY KEY column"
                    )
                , ("CREATE TABLE t(k INT UNIQUE,p INT);", "ALTER TABLE t DROP COLUMN k;", "cannot drop UNIQUE column")
                ,
                    ( "CREATE TABLE t(k INT,p INT,q INT,UNIQUE(k,p));"
                    , "ALTER TABLE t DROP COLUMN k;"
                    , "after drop column"
                    )
                ]
                \(definition, alter, diagnostic) -> do
                    let input = [definition, alter, "SELECT 42;"]
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "keep rejected key mutation" (Set.member (StatementId 2) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite preserves native DROP COLUMN errors from live index inputs" $
            forM_
                [ ["CREATE INDEX ix ON t(b);"]
                , ["CREATE INDEX ix ON t(abs(b));"]
                , ["CREATE UNIQUE INDEX ix ON t(a) WHERE b > 0;"]
                , ["CREATE INDEX ix ON t(a) WHERE b > 0;", "BEGIN;", "DROP INDEX ix;", "ROLLBACK;"]
                ]
                \setup -> do
                    let input = "CREATE TABLE t(a INT,b INT,c INT);" : setup ++ ["ALTER TABLE t DROP COLUMN b;", "SELECT 42;"]
                        diagnostic = "error in index ix after drop column"
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "retain rejected DROP" (Set.member (StatementId (length input - 1)) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite preserves native DROP COLUMN errors from surviving generated inputs" $
            forM_
                [ (["CREATE TABLE t(a INT,b INT AS (a+1),keep INT);"], "a")
                , (["CREATE TABLE t(a INT,b INT AS (a+1),c INT AS (b+1),keep INT);"], "b")
                , (["CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1) STORED,keep INT);"], "a")
                , (["CREATE TABLE t(a INT,keep INT);", "ALTER TABLE t ADD COLUMN b INT AS (a+1) VIRTUAL;"], "a")
                ]
                \(setup, dropped) -> do
                    let input = setup ++ ["ALTER TABLE t DROP COLUMN " <> dropped <> ";", "SELECT 42;"]
                        diagnostic = "error in table t after drop column: no such column"
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "retain the rejected DROP" (Set.member (StatementId (length input - 1)) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite preserves native DROP COLUMN errors from the declared column set" $
            forM_
                [ (["CREATE TABLE t(a INT);"], "a", "no other columns exist")
                , (["CREATE TABLE t(a INT,b INT AS (42));"], "a", "must have at least one non-generated column")
                ,
                    ( ["CREATE TABLE t(a INT,b INT AS (42) STORED,c INT AS (b+1));"]
                    , "a"
                    , "must have at least one non-generated column"
                    )
                , (["CREATE TABLE t(a INT,b INT);", "ALTER TABLE t DROP COLUMN b;"], "b", "no such column")
                ]
                \(setup, dropped, diagnostic) -> do
                    let input = setup ++ ["ALTER TABLE t DROP COLUMN " <> dropped <> ";", "SELECT 42;"]
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "retain the rejected DROP" (Set.member (StatementId (length input - 1)) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite preserves native RENAME COLUMN errors from declarations and views" $
            forM_
                [ (["CREATE TABLE t(a INT,b INT);"], "missing TO c", "no such column")
                , (["CREATE TABLE t(a INT,b INT);"], "a TO b", "duplicate column name")
                ,
                    ( ["CREATE TABLE source(a INT);", "CREATE VIEW t AS SELECT a FROM source;"]
                    , "a TO b"
                    , "cannot rename columns of view"
                    )
                ]
                \(setup, columns, diagnostic) -> do
                    let input = setup ++ ["ALTER TABLE t RENAME COLUMN " <> columns <> ";", "SELECT 42;"]
                    (retained, render) <- nativeSlice SQLite input
                    assertBool "retain the rejected rename" (Set.member (StatementId (length input - 1)) retained)
                    checkSQLiteError diagnostic (BSC.unlines input)
                    checkSQLiteError diagnostic (render retained)
        , testCase "SQLite duplicate ADD COLUMN rejects the original and its raw slice" $
            checkDuplicateColumnError SQLite "duplicate column name: k"
        , sqliteForeignKeyBoundaryChecks
        , generatedNativeSliceChecks SQLite
        ]

duckdbNativeSliceChecks :: TestTree
duckdbNativeSliceChecks =
    testGroup
        "Execute DuckDB dependency slices"
        [ generatedNativeSliceChecks DuckDB
        , testCase "DuckDB implicit MERGE INSERT pairs sequence defaults with the native source order" $
            forM_ ["INSERT BY NAME", "INSERT (j) VALUES (x.j)"] $ \action -> do
                let input =
                        [ "CREATE SEQUENCE seq START 11;"
                        , "CREATE TABLE t(i INT DEFAULT nextval('seq'),j INT);"
                        , "CREATE TABLE noise(x INT);"
                        , "CREATE TABLE s(k INT PRIMARY KEY,j INT);"
                        , "INSERT INTO s VALUES(1,7),(2,8);"
                        , "UPDATE s SET k=3 WHERE k=1;"
                        , "MERGE INTO t USING (SELECT j FROM s) x ON false WHEN NOT MATCHED THEN " <> action <> ";"
                        , "SELECT i,j FROM t ORDER BY i;"
                        ]
                    expected = "SELECT * FROM (VALUES (11,8),(12,7)) t(i,j) ORDER BY i;"
                    changed = "SELECT * FROM (VALUES (11,7),(12,8)) t(i,j) ORDER BY i;"
                    sql = BSC.unlines input
                -- Strict mode intentionally keeps global deferred-expression
                -- history; unrelated SQL must disappear from the CLI's relaxed cut.
                checkNativeSlice DuckDB input expected [] [(6, changed)]
                (parsed, graph, _, _) <- parseAndSlice DuckDB sql 8
                let (kept, cut) = relaxedBackwardSlice sql parsed graph 8
                assertEqual "exact CLI slice drops only the noise" (IntSet.fromList [1, 2, 4, 5, 6, 7, 8]) kept
                oracle <- generateDuckDBContractTimeout 5000000 expected >>= either (assertFailure . show) pure
                assertEqual "CLI slice preserves native order" OracleAccepted
                    =<< duckdbContractOracleTimeout 5000000 oracle cut
        , testCase "DuckDB MATCHED may implicitly insert another row with omitted defaults" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t(i INT DEFAULT 42,j INT);"
                , "INSERT INTO t VALUES(3,1);"
                , "MERGE INTO t USING (SELECT 7 AS j) s ON true WHEN MATCHED THEN INSERT BY NAME;"
                , "SELECT i,j FROM t ORDER BY i;"
                ]
                "SELECT * FROM (VALUES (3,1),(42,7)) t(i,j) ORDER BY i;"
                []
                [(3, "SELECT 3 AS i,1 AS j;")]
        , testCase "DuckDB a bound default advances an already-observed sequence" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(x INT);"
                , "CREATE SEQUENCE seq START 4;"
                , "CREATE TABLE t(i BIGINT DEFAULT nextval('seq'), j INT);"
                , "INSERT INTO t(j) VALUES(3);"
                , "INSERT INTO t(j) VALUES(7);"
                , "SELECT currval('seq') AS answer;"
                ]
                "SELECT 5::BIGINT AS answer;"
                [1]
                [(4, "SELECT 4::BIGINT AS answer;"), (5, "SELECT 4::BIGINT AS answer;")]
        , testCase "DuckDB a view survives its input's sequence cascade and binds the replacement" $
            checkNativeSlice
                DuckDB
                [ "CREATE SEQUENCE seq;"
                , "CREATE TABLE t(i INT PRIMARY KEY DEFAULT nextval('seq'));"
                , "CREATE TABLE child(j INT PRIMARY KEY REFERENCES t(i));"
                , "CREATE TABLE grand(k INT REFERENCES child(j));"
                , "INSERT INTO t DEFAULT VALUES;"
                , "INSERT INTO child VALUES(1);"
                , "INSERT INTO grand VALUES(1);"
                , "CREATE VIEW v AS SELECT COUNT(*) AS n FROM grand;"
                , "DROP SEQUENCE seq CASCADE;"
                , "CREATE TABLE grand(k INT);"
                , "INSERT INTO grand VALUES(3),(7);"
                , "SELECT n FROM v;"
                ]
                "SELECT 2::BIGINT AS n;"
                []
                [(11, "SELECT 0::BIGINT AS n;")]
        , testCase "DuckDB standard UNPIVOT retains named input reads, null policy and slot order" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE src(id INT,x INT,y INT);"
                , "INSERT INTO src VALUES(10,1,NULL),(20,2,3);"
                , "SELECT i,label,num FROM (SELECT id,x,y FROM src) a UNPIVOT INCLUDE NULLS (v FOR k IN (y AS why,x AS ex)) u(i,label,num) ORDER BY i,label;"
                ]
                "SELECT * FROM (VALUES (10,'ex',1),(10,'why',NULL),(20,'ex',2),(20,'why',3)) u(i,label,num) ORDER BY i,label;"
                [1]
                [(3, "SELECT 0 AS i,'' AS label,0 AS num WHERE false;")]
        , testCase "DuckDB tied aggregate selections retain the source move" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE t(k INT PRIMARY KEY,a INT,g INT);"
                , "INSERT INTO t VALUES(1,10,7),(2,20,7);"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "SELECT ARG_MAX_NULLS_LAST(a,g) AS highval,ARG_MIN_NULLS_LAST(a,g) AS lowval,CAST(APPROX_TOP_K(a,1) AS VARCHAR) AS pick FROM t;"
                ]
                "SELECT 20 AS highval,20 AS lowval,'[20]' AS pick;"
                [1]
                [(4, "SELECT 10 AS highval,10 AS lowval,'[10]' AS pick;")]
        , testCase "DuckDB UNION DISTINCT observes the selected tied row" $
            checkDuckDistinctSetPage "UNION DISTINCT" "(9,'x')"
        , testCase "DuckDB INTERSECT observes the selected tied left row" $
            checkDuckDistinctSetPage "INTERSECT" "(0,'a'),(0,'A'),(9,'x')"
        , testCase "DuckDB EXCEPT observes the selected tied left row" $
            checkDuckDistinctSetPage "EXCEPT" "(1,'z')"
        , testCase "DuckDB preserves the tied payload in an ordered UNION ALL page" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL SELECT 9,'z' ORDER BY 1 LIMIT 1;"
        , testCase "DuckDB a later VALUES tuple can choose a set arm's comparison" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION (VALUES (9,'fixed'),(8,'keep' COLLATE NOCASE)) ORDER BY g,a COLLATE \"C\" LIMIT 1;"
        , testCase "DuckDB generated VALUES names win over competing right aliases" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(VALUES (9,'fixed')) UNION ALL SELECT g,a AS col0 FROM t ORDER BY col0,g;"
        , testCase "DuckDB named result order observes raw peers through a VALUES chain" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(VALUES (9,'fixed')) UNION ALL SELECT g,a FROM t UNION ALL SELECT 8 AS g,'keep' AS a ORDER BY g;"
        , testCase "DuckDB VALUES participates in an ordered set comparison" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL (VALUES (9,'fixed' COLLATE NOCASE)) ORDER BY 1,2 LIMIT 1;"
        , testCase "DuckDB keeps a UNION ALL peer move beside a scalar-only arm" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL SELECT 9,(SELECT 'fixed') ORDER BY 1 LIMIT 1;"
        , testCase "DuckDB preserves the ordered peer sequence without LIMIT" $
            checkStandaloneOrderedPeers DuckDB "UPDATE t SET k=20 WHERE k=1;"
        , testCase "DuckDB exposes the ordered result of a parenthesized SELECT" $
            checkOrderedPeerResult
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "((SELECT a,b FROM t ORDER BY a));"
        , testCase "DuckDB complete sort keeps the sign of a tied floating zero" $
            checkStoredPeerByExecution
                DuckDB
                "FLOAT"
                "'0.0'"
                "'-0.0'"
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t ORDER BY ALL LIMIT 1;"
        , testCase "DuckDB bound type aliases retain observable comparison peers" $
            forM_
                [ (["CREATE TYPE fx AS FLOAT;"], "fx", "'0.0'", "'-0.0'")
                , (["CREATE TYPE f0 AS FLOAT;", "CREATE TYPE fx AS f0;"], "fx[]", "['0.0'::FLOAT]", "['-0.0'::FLOAT]")
                ,
                    ( ["CREATE SCHEMA sch;", "CREATE TYPE sch.fx AS INTERVAL;"]
                    , "sch.fx"
                    , "INTERVAL '1 month'"
                    , "INTERVAL '30 days'"
                    )
                ]
                \(definitions, typ, first, second) ->
                    forM_
                        [ ["SELECT CAST(a AS VARCHAR) FROM (SELECT DISTINCT a FROM t) v;"]
                        , ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                        ]
                        \queries -> do
                            let setup =
                                    definitions
                                        ++ [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a " <> typ <> ",spare INT);"
                                           , "INSERT INTO t VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
                                           ]
                                move = "UPDATE t SET k=20 WHERE k=1;"
                                moveId = length setup + 1
                                input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                            checkNativeSlice
                                DuckDB
                                input
                                (BSC.unlines (setup ++ [move] ++ queries))
                                [moveId + 1]
                                [(moveId, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB preserves ALTER COLUMN TYPE errors from live standalone indexes" $
            forM_
                [ ("CREATE INDEX ix ON t(a);", "an index depends on it")
                , ("CREATE INDEX ix ON t(b);", "because there are entries that depend on it")
                ]
                \(index, diagnostic) -> do
                    let input =
                            [ "CREATE TABLE t(a INT,b INT);"
                            , index
                            , "ALTER TABLE t ALTER COLUMN a TYPE BIGINT;"
                            , "SELECT 42;"
                            ]
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the rejected type change" (Set.member (StatementId 3) retained)
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (render retained)
        , testCase "DuckDB preserves DROP COLUMN errors for linked standalone indexes" $
            forM_
                [ ("a", "an index depends on a column after it")
                , ("b", "an index depends on it")
                , ("c", "because there are entries that depend on it")
                ]
                \(column, diagnostic) -> do
                    let input =
                            [ "CREATE TABLE t(a INT,b INT,c INT);"
                            , "CREATE INDEX ix ON t(b);"
                            , "ALTER TABLE t DROP COLUMN " <> column <> ";"
                            , "SELECT 42;"
                            ]
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the rejected drop" (Set.member (StatementId 3) retained)
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (render retained)
        , testCase "DuckDB preserves ALTER COLUMN TYPE errors for generated columns and their inputs" $
            forM_
                [ ("a+1", "a", "referenced by the generated column")
                , ("CASE WHEN FALSE THEN a ELSE 42 END", "a", "referenced by the generated column")
                , ("42", "b", "Using generated columns in alter statement not supported")
                ]
                \(expression, column, diagnostic) -> do
                    let input =
                            [ "CREATE TABLE t(a INT,b INT AS(" <> expression <> "),c INT);"
                            , "ALTER TABLE t ALTER COLUMN " <> column <> " TYPE BIGINT;"
                            , "SELECT 42;"
                            ]
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the rejected type change" (Set.member (StatementId 2) retained)
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (render retained)
        , testCase "DuckDB preserves ALTER COLUMN TYPE errors for declared key members" $
            forM_
                [ ("CREATE TABLE t(a INT PRIMARY KEY,b INT);", "a", "BIGINT")
                , ("CREATE TABLE t(a INT,b INT,CONSTRAINT uk UNIQUE(a,b));", "b", "INT")
                ]
                \(declaration, column, targetType) -> do
                    let input =
                            [ declaration
                            , "ALTER TABLE t ALTER COLUMN " <> column <> " TYPE " <> targetType <> ";"
                            , "SELECT 42;"
                            ]
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the rejected key-column type change" (Set.member (StatementId 2) retained)
                    checkDuckDBError "UNIQUE or PRIMARY KEY constraint" (BSC.unlines input)
                    checkDuckDBError "UNIQUE or PRIMARY KEY constraint" (render retained)
        , testCase "DuckDB preserves DROP COLUMN errors for declared key members, even with CASCADE" $
            forM_
                [ ("a INT PRIMARY KEY,b INT,c INT", "a", "c", "PRIMARY KEY constraint")
                , ("a INT UNIQUE,b INT,c INT", "a", "b", "UNIQUE constraint")
                , ("a INT,b INT,c INT,CONSTRAINT pk PRIMARY KEY(a,b)", "b", "c", "primary key constraint")
                , ("a INT,b INT,c INT,CONSTRAINT uk UNIQUE(a,b)", "b", "c", "unique constraint")
                ]
                \(columns, member, unrelated, diagnostic) -> do
                    let declaration = "CREATE TABLE t(" <> columns <> ");"
                        input column =
                            [ declaration
                            , "ALTER TABLE t DROP COLUMN IF EXISTS " <> column <> " CASCADE;"
                            , "SELECT 42;"
                            ]
                        rejected = input member
                    (retained, render) <- nativeSlice DuckDB rejected
                    assertBool "retain the rejected key-column drop" (Set.member (StatementId 2) retained)
                    checkDuckDBError diagnostic (BSC.unlines rejected)
                    checkDuckDBError diagnostic (render retained)
                    checkNativeSlice DuckDB (input unrelated) "SELECT 42;\n" [1, 2] []
        , testCase "DuckDB preserves column ALTER errors on bound foreign-key child members" $
            forM_
                [ ("CREATE TABLE p(k INT PRIMARY KEY);", "CREATE TABLE c(x INT REFERENCES p(k),z INT);", "x")
                ,
                    ( "CREATE TABLE p(x INT,y INT,PRIMARY KEY(x,y));"
                    , "CREATE TABLE c(x INT,y INT,z INT,CONSTRAINT fk FOREIGN KEY(x,y) REFERENCES p(x,y));"
                    , "y"
                    )
                ]
                \(parent, child, member) ->
                    forM_
                        [ ("DROP COLUMN IF EXISTS " <> member <> " CASCADE", "DROP COLUMN z")
                        , ("ALTER COLUMN " <> member <> " TYPE INT", "ALTER COLUMN z TYPE BIGINT")
                        ]
                        \(blocked, allowed) -> do
                            let input statement = [parent, child, "ALTER TABLE c " <> statement <> ";", "SELECT 42;"]
                                rejected = input blocked
                            (retained, render) <- nativeSlice DuckDB rejected
                            assertBool "retain the rejected foreign-key alteration" (Set.member (StatementId 3) retained)
                            checkDuckDBError "FOREIGN KEY constraint" (BSC.unlines rejected)
                            checkDuckDBError "FOREIGN KEY constraint" (render retained)
                            checkNativeSlice DuckDB (input allowed) "SELECT 42;\n" [1, 2, 3] []
        , testCase "DuckDB retains a copied foreign-key child's release before parent schema replacement" $
            forM_
                [ ("k INT PRIMARY KEY,l INT", "DROP COLUMN l", "SELECT p.*,saved.x FROM p,saved;")
                ,
                    ( "k INT PRIMARY KEY,l INT"
                    , "ALTER COLUMN l TYPE BIGINT"
                    , "SELECT typeof(p.l),saved.x FROM p,saved;"
                    )
                , ("k INT PRIMARY KEY,l INT", "RENAME COLUMN l TO n", "SELECT p.n,saved.x FROM p,saved;")
                , ("k INT PRIMARY KEY,l INT", "RENAME TO q", "SELECT q.l,saved.x FROM q,saved;")
                , ("k INT PRIMARY KEY,l INT", "ALTER COLUMN l SET NOT NULL", "SELECT p.l,saved.x FROM p,saved;")
                ,
                    ( "k INT PRIMARY KEY,l INT NOT NULL"
                    , "ALTER COLUMN l DROP NOT NULL"
                    , "SELECT p.l,saved.x FROM p,saved;"
                    )
                ,
                    ( "k INT PRIMARY KEY,l INT"
                    , "ADD COLUMN n INT NOT NULL DEFAULT 9"
                    , "SELECT p.n,saved.x FROM p,saved;"
                    )
                , ("k INT PRIMARY KEY,l INT", "ADD UNIQUE(l)", "SELECT p.l,saved.x FROM p,saved;")
                , ("k INT UNIQUE,l INT", "ADD PRIMARY KEY(l)", "SELECT p.l,saved.x FROM p,saved;")
                ]
                \(parentColumns, operation, readSql) -> do
                    let input =
                            [ "CREATE TABLE p(" <> parentColumns <> ",j INT);"
                            , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                            , "INSERT INTO p VALUES(1,7,8);"
                            , "INSERT INTO c VALUES(1,11);"
                            , "CREATE TABLE saved AS SELECT x FROM c;"
                            , "DROP TABLE c;"
                            , "ALTER TABLE p " <> operation <> ";"
                            , readSql
                            ]
                    checkNativeSlice DuckDB input (BSC.unlines input) [] []
                    (retained, render) <- nativeSlice DuckDB input
                    let release = StatementId 6
                    assertBool "retain the child drop" (Set.member release retained)
                    checkDuckDBError "there are entries that depend on it" $
                        render (Set.delete release retained)
        , testCase "DuckDB retains parent schema replacement errors with a live external foreign key" $
            forM_
                [ ("PRIMARY KEY", "l INT", "DROP COLUMN l CASCADE")
                , ("PRIMARY KEY", "l INT", "ALTER COLUMN l TYPE BIGINT")
                , ("PRIMARY KEY", "l INT NOT NULL", "ALTER COLUMN l DROP NOT NULL")
                , ("PRIMARY KEY", "l INT", "ADD COLUMN n INT NOT NULL DEFAULT 9")
                , ("PRIMARY KEY", "l INT", "ADD UNIQUE(l)")
                , ("UNIQUE", "l INT", "ADD PRIMARY KEY(l)")
                , ("PRIMARY KEY", "l INT", "RENAME COLUMN l TO n")
                , ("PRIMARY KEY", "l INT", "RENAME TO q")
                ]
                \(keySql, column, operation) -> do
                    let setup =
                            [ "CREATE TABLE p(k INT " <> keySql <> "," <> column <> ",j INT);"
                            , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                            ]
                        alteration = "ALTER TABLE p " <> operation <> ";"
                        rejected = setup ++ [alteration, "SELECT 42;"]
                    (retained, render) <- nativeSlice DuckDB rejected
                    assertBool "retain the rejected parent change" (Set.member (StatementId 3) retained)
                    checkDuckDBError "there are entries that depend on it" (BSC.unlines rejected)
                    checkDuckDBError "there are entries that depend on it" (render retained)
                    checkNativeSlice
                        DuckDB
                        (setup ++ ["DROP TABLE c;", alteration, "SELECT 42;"])
                        "SELECT 42;\n"
                        [1, 2, 3, 4]
                        []
        , testCase "DuckDB ABORT restores the table and discards rolled-back writes" $ do
            forM_ ["ABORT;", "ABORT WORK;", "ROLLBACK;", "COMMIT;", "END;"] $ \command ->
                forM_ [[], ["BEGIN;", "COMMIT;"]] $ \prefix -> do
                    let input = prefix ++ [command, "SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB input
                    assertBool "retain rejected rollback without a transaction" $
                        Set.member (StatementId (length prefix + 1)) kept
                    checkDuckDBError "no transaction is active" (BSC.unlines input)
                    checkDuckDBError "no transaction is active" (replay kept)
            forM_ ["BEGIN;", "START TRANSACTION;"] $ \opener -> do
                let nested = ["BEGIN;", opener, "ABORT;", "SELECT 42;"]
                (kept, replay) <- nativeSlice DuckDB nested
                assertBool "retain rejected nested BEGIN" (Set.member (StatementId 2) kept)
                checkDuckDBError "cannot start a transaction within a transaction" (BSC.unlines nested)
                checkDuckDBError "cannot start a transaction within a transaction" (replay kept)
            forM_ ["ABORT;", "ABORT WORK;", "ABORT TRANSACTION;"] $ \abort -> do
                let input =
                        [ "CREATE TABLE abort(k INT);"
                        , "INSERT INTO abort VALUES(7);"
                        , "BEGIN;"
                        , "TRUNCATE abort;"
                        , abort
                        , "SELECT k FROM abort;"
                        ]
                checkNativeSlice DuckDB input (BSC.unlines input) [4] []
                (retained, render) <- nativeSlice DuckDB input
                assertBool "keep the rollback opener and alias" $
                    all (flip Set.member retained . StatementId) [3, 5]
                checkDuckDBError "no transaction is active" (render (Set.delete (StatementId 3) retained))
        , testCase "DuckDB START and START WORK share BEGIN boundaries and read-only checks" $ do
            let setup = ["CREATE TABLE start(k INT);", "INSERT INTO start VALUES(7);", "CREATE TABLE noise(x INT);"]
            forM_ ["START;", "START WORK;", "START READ WRITE;", "START WORK READ WRITE;"] $ \opener -> do
                let input = setup ++ [opener, "UPDATE start SET k=99;", "ABORT;", "SELECT k FROM start;"]
                checkNativeSlice DuckDB input "SELECT 7::INTEGER AS k;" [3, 5] []
                (kept, _) <- nativeSlice DuckDB input
                assertBool "keep the opener and rollback" $
                    all (flip Set.member kept . StatementId) [4, 6]
            let rejected =
                    [ "DELETE FROM start WHERE FALSE;"
                    , "CREATE VIEW v AS SELECT 1;"
                    , "CREATE SEQUENCE s;"
                    , "CREATE TYPE mood AS ENUM ('ok');"
                    , "DROP SCHEMA IF EXISTS absent;"
                    , "COMMENT ON TABLE start IS NULL;"
                    ]
            forM_ ["START READ ONLY;", "START WORK READ ONLY;"] $ \opener -> do
                forM_ rejected $ \command -> do
                    let input = setup ++ [opener, command, "SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError "transaction is launched in read-only mode" (BSC.unlines input)
                    checkDuckDBError "transaction is launched in read-only mode" (replay kept)
                checkNativeSlice
                    DuckDB
                    (setup ++ [opener, "CREATE TEMP TABLE unused(k INT);", "SELECT 42;"])
                    "SELECT 42;"
                    [3, 5]
                    []
            forM_ ["START;", "START WORK;"] $ \opener -> do
                let input = setup ++ ["BEGIN;", opener, "ABORT;", "SELECT 42;"]
                (kept, replay) <- nativeSlice DuckDB input
                checkDuckDBError "cannot start a transaction within a transaction" (BSC.unlines input)
                checkDuckDBError "cannot start a transaction within a transaction" (replay kept)
        , testCase "DuckDB read-only transactions preserve rejected permanent but not temporary writes" $ do
            let declarations =
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "INSERT INTO p VALUES(1);"
                    , "CREATE TEMP TABLE p(k INT PRIMARY KEY);"
                    , "INSERT INTO p VALUES(1);"
                    ]
                writes name =
                    [ "INSERT INTO " <> name <> " VALUES(1) ON CONFLICT DO NOTHING;"
                    , "UPDATE " <> name <> " SET k=2 WHERE FALSE;"
                    , "DELETE FROM " <> name <> " WHERE FALSE;"
                    , "TRUNCATE " <> name <> ";"
                    , "MERGE INTO " <> name <> " USING (VALUES (1)) s(k) USING(k) WHEN MATCHED AND FALSE THEN DELETE;"
                    , "ALTER TABLE " <> name <> " ADD COLUMN IF NOT EXISTS k INT;"
                    , "ALTER TABLE " <> name <> " RENAME TO moved;"
                    , "ALTER TABLE " <> name <> " RENAME COLUMN k TO moved;"
                    , "DROP TABLE IF EXISTS " <> name <> ";"
                    ]
            forM_ ["BEGIN READ ONLY;", "START TRANSACTION READ ONLY;"] $ \begin -> do
                forM_ (writes "memory.main.p" ++ ["CREATE TABLE IF NOT EXISTS p(k INT);"]) $ \cmd -> do
                    let input = declarations ++ [begin, cmd, "SELECT 42;"]
                    (kept, render) <- nativeSlice DuckDB input
                    assertBool "keep rejected permanent write" (Set.member (StatementId 6) kept)
                    checkDuckDBError "transaction is launched in read-only mode" (BSC.unlines input)
                    checkDuckDBError "transaction is launched in read-only mode" (render kept)
                forM_
                    ( writes "p"
                        ++ ["CREATE TEMP TABLE IF NOT EXISTS p(k INT);", "DROP TABLE IF EXISTS no_such_relation;"]
                    )
                    $ \cmd ->
                        checkNativeSlice DuckDB (declarations ++ [begin, cmd, "SELECT 42;"]) "SELECT 42;" [6] []
        , testCase "DuckDB read-only rejects known permanent view, sequence and index mutations" $ do
            let fixtures =
                    [
                        ( ["CREATE VIEW v AS SELECT 1;", "CREATE TEMP VIEW v AS SELECT 2;"]
                        , ["CREATE VIEW IF NOT EXISTS v AS SELECT 1;", "DROP VIEW IF EXISTS memory.main.v;"]
                        ,
                            [ "CREATE TEMP VIEW IF NOT EXISTS v AS SELECT 1;"
                            , "DROP VIEW IF EXISTS v;"
                            , "DROP VIEW IF EXISTS missing;"
                            ]
                        )
                    ,
                        ( ["CREATE SEQUENCE s;", "CREATE TEMP SEQUENCE s;"]
                        ,
                            [ "CREATE SEQUENCE IF NOT EXISTS s;"
                            , "DROP SEQUENCE IF EXISTS memory.main.s;"
                            , "SELECT nextval('memory.main.s');"
                            ]
                        ,
                            [ "CREATE TEMP SEQUENCE IF NOT EXISTS s;"
                            , "DROP SEQUENCE IF EXISTS s;"
                            , "DROP SEQUENCE IF EXISTS missing;"
                            ]
                        )
                    ,
                        (
                            [ "CREATE TABLE t(k INT);"
                            , "CREATE TEMP TABLE t(k INT);"
                            , "CREATE INDEX ix ON memory.main.t(k);"
                            , "CREATE INDEX ix ON t(k);"
                            ]
                        , ["CREATE INDEX new_ix ON memory.main.t(k);", "DROP INDEX IF EXISTS memory.main.ix;"]
                        , ["CREATE INDEX new_ix ON t(k);", "DROP INDEX IF EXISTS ix;", "DROP INDEX IF EXISTS missing;"]
                        )
                    ]
            forM_ fixtures $ \(setup, rejected, allowed) -> do
                let input command = setup ++ ["BEGIN READ ONLY;", command, "SELECT 42;"]
                forM_ rejected $ \cmd -> do
                    let stmts = input cmd
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError "transaction is launched in read-only mode" (BSC.unlines stmts)
                    checkDuckDBError "transaction is launched in read-only mode" (replay kept)
                forM_ allowed $ \cmd -> checkNativeSlice DuckDB (input cmd) "SELECT 42;" [length setup + 2] []
        , testCase
            "DuckDB read-only preserves schema and bound type errors without fencing temporary catalogs"
            $ do
                let setup = ["CREATE TYPE mood AS ENUM ('a');", "CREATE TEMP TYPE mood AS ENUM ('b');"]
                    denied =
                        [ "CREATE SCHEMA IF NOT EXISTS memory.main;"
                        , "CREATE SCHEMA fresh;"
                        , "DROP SCHEMA IF EXISTS absent;"
                        , "DROP SCHEMA IF EXISTS memory.absent;"
                        , "CREATE TYPE IF NOT EXISTS mood AS ENUM ('x');"
                        , "DROP TYPE IF EXISTS memory.main.mood;"
                        ]
                    allowed =
                        [ "CREATE SCHEMA IF NOT EXISTS temp.main;"
                        , "DROP SCHEMA IF EXISTS temp.absent;"
                        , "CREATE TEMP TYPE IF NOT EXISTS mood AS ENUM ('x');"
                        , "DROP TYPE IF EXISTS mood;"
                        , "DROP TYPE IF EXISTS temp.main.mood;"
                        , "DROP TYPE IF EXISTS memory.main.absent;"
                        ]
                    input command = setup ++ ["BEGIN READ ONLY;", command, "SELECT 42;"]
                forM_ denied $ \cmd -> do
                    let stmts = input cmd
                    (retained, replay) <- nativeSlice DuckDB stmts
                    assertBool "retain rejected DDL" (Set.member (StatementId 4) retained)
                    checkDuckDBError "transaction is launched in read-only mode" (BSC.unlines stmts)
                    checkDuckDBError "transaction is launched in read-only mode" (replay retained)
                forM_ allowed $ \cmd -> checkNativeSlice DuckDB (input cmd) "SELECT 42;" [4] []
        , testCase "DuckDB comments distinguish read-only permanent targets from writable temporary ones" $ do
            let setup =
                    [ "CREATE TABLE t(k INT);"
                    , "CREATE TEMP TABLE t(k INT);"
                    , "CREATE VIEW v AS SELECT 1 AS k;"
                    , "CREATE TEMP VIEW v AS SELECT 2 AS k;"
                    , "CREATE TYPE mood AS ENUM ('a');"
                    , "CREATE TEMP TYPE mood AS ENUM ('b');"
                    ]
                targets = ["TABLE ", "VIEW ", "COLUMN ", "TYPE "]
                names = ["t", "v", "t.k", "mood"]
                input pre target = setup ++ pre ++ ["COMMENT ON " <> target <> " IS NULL;", "SELECT 42;"]
            forM_ (zip targets names) $ \(kind, name) -> do
                let denied = input ["BEGIN READ ONLY;"] (kind <> "memory.main." <> name)
                (kept, replay) <- nativeSlice DuckDB denied
                checkDuckDBError "transaction is launched in read-only mode" (BSC.unlines denied)
                checkDuckDBError "transaction is launched in read-only mode" (replay kept)
                checkNativeSlice DuckDB (input ["BEGIN READ ONLY;"] (kind <> name)) "SELECT 42;" [8] []
                checkNativeSlice
                    DuckDB
                    (input ["BEGIN READ ONLY;", "ABORT;"] (kind <> "memory.main." <> name))
                    "SELECT 42;"
                    [9]
                    []
            forM_ ["main", "temp.main", "missing"] $ \name -> do
                let stmts = input [] ("SCHEMA " <> name)
                (kept, replay) <- nativeSlice DuckDB stmts
                checkDuckDBError "Adding comments to schemas is not implemented" (BSC.unlines stmts)
                checkDuckDBError "Adding comments to schemas is not implemented" (replay kept)
        , testCase "DuckDB keeps nonempty restricted and internal schema drop errors" $ do
            let schema = "CREATE SCHEMA z;"
                members =
                    [ "CREATE TABLE z.t(k INT);"
                    , "CREATE VIEW z.v AS SELECT 1;"
                    , "CREATE SEQUENCE z.s;"
                    , "CREATE TYPE z.m AS ENUM ('a');"
                    ]
                checkError diagnostic statements = do
                    let stmts = statements ++ ["SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            forM_ members $ \member -> do
                forM_ ["DROP SCHEMA z;", "DROP SCHEMA IF EXISTS memory.z RESTRICT;"] $ \dropStmt ->
                    checkError "there are entries that depend on it" [schema, member, dropStmt]
                checkNativeSlice
                    DuckDB
                    [schema, member, "DROP SCHEMA z CASCADE;", "SELECT 42;"]
                    "SELECT 42;"
                    [1, 2, 3]
                    []
            forM_ ["main", "memory.main", "temp.main", "system.main"] $ \name ->
                checkError "it is an internal system entry" ["DROP SCHEMA IF EXISTS " <> name <> " CASCADE;"]
            checkNativeSlice DuckDB ["DROP SCHEMA IF EXISTS missing.main;", "SELECT 42;"] "SELECT 42;" [1] []
        , testCase "DuckDB replay preserves cross-namespace foreign-key binding errors before CREATE skips" $ do
            let diagnostic = "Creating foreign keys across different schemas or catalogs is not supported"
                setup =
                    [ "CREATE SCHEMA z;"
                    , "CREATE TABLE z.p(k INT PRIMARY KEY);"
                    , "CREATE TABLE main.p(k INT PRIMARY KEY);"
                    , "CREATE TEMP TABLE p(k INT PRIMARY KEY);"
                    ]
                checkError statements = do
                    let stmts = setup ++ statements ++ ["SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            forM_
                [ ["CREATE TABLE z.c(k INT REFERENCES main.p(k));"]
                , ["CREATE TABLE z.c(k INT, FOREIGN KEY(k) REFERENCES memory.main.p(k));"]
                , ["CREATE TABLE main.c(k INT REFERENCES temp.p(k));"]
                , ["CREATE TEMP TABLE c(k INT REFERENCES memory.z.p(k));"]
                , ["CREATE TABLE z.c(k INT);", "CREATE TABLE IF NOT EXISTS z.c(k INT REFERENCES main.p(k));"]
                , ["CREATE TABLE z.c(k INT);", "CREATE OR REPLACE TABLE z.c(k INT REFERENCES main.p(k));"]
                ]
                checkError
            forM_ ["p", "z.p", "memory.p", "memory.z.p"] $ \parent -> do
                let stmts =
                        setup
                            ++ [ "INSERT INTO z.p VALUES(42);"
                               , "CREATE TABLE z.c(k INT REFERENCES " <> parent <> "(k));"
                               , "INSERT INTO z.c VALUES(42);"
                               , "SELECT k AS answer FROM z.c;"
                               ]
                checkNativeSlice DuckDB stmts "SELECT 42 AS answer;" [3, 4] []
                (kept, replay) <- nativeSlice DuckDB stmts
                checkDuckDBError "does not exist in the referenced table" (replay (Set.delete (StatementId 5) kept))
        , testCase "DuckDB replay keeps native rejections for missing or wrong foreign-key parent keys" $ do
            let checkError setup ddl = do
                    let stmts = setup ++ [ddl, "SELECT 42;"]
                        detail = "Failed to create foreign key"
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError detail (BSC.unlines stmts)
                    checkDuckDBError detail (replay kept)
                firstKey = "CREATE TABLE p(a INT,b INT,PRIMARY KEY(a,b));"
                reversedKey = "CREATE TABLE c(a INT,b INT,FOREIGN KEY(a,b) REFERENCES p(b,a));"
            checkError
                ["CREATE TABLE p(k INT);", "CREATE UNIQUE INDEX ix ON p(k);"]
                "CREATE TABLE c(k INT REFERENCES p(k));"
            checkError
                ["CREATE TABLE p(k INT UNIQUE);", "CREATE TABLE c(k INT);"]
                "CREATE TABLE IF NOT EXISTS c(k INT REFERENCES p);"
            checkError [firstKey] reversedKey
            checkError [firstKey] "CREATE TABLE c(k INT REFERENCES p);"
            forM_
                [ ["CREATE TABLE p(k INT UNIQUE);", "CREATE TABLE c(k INT REFERENCES p(k));"]
                ,
                    [ "CREATE TABLE p(k INT);"
                    , "ALTER TABLE p ADD PRIMARY KEY(k);"
                    , "CREATE TABLE c(k INT REFERENCES p);"
                    ]
                , ["CREATE TABLE p(a INT,b INT,PRIMARY KEY(a,b),UNIQUE(b,a));", reversedKey]
                , ["CREATE TABLE p(a INT PRIMARY KEY,b INT REFERENCES p(a));"]
                ]
                $ \setup ->
                    checkNativeSlice DuckDB (setup ++ ["SELECT 42;"]) "SELECT 42;" [1, length setup] []
        , testCase "DuckDB replay keeps rejected references to live views and known dropped parent slots" $ do
            let view = "CREATE VIEW memory.main.p AS SELECT 9 AS k;"
                parent = "CREATE TABLE memory.main.p(k INT PRIMARY KEY);"
                dropTable = "DROP TABLE memory.main.p;"
                dropView = "DROP VIEW memory.main.p;"
                child = "CREATE TABLE c(k INT REFERENCES p(k));"
                checkError prefix ddl errorText = do
                    let stmts = prefix ++ [ddl, "SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError errorText (BSC.unlines stmts)
                    checkDuckDBError errorText (replay kept)
            checkError [view] child "cannot reference a VIEW with a FOREIGN KEY"
            checkError
                [view, "CREATE TABLE c(k INT);"]
                "CREATE TABLE IF NOT EXISTS c(k INT REFERENCES p(k));"
                "cannot reference a VIEW with a FOREIGN KEY"
            checkError [parent, dropTable] child "Table with name p does not exist"
            checkError [view, dropView] child "Table with name p does not exist"
            checkError [parent, dropTable, "SELECT 1 WHERE false;"] child "Table with name p does not exist"
            checkError
                [parent, "CREATE TABLE c(k INT);", "BEGIN;", dropTable, "SELECT 1 WHERE false;", "COMMIT;"]
                "CREATE TABLE IF NOT EXISTS c(k INT REFERENCES p(k));"
                "Table with name p does not exist"
            forM_
                [ [view, dropView, parent, child]
                , [parent, "BEGIN;", dropTable, "ABORT;", child]
                , [parent, "CREATE TEMP VIEW p AS SELECT 4 AS k;", child]
                , [parent, dropTable, "CREATE TABLE p(k INT PRIMARY KEY,j INT REFERENCES p(k));"]
                ]
                $ \setup ->
                    checkNativeSlice DuckDB (setup ++ ["SELECT 42;"]) "SELECT 42;" [length setup] []
        , testCase "DuckDB replay retains table and view collision errors without blocking legal replacements" $ do
            let table = "CREATE TABLE t(k INT);"
                view = "CREATE VIEW t AS SELECT 9 AS k;"
                checkError prefix ddl diagnostic = do
                    let stmts = prefix ++ [ddl, "SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            forM_ [table, view] $ \existing -> do
                checkError [existing] table "already exists"
                checkError [existing] view "already exists"
            checkError [table] "CREATE OR REPLACE VIEW t AS SELECT 9 AS k;" "trying to replace with type View"
            checkError [view] "CREATE OR REPLACE TABLE t AS SELECT 4 AS k;" "trying to replace with type Table"
            checkError [table, "BEGIN;", "DROP TABLE t;", "ABORT;"] view "already exists"
            checkNativeSlice
                DuckDB
                [view, "CREATE TABLE IF NOT EXISTS t(k INT);", "SELECT k AS answer FROM t;"]
                "SELECT 9 AS answer;"
                []
                []
            checkNativeSlice
                DuckDB
                [view, "CREATE OR REPLACE VIEW t AS SELECT 4 AS k;", "SELECT k AS answer FROM t;"]
                "SELECT 4 AS answer;"
                []
                []
            checkNativeSlice
                DuckDB
                [ "CREATE TEMP VIEW t AS SELECT 9 AS k;"
                , "CREATE TABLE memory.main.t AS SELECT 4 AS k;"
                , "SELECT k AS answer FROM memory.main.t;"
                ]
                "SELECT 4 AS answer;"
                [1]
                []
        , testCase "DuckDB replay retains index collisions even when OR REPLACE names a different owner" $ do
            let tables =
                    [ "CREATE SCHEMA z;"
                    , "CREATE TABLE u(k INT);"
                    , "CREATE TABLE v(k INT);"
                    , "CREATE TABLE z.v(k INT);"
                    , "CREATE TEMP TABLE v(k INT);"
                    , "CREATE INDEX ix ON memory.main.u(k);"
                    ]
                checkError prefix ddl = do
                    let stmts = prefix ++ [ddl, "SELECT 42;"]
                        detail = "Index with name \"ix\" already exists"
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError detail (BSC.unlines stmts)
                    checkDuckDBError detail (replay kept)
            forM_ ["CREATE UNIQUE INDEX ix", "CREATE OR REPLACE INDEX ix"] $ \prefix -> do
                checkError tables (prefix <> " ON memory.main.u(k);")
                checkError tables (prefix <> " ON memory.main.v(k);")
                checkError
                    (tables ++ ["BEGIN;", "DROP INDEX memory.main.ix;", "ABORT;"])
                    (prefix <> " ON memory.main.v(k);")
                forM_ [" ON z.v(k);", " ON temp.main.v(k);"] $ \target ->
                    checkNativeSlice DuckDB (tables ++ [prefix <> target, "SELECT 42;"]) "SELECT 42;" [7] []
                checkNativeSlice
                    DuckDB
                    (tables ++ ["DROP INDEX memory.main.ix;", prefix <> " ON memory.main.v(k);", "SELECT 42;"])
                    "SELECT 42;"
                    [8]
                    []
        , testCase "DuckDB replay preserves type name collisions without fencing legal skips and replacements" $ do
            let old = "CREATE TYPE m AS ENUM('a');"
                new = "CREATE TYPE memory.main.m AS ENUM('b');"
                temp = "CREATE TEMP TYPE m AS ENUM('t');"
                checkError prefix ddl = do
                    let stmts = prefix ++ [ddl, "SELECT 42;"]
                        diagnostic = "Type with name \"m\" already exists"
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            checkError [old] new
            checkError [old] "CREATE TYPE m AS INTEGER;"
            checkError [old, "BEGIN;", "DROP TYPE m;", "ABORT;"] new
            checkError [temp] "CREATE TEMP TYPE temp.main.m AS ENUM('b');"
            forM_
                [ ("CREATE TYPE IF NOT EXISTS m AS ENUM('b');", "a")
                , ("CREATE OR REPLACE TYPE m AS ENUM('b');", "b")
                ]
                $ \(ddl, value) ->
                    checkNativeSlice
                        DuckDB
                        [old, ddl, "SELECT CAST(CAST('" <> value <> "' AS m) AS VARCHAR) AS answer;"]
                        ("SELECT '" <> value <> "' AS answer;")
                        []
                        []
            checkNativeSlice
                DuckDB
                [ temp
                , new
                , "SELECT CAST(CAST('t' AS m) AS VARCHAR) AS temp_value, CAST(CAST('b' AS memory.main.m) AS VARCHAR) AS permanent_value;"
                ]
                "SELECT 't' AS temp_value, 'b' AS permanent_value;"
                []
                []
        , testCase
            "DuckDB replay retains sequence collisions while allowing legal skips and replacements"
            $ do
                let old = "CREATE SEQUENCE s START 10;"
                    new = "CREATE SEQUENCE memory.main.s START 20;"
                    temp = "CREATE TEMP SEQUENCE s START 30;"
                    checkError prefix ddl = do
                        let stmts = prefix ++ [ddl, "SELECT 42;"]
                            diagnostic = "Sequence with name \"s\" already exists"
                        (kept, replay) <- nativeSlice DuckDB stmts
                        checkDuckDBError diagnostic (BSC.unlines stmts)
                        checkDuckDBError diagnostic (replay kept)
                checkError [old] new
                checkError [old, "BEGIN;", "DROP SEQUENCE s;", "ABORT;"] new
                checkError [temp] "CREATE TEMP SEQUENCE temp.main.s START 20;"
                forM_
                    [ ("CREATE SEQUENCE IF NOT EXISTS s START 20;", "10", [2])
                    , ("CREATE OR REPLACE SEQUENCE s START 20;", "20", [])
                    ]
                    $ \(ddl, value, pruned) ->
                        checkNativeSlice
                            DuckDB
                            [old, ddl, "SELECT nextval('s') AS n;"]
                            ("SELECT " <> value <> "::BIGINT AS n;")
                            pruned
                            []
                checkNativeSlice
                    DuckDB
                    [temp, new, "SELECT nextval('s') AS temp_value, nextval('memory.main.s') AS permanent_value;"]
                    "SELECT 30::BIGINT AS temp_value, 20::BIGINT AS permanent_value;"
                    []
                    []
        , testCase "DuckDB replay retains schema collisions and rejected restrictive replacements" $ do
            let old = "CREATE SCHEMA z;"
                qualified = "CREATE SCHEMA memory.z;"
                replace = "CREATE OR REPLACE SCHEMA memory.z;"
                checkError prefix ddl diagnostic = do
                    let stmts = prefix ++ [ddl, "SELECT 42;"]
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            checkError [old] qualified "Schema with name \"z\" already exists"
            checkError
                [old, "BEGIN;", "DROP SCHEMA z;", "ABORT;"]
                qualified
                "Schema with name \"z\" already exists"
            checkError [] "CREATE SCHEMA temp.main;" "Schema with name \"main\" already exists"
            checkError [] "CREATE OR REPLACE SCHEMA memory.main;" "because it is an internal system entry"
            forM_
                [ "CREATE TABLE z.t(k INT);"
                , "CREATE VIEW z.v AS SELECT 1;"
                , "CREATE TYPE z.m AS ENUM('a');"
                , "CREATE SEQUENCE z.s;"
                ]
                $ \member -> checkError [old, member] replace "because there are entries that depend on it"
            checkNativeSlice
                DuckDB
                [ old
                , "CREATE TABLE z.t(k INT);"
                , "INSERT INTO z.t VALUES (7);"
                , "CREATE SCHEMA IF NOT EXISTS memory.z;"
                , "SELECT k FROM z.t;"
                ]
                "SELECT 7 AS k;"
                [4]
                []
            checkNativeSlice
                DuckDB
                [ old
                , "CREATE TABLE z.t(k INT);"
                , "DROP TABLE z.t;"
                , replace
                , "CREATE TABLE z.t(k INT);"
                , "INSERT INTO z.t VALUES (9);"
                , "SELECT k FROM z.t;"
                ]
                "SELECT 9 AS k;"
                [4]
                []
        , testCase "DuckDB replay retains restrictive removal errors of a definitely bound type" $ do
            let old = "CREATE TYPE m AS ENUM('a');"
                column = "CREATE TABLE t(k m);"
                checkError prefix ddl = do
                    let stmts = old : prefix ++ [ddl, "SELECT 42;"]
                        diagnostic = "Cannot drop entry \"m\" because there are entries that depend on it"
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            forM_
                ["DROP TYPE IF EXISTS memory.main.m RESTRICT;", "CREATE OR REPLACE TYPE m AS ENUM('b');"]
                $ \mutation -> do
                    checkError [column] mutation
                    checkError ["CREATE TABLE t(k STRUCT(v m[]));"] mutation
                    checkError ["CREATE TYPE n AS m;"] mutation
                    checkError [column, "BEGIN;", "DROP TABLE t;", "ABORT;"] mutation
                    checkNativeSlice
                        DuckDB
                        [ old
                        , "CREATE TABLE t(k m, x INT);"
                        , "ALTER TABLE t RENAME COLUMN x TO y;"
                        , mutation
                        , "SELECT 42 AS k;"
                        ]
                        "SELECT 42 AS k;"
                        [4]
                        []
            checkNativeSlice
                DuckDB
                [ old
                , "CREATE TABLE t AS SELECT 'a'::m AS k;"
                , "CREATE OR REPLACE TYPE m AS ENUM('b');"
                , "SELECT CAST(t.k AS VARCHAR) AS copied, CAST('b'::m AS VARCHAR) AS current_value FROM t;"
                ]
                "SELECT 'a' AS copied, 'b' AS current_value;"
                []
                []
            checkNativeSlice
                DuckDB
                [old, column, "DROP TYPE m CASCADE;", "SELECT 42 AS k;"]
                "SELECT 42 AS k;"
                [3]
                []
        , testCase
            "DuckDB replay retains errors from dropping an explicitly released object again"
            $ do
                let matrix =
                        [ (["CREATE TYPE z AS ENUM('a');"], "TYPE", "memory.main.z", "Type")
                        , (["CREATE TEMP TYPE z AS ENUM('a');"], "TYPE", "temp.main.z", "Type")
                        , (["CREATE SEQUENCE z;"], "SEQUENCE", "memory.main.z", "Sequence")
                        , (["CREATE TEMP SEQUENCE z;"], "SEQUENCE", "temp.main.z", "Sequence")
                        , (["CREATE TABLE t(k INT);", "CREATE INDEX z ON t(k);"], "INDEX", "memory.main.z", "Index")
                        , (["CREATE TEMP TABLE t(k INT);", "CREATE INDEX z ON t(k);"], "INDEX", "temp.main.z", "Index")
                        , (["CREATE SCHEMA z;"], "SCHEMA", "memory.z", "Schema")
                        ]
                forM_ matrix $ \(setup, kind, slot, capitalized) -> do
                    let dropIt = "DROP " <> kind <> " " <> slot <> ";"
                        diagnostic = capitalized <> " with name z does not exist"
                        checkError release = do
                            let stmts = setup ++ release ++ [dropIt, "SELECT 42 AS k;"]
                            (kept, replay) <- nativeSlice DuckDB stmts
                            checkDuckDBError diagnostic (BSC.unlines stmts)
                            checkDuckDBError diagnostic (replay kept)
                    checkError [dropIt]
                    checkError [dropIt, "SELECT 1 WHERE false;"]
                    checkError ["BEGIN;", dropIt, "SELECT 1 WHERE false;", "COMMIT;", "SELECT 2 WHERE false;"]
                    checkNativeSlice
                        DuckDB
                        (setup ++ [dropIt, "DROP " <> kind <> " IF EXISTS " <> slot <> ";", "SELECT 42 AS k;"])
                        "SELECT 42 AS k;"
                        [length setup + 2]
                        []
        , testCase "DuckDB replay retains exact table and view re-drop errors across reads and commit" $ do
            let matrix =
                    [ (["CREATE TABLE t(k INT);"], "TABLE", "memory.main.t")
                    , (["CREATE VIEW t AS SELECT 1 AS k;"], "VIEW", "memory.main.t")
                    , (["CREATE TEMP TABLE t(k INT);"], "TABLE", "temp.main.t")
                    , (["CREATE TEMP VIEW t AS SELECT 1 AS k;"], "VIEW", "temp.main.t")
                    , (["CREATE SCHEMA z;", "CREATE TABLE z.t(k INT);"], "TABLE", "memory.z.t")
                    ]
            forM_ matrix $ \(setup, kind, slot) -> do
                let dropIt = "DROP " <> kind <> " " <> slot <> ";"
                    checkError release = do
                        let stmts = setup ++ release ++ [dropIt, "SELECT 42 AS k;"]
                        (kept, replay) <- nativeSlice DuckDB stmts
                        checkDuckDBError "does not exist" (BSC.unlines stmts)
                        checkDuckDBError "does not exist" (replay kept)
                checkError [dropIt, "SELECT 1 WHERE false;"]
                checkError ["BEGIN;", dropIt, "COMMIT;", "SELECT 2 WHERE false;"]
                checkNativeSlice
                    DuckDB
                    (setup ++ ["BEGIN;", dropIt, "ABORT;", dropIt, "SELECT 42 AS k;"])
                    "SELECT 42 AS k;"
                    [length setup + 4]
                    []
        , testCase "DuckDB replay preserves a rejected ALTER on an explicitly released table" $ do
            let old = "CREATE TABLE t(k INT);"
                dropIt = "DROP TABLE memory.main.t;"
                checkError intervening action = do
                    let stmts = old : intervening ++ [action, "SELECT 42 AS k;"]
                        diagnostic = "Table with name t does not exist"
                    (kept, replay) <- nativeSlice DuckDB stmts
                    checkDuckDBError diagnostic (BSC.unlines stmts)
                    checkDuckDBError diagnostic (replay kept)
            forM_
                [ "ALTER TABLE memory.main.t ADD COLUMN x INT;"
                , "ALTER TABLE memory.main.t ADD COLUMN IF NOT EXISTS x INT;"
                , "ALTER TABLE memory.main.t DROP COLUMN IF EXISTS x;"
                ]
                $ \action -> do
                    checkError [dropIt, "SELECT 1 WHERE false;"] action
                    checkError ["BEGIN;", dropIt, "COMMIT;"] action
            checkNativeSlice
                DuckDB
                [old, dropIt, "ALTER TABLE IF EXISTS memory.main.t ADD COLUMN x INT;", "SELECT 42 AS k;"]
                "SELECT 42 AS k;"
                [3]
                []
            checkNativeSlice
                DuckDB
                [ old
                , "INSERT INTO t VALUES (1);"
                , "BEGIN;"
                , dropIt
                , "ROLLBACK;"
                , "ALTER TABLE memory.main.t ADD COLUMN x INT DEFAULT 7;"
                , "SELECT k,x FROM t;"
                ]
                "SELECT 1 AS k, 7 AS x;"
                []
                []
        , testCase "DuckDB replay retains COMMENT ON errors for an exact released target" $ do
            let matrix =
                    [ ("CREATE TABLE t(k INT);", "DROP TABLE memory.main.t;", "COMMENT ON TABLE memory.main.t IS 'x';")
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
                let checkError release = do
                        let stmts = setup : release ++ [target, "SELECT 42 AS k;"]
                        (kept, replay) <- nativeSlice DuckDB stmts
                        checkDuckDBError "with name t does not exist" (BSC.unlines stmts)
                        checkDuckDBError "with name t does not exist" (replay kept)
                checkError [dropIt, "SELECT 1 WHERE false;"]
                checkError ["BEGIN;", dropIt, "COMMIT;"]
                checkNativeSlice
                    DuckDB
                    [setup, "BEGIN;", dropIt, "ABORT;", target, "SELECT 42 AS k;"]
                    "SELECT 42 AS k;"
                    []
                    []
        , testCase "DuckDB replay preserves rejected CREATE INDEX name and USING placement" $ do
            let table = "CREATE TABLE t(k INT);"
            forM_ ["CREATE INDEX ", "CREATE UNIQUE INDEX ", "CREATE OR REPLACE INDEX "] $ \header ->
                forM_
                    [ "main.i ON t(k);"
                    , "memory.main.i ON memory.main.t(k);"
                    , "i USING ART ON memory.main.t(k);"
                    , "i ON memory.main.t(k) USING ART;"
                    ]
                    $ \suffix -> do
                        let input = [table, header <> suffix, "SELECT 42 AS k;"]
                        (kept, replay) <- nativeSlice DuckDB input
                        checkDuckDBError "syntax error" (BSC.unlines input)
                        checkDuckDBError "syntax error" (replay kept)
            let valid =
                    [ table
                    , "CREATE UNIQUE INDEX \"main.i\" ON memory.main.t USING ART(k);"
                    , "INSERT INTO t VALUES (5),(5) ON CONFLICT DO NOTHING;"
                    , "SELECT k FROM t;"
                    ]
            checkNativeSlice DuckDB valid "SELECT 5 AS k;" [] []
            (kept, replay) <- nativeSlice DuckDB valid
            assertBool "valid quoted index is required" (Set.member (StatementId 2) kept)
            checkDuckDBError "no UNIQUE/PRIMARY KEY constraints" (replay (Set.delete (StatementId 2) kept))
        , testCase "DuckDB replay preserves CREATE INDEX errors after releasing an exact owner" $ do
            let terminal = "SELECT 42 AS k;"
            forM_ [("", "memory.main."), ("TEMP ", "temp.main.")] $ \(prefix, scope) -> do
                let target = scope <> "t"
                    create = "CREATE " <> prefix <> "TABLE t(k INT);"
                    dropTable = "DROP TABLE " <> target <> ";"
                    view = "CREATE " <> prefix <> "VIEW t AS SELECT 1 AS k;"
                forM_ ["CREATE INDEX i", "CREATE UNIQUE INDEX i", "CREATE OR REPLACE INDEX i"] $ \header -> do
                    let index = header <> " ON " <> target <> " USING ART(k);"
                        checkError first release = do
                            let input = first : release ++ [index, terminal]
                            (kept, replay) <- nativeSlice DuckDB input
                            checkDuckDBError "with name t does not exist" (BSC.unlines input)
                            checkDuckDBError "with name t does not exist" (replay kept)
                    checkError create [dropTable, "SELECT 1 WHERE false;"]
                    checkError create ["BEGIN;", dropTable, "COMMIT;"]
                    checkError view ["DROP VIEW " <> target <> ";"]
                    checkNativeSlice
                        DuckDB
                        [create, "BEGIN;", dropTable, "ROLLBACK;", index, terminal]
                        terminal
                        [5]
                        []
                    checkNativeSlice DuckDB [create, dropTable, create, index, terminal] terminal [4] []
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t(k INT);"
                , "CREATE TEMP TABLE t(k INT);"
                , "DROP TABLE memory.main.t;"
                , "CREATE INDEX i ON t(k);"
                , terminal
                ]
                terminal
                [4]
                []
        , testCase "DuckDB replay keeps required renames of released tables without fencing IF EXISTS" $ do
            let terminal = "SELECT 42 AS k;"
            forM_ [("", "memory.main."), ("TEMP ", "temp.main.")] $ \(prefix, scope) -> do
                let target = scope <> "t"
                    table = "CREATE " <> prefix <> "TABLE t(k INT);"
                    dropTable = "DROP TABLE " <> target <> ";"
                    rename condition action = "ALTER TABLE " <> condition <> target <> " " <> action
                    cases =
                        [ ("RENAME TO moved;", "SELECT k FROM " <> scope <> "moved;")
                        , ("RENAME COLUMN k TO moved;", "SELECT moved AS k FROM " <> target <> ";")
                        ]
                forM_ cases $ \(action, readRenamed) -> do
                    forM_ [[dropTable, "SELECT 1 WHERE false;"], ["BEGIN;", dropTable, "COMMIT;"]] $ \release -> do
                        let input = table : release ++ [rename "" action, terminal]
                        (kept, replay) <- nativeSlice DuckDB input
                        checkDuckDBError "with name t does not exist" (BSC.unlines input)
                        checkDuckDBError "with name t does not exist" (replay kept)
                        checkNativeSlice
                            DuckDB
                            (table : release ++ [rename "IF EXISTS " action, terminal])
                            terminal
                            [length release + 2]
                            []
                    checkNativeSlice
                        DuckDB
                        [ table
                        , "INSERT INTO " <> target <> " VALUES(7);"
                        , "BEGIN;"
                        , dropTable
                        , "ROLLBACK;"
                        , rename "IF EXISTS " action
                        , readRenamed
                        ]
                        "SELECT 7 AS k;"
                        []
                        []
        , testCase "DuckDB replay restores a table without nesting two independently selected transactions" $ do
            let setup =
                    [ "CREATE TABLE p(k INT,l INT);"
                    , "INSERT INTO p VALUES(1,7),(2,8);"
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
                    ]
                terminal = "SELECT p.l,(SELECT COUNT(*) FROM q) FROM p ORDER BY k;"
            forM_ ["DROP TABLE p;", "ALTER TABLE p RENAME TO pp;", "UPDATE p SET l=9;", "TRUNCATE p;"] $ \change -> do
                let input = setup ++ [change, "ROLLBACK;", "BEGIN;", "COMMIT;", terminal]
                checkNativeSlice DuckDB input (BSC.unlines input) [10, 13, 15, 16] []
                (kept, replay) <- nativeSlice DuckDB input
                assertBool "keep the paired closes" $
                    all (flip Set.member kept . StatementId) [8, 11, 14]
                checkDuckDBError "cannot start a transaction within a transaction" $
                    replay (Set.delete (StatementId 8) kept)
        , testCase "DuckDB replay keeps the close before a selected unfinished transaction" $ do
            let setup =
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "INSERT INTO p VALUES(1);"
                    , "CREATE TABLE p_child(k INT REFERENCES p(k));"
                    , "CREATE TABLE q(k INT PRIMARY KEY);"
                    , "INSERT INTO q VALUES(2);"
                    , "CREATE TABLE q_child(k INT REFERENCES q(k));"
                    , "BEGIN;"
                    , "TRUNCATE p;"
                    ]
                middle = ["BEGIN;", "CREATE TABLE unused(x INT);", "ROLLBACK;"]
                terminal = "SELECT (SELECT COUNT(*) FROM p), (SELECT COUNT(*) FROM q);"
            forM_ ["COMMIT;", "END;"] $ \close ->
                forM_ ["BEGIN;", "START TRANSACTION;"] $ \opener -> do
                    let input = setup ++ [close] ++ middle ++ [opener, "TRUNCATE q;", terminal]
                    checkNativeSlice DuckDB input (BSC.unlines input) [2, 5, 11] []
                    (kept, replay) <- nativeSlice DuckDB input
                    assertBool "both independently selected BEGINs retain their preceding closes" $
                        all (flip Set.member kept . StatementId) [7, 9, 10, 12, 13]
                    checkDuckDBError "cannot start a transaction within a transaction" $
                        replay (Set.delete (StatementId 9) kept)
        , testCase "DuckDB autocommit parent DELETE and MERGE keep a committed child release" $ do
            let setup =
                    [ "CREATE TABLE p(k INT PRIMARY KEY);"
                    , "INSERT INTO p VALUES(7);"
                    , "CREATE TABLE p_child(k INT REFERENCES p(k));"
                    , "CREATE TABLE q(k INT PRIMARY KEY);"
                    , "CREATE TABLE q_child(k INT REFERENCES q(k));"
                    , "INSERT INTO q VALUES(9);"
                    , "INSERT INTO q_child VALUES(9);"
                    , "CREATE TABLE saved AS SELECT k FROM q_child;"
                    , "BEGIN;"
                    , "TRUNCATE p;"
                    ]
                terminal = "SELECT (SELECT COUNT(*) FROM p), (SELECT COUNT(*) FROM q), saved.k FROM saved;"
            forM_ ["COMMIT;", "END;"] $ \close ->
                forM_ ["DELETE FROM q_child;", "UPDATE q_child SET k=NULL;", "TRUNCATE q_child;"] $ \release ->
                    forM_ ["DELETE FROM q;", "MERGE INTO q USING (VALUES (9)) s(k) USING(k) WHEN MATCHED THEN DELETE;"] $ \write -> do
                        let input = setup ++ [close, "CREATE TABLE noise(x INT);", release, write, terminal]
                        checkNativeSlice DuckDB input (BSC.unlines input) [2, 12] []
                        (kept, replay) <- nativeSlice DuckDB input
                        assertBool "replay both parent writes, the commit, and the autocommit release" $
                            all (flip Set.member kept . StatementId) [9, 10, 11, 13, 14]
                        checkDuckDBError "still referenced by a foreign key" $
                            replay (Set.delete (StatementId 11) kept)
        , testCase "DuckDB index-sensitive writes preserve prior closes, not later irrelevant transactions" $ do
            let setup =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                    , "CREATE INDEX ix ON p(l);"
                    , "INSERT INTO p VALUES(1,7),(2,8);"
                    , "CREATE TABLE q(k INT PRIMARY KEY);"
                    , "CREATE TABLE c(x INT REFERENCES q(k));"
                    , "INSERT INTO q VALUES(10);"
                    ]
                release = "DROP INDEX ix;"
                side = "TRUNCATE q;"
                update = "UPDATE p SET l=9 WHERE k=1;"
                ordered = "SELECT p.l,(SELECT COUNT(*) FROM q) FROM p ORDER BY p.k LIMIT 1;"
                unordered = "SELECT p.l,(SELECT COUNT(*) FROM q) FROM p LIMIT 1;"
                check middle query mustKeep mayPrune = do
                    let input = setup ++ middle ++ [update, query]
                    (retained, _) <- nativeSlice DuckDB input
                    assertBool "keep the needed transaction closes" $
                        all (flip Set.member retained . StatementId) mustKeep
                    checkNativeSlice DuckDB input (BSC.unlines input) mayPrune []
            check ["BEGIN;", side, "COMMIT;", "BEGIN;", release] ordered [9, 10, 11] []
            check ["BEGIN;", side, "COMMIT;", "BEGIN;", release] unordered [9, 10, 11] []
            check ["BEGIN;", release, side, "COMMIT;", "BEGIN;", "ROLLBACK;"] unordered [7, 8, 10] [11, 12]
            check ["BEGIN;", side, "COMMIT;", release] unordered [7, 9, 10] []
            check [release, "BEGIN;", side, "COMMIT;"] unordered [7, 8] [10]
            let restored =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT,n INT);"
                    , "CREATE INDEX ix ON p(l);"
                    , "CREATE INDEX ino ON p(n);"
                    , "INSERT INTO p VALUES(1,7,0),(2,8,0);"
                    ]
                        ++ drop 3 setup
                        ++ [ "BEGIN;"
                           , release
                           , side
                           , "COMMIT;"
                           , "BEGIN;"
                           , "DROP INDEX ino;"
                           , "ROLLBACK;"
                           , "UPDATE p SET n=9 WHERE k=1;"
                           , "SELECT p.l,p.n,(SELECT COUNT(*) FROM q) FROM p LIMIT 1;"
                           ]
            checkNativeSlice DuckDB restored (BSC.unlines restored) [9, 13] []
            (kept, _) <- nativeSlice DuckDB restored
            assertBool "keep the close before the rollback-restored index's opener" $
                all (flip Set.member kept . StatementId) [11, 12, 14]
        , testCase "DuckDB row moves can still use a persistent index dropped in this transaction" $ do
            let table = "CREATE TABLE p(k INT PRIMARY KEY,l INT,n INT);"
                rows = "INSERT INTO p VALUES(1,7,0),(2,8,0);"
                release = "DROP INDEX ix;"
                move = "UPDATE p SET l=9 WHERE k=1;"
                terminal = "SELECT k FROM p LIMIT 1;"
            forM_
                ["CREATE INDEX ix ON p(l);", "CREATE UNIQUE INDEX ix ON p(l);", "CREATE INDEX ix ON p((l+n));"]
                $ \index -> do
                    let active = [table, index, rows, "BEGIN;", release, move, terminal]
                    -- Without BEGIN the same UPDATE edits in place.
                    let noBegin = BSC.unlines (take 3 active ++ drop 4 active)
                    checkNativeSlice DuckDB active (BSC.unlines active) [] [(4, noBegin)]
                    (retained, _) <- nativeSlice DuckDB active
                    assertBool "retain BEGIN, DROP and UPDATE" $
                        all (flip Set.member retained . StatementId) [4, 5, 6]
                    forM_ [[release, "BEGIN;"], ["BEGIN;", release, "COMMIT;"]] $ \boundary -> do
                        let committed = [table, index, rows] ++ boundary ++ [move, terminal]
                        checkNativeSlice DuckDB committed (BSC.unlines committed) [length committed - 1] []
                    let sorted = init active ++ ["SELECT k FROM p ORDER BY k LIMIT 1;"]
                    checkNativeSlice DuckDB sorted (BSC.unlines sorted) [4, 5, 6] []
            let parent =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                    , "CREATE INDEX ix ON p(l);"
                    , "CREATE TABLE c(x INT REFERENCES p(k));"
                    , "INSERT INTO p VALUES(1,7);"
                    , "INSERT INTO c VALUES(1);"
                    ]
                update = "UPDATE p SET l=9;"
                checkError = checkDuckDBError "still referenced by a foreign key"
                rejected = parent ++ ["BEGIN;", release, "TRUNCATE c;", update, "SELECT l FROM p;"]
                allowed =
                    parent
                        ++ [ "CREATE TABLE saved AS SELECT x FROM c;"
                           , "DELETE FROM c;"
                           , "BEGIN;"
                           , release
                           , update
                           , "SELECT p.l,saved.x FROM p,saved;"
                           ]
            (kept, replay) <- nativeSlice DuckDB rejected
            checkError (BSC.unlines rejected)
            checkError (replay kept)
            checkNativeSlice DuckDB allowed (BSC.unlines allowed) [] []
            (keptAllowed, _) <- nativeSlice DuckDB allowed
            assertBool "retain the necessary child release and the opener" $
                all (flip Set.member keptAllowed . StatementId) [7, 8, 9]
        , testCase "DuckDB retains DROP COLUMN and TYPE errors for inputs of dropped indexes" $ do
            let permanent = "CREATE TABLE t(k INT,a INT,b INT,tail INT);"
                temporary = "CREATE TEMP TABLE t(k INT,a INT,b INT,tail INT);"
                release = "DROP INDEX ix;"
                checkError = checkDuckDBError "an index depends on it"
            forM_ [("CREATE INDEX ix ON t(k);", "k"), ("CREATE INDEX ix ON t((k+b));", "b")] $ \(index, member) ->
                forM_ [("DROP COLUMN ", ""), ("ALTER COLUMN ", " TYPE BIGINT")] $ \(prefix, suffix) -> do
                    let check setup column = do
                            let operation = "ALTER TABLE t " <> prefix <> column <> suffix <> ";"
                                input = setup ++ [operation, "SELECT 42;"]
                            (retained, render) <- nativeSlice DuckDB input
                            assertBool
                                "retain the rejected column operation"
                                (Set.member (StatementId (length setup + 1)) retained)
                            checkError (BSC.unlines input)
                            checkError (render retained)
                        allowed setup column = do
                            let operation = "ALTER TABLE t " <> prefix <> column <> suffix <> ";"
                            checkNativeSlice
                                DuckDB
                                (setup ++ [operation, "SELECT 42;"])
                                "SELECT 42;\n"
                                [1 .. length setup + 1]
                                []
                    check [permanent, index, "BEGIN;", release] member
                    check [temporary, index, "BEGIN;", release, "COMMIT;"] member
                    check [temporary, index, release, "ALTER TABLE t RENAME COLUMN " <> member <> " TO moved;"] "moved"
                    allowed [permanent, index, release, "BEGIN;"] member
                    allowed [temporary, index, release, "DROP TABLE t;", temporary] member
                    allowed [temporary, index, release] "tail"
        , testCase "DuckDB retains key addition errors from a table's dropped index" $ do
            let permanent = "CREATE TABLE t(k INT,a INT,b INT);"
                temporary = "CREATE TEMP TABLE t(k INT,a INT,b INT);"
                release = "DROP INDEX ix;"
            forM_ ["CREATE INDEX ix ON t((k+1));", "CREATE UNIQUE INDEX ix ON t(k);"] $ \index ->
                forM_ ["ADD UNIQUE(a)", "ADD PRIMARY KEY(a)"] $ \op -> do
                    let operation = "ALTER TABLE t " <> op <> ";"
                    forM_
                        [ [permanent, index, "BEGIN;", release]
                        , ["BEGIN;", permanent, index, release]
                        , [temporary, index, release]
                        , [temporary, index, "BEGIN;", release, "COMMIT;"]
                        ]
                        \setup -> do
                            let input = setup ++ [operation, "SELECT 42;"]
                            (retained, render) <- nativeSlice DuckDB input
                            assertBool "retain the rejected key addition" (Set.member (StatementId (length setup + 1)) retained)
                            checkDuckDBError "there are entries that depend on it" (BSC.unlines input)
                            checkDuckDBError "there are entries that depend on it" (render retained)
                    forM_
                        [ [permanent, index, release, "BEGIN;"]
                        , [permanent, index, "BEGIN;", release, "COMMIT;"]
                        , [temporary, index, release, "DROP TABLE t;", temporary]
                        , [temporary, index, release, "CREATE OR REPLACE TEMP TABLE t(k INT,a INT,b INT);"]
                        ]
                        \setup ->
                            checkNativeSlice
                                DuckDB
                                (setup ++ [operation, "SELECT 42;"])
                                "SELECT 42;\n"
                                [1 .. length setup + 1]
                                []
        , testCase "DuckDB retains catalog replacement errors for a live standalone index" $ do
            let table = "CREATE TABLE t(k INT,a INT,b INT);"
                indexes = ["CREATE INDEX ix ON t((k+1));", "CREATE UNIQUE INDEX ix ON t(k);"]
                mutations =
                    [ "RENAME TO u"
                    , "RENAME COLUMN a TO n"
                    , "ALTER COLUMN a SET NOT NULL"
                    , "ALTER COLUMN a DROP NOT NULL"
                    , "ADD UNIQUE(a)"
                    , "ADD PRIMARY KEY(a)"
                    , "ADD COLUMN n INT NOT NULL DEFAULT 1"
                    ]
            forM_ indexes $ \index -> do
                forM_ mutations $ \operation -> do
                    let alteration = "ALTER TABLE t " <> operation <> ";"
                        rejected = [table, index, alteration, "SELECT 42;"]
                    (retained, render) <- nativeSlice DuckDB rejected
                    assertBool "retain the rejected catalog replacement" (Set.member (StatementId 3) retained)
                    checkDuckDBError "there are entries that depend on it" (BSC.unlines rejected)
                    checkDuckDBError "there are entries that depend on it" (render retained)
                    checkNativeSlice
                        DuckDB
                        [table, index, "DROP INDEX ix;", alteration, "SELECT 42;"]
                        "SELECT 42;\n"
                        [1, 2, 3, 4]
                        []
                forM_ ["ADD COLUMN n INT", "ALTER COLUMN a SET DEFAULT 1"] $ \op ->
                    checkNativeSlice
                        DuckDB
                        [table, index, "ALTER TABLE t " <> op <> ";", "SELECT 42;"]
                        "SELECT 42;\n"
                        [1, 2, 3]
                        []
        , testCase "DuckDB checks written default clauses before conditional skip" $ do
            let prior = "CREATE TABLE t(ok INT);"
                create = "CREATE TABLE IF NOT EXISTS t"
                terminal = "SELECT 42 AS result;"
                checkError ddl diagnostic = do
                    let input = [prior, create <> ddl <> ";", terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError "(a INT CONSTRAINT d1 DEFAULT 1 CONSTRAINT d2 DEFAULT 2)" "define a default value twice"
            checkError "(a INT DEFAULT CAST((SELECT 7) AS INT))" "DEFAULT value cannot contain subqueries"
            checkError
                "(a INT DEFAULT (CASE WHEN FALSE THEN (SELECT 7) ELSE 1 END))"
                "DEFAULT value cannot contain subqueries"
            checkError "(a BOOLEAN DEFAULT (1 IN (VALUES (1))))" "DEFAULT value cannot contain subqueries"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INT DEFAULT 3,b VARCHAR DEFAULT 'SELECT 1',c INT DEFAULT CAST('4' AS INT));"
                , "INSERT INTO t DEFAULT VALUES;"
                , "SELECT a,b,c FROM t;"
                ]
                "SELECT 3 AS a,'SELECT 1' AS b,4 AS c;"
                [1]
                []
        , testCase "DuckDB checks generated column declarations before conditional skip" $ do
            let prior = "CREATE TABLE t(ok INT);"
                create = "CREATE TABLE IF NOT EXISTS t"
                terminal = "SELECT 42 AS result;"
                checkError ddl diagnostic = do
                    let input = [prior, create <> ddl <> ";", terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError "(g AS (1),h AS (g+1))" "without physical (non-generated) columns"
            checkError "(a INT,g AS (a+1) STORED)" "STORED generated column"
            checkError "(a INT,g AS (a+1) CONSTRAINT nn NOT NULL)" "Constraints on generated columns"
            checkError "(a INT,g AS (a+1) CONSTRAINT d DEFAULT 3)" "default on a generated column"
            checkNativeSlice DuckDB ["CREATE TABLE t(a INT,g AS (a+1));", terminal] terminal [1] []
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(a INT DEFAULT 1,g AS (a+1) VIRTUAL NULL CHECK(a>0),h AS (g+1));"
                , "INSERT INTO t DEFAULT VALUES;"
                , "SELECT a,g,h FROM t;"
                ]
                "SELECT 1 AS a,2 AS g,3 AS h;"
                [1]
                []
        , testCase "DuckDB rejects invalid ordinary table names and keys before conditional skip" $ do
            let terminal = "SELECT 42 AS result;"
                existing = "CREATE TABLE t(ok INT);"
                checkError ddl diagnostic = do
                    let input = [existing, "CREATE TABLE IF NOT EXISTS t" <> ddl <> ";", terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError "(a INT,\"A\" INT)" "already exists"
            checkError "(a INT PRIMARY KEY,b INT PRIMARY KEY)" "more than one primary key"
            checkError "(a INT,UNIQUE(a,\"A\"))" "appears twice"
            checkError "(a INT,PRIMARY KEY(rowid))" "does not have a column named"
            checkError "(a INT,b INT GENERATED ALWAYS AS (a+1),UNIQUE(b))" "Constraints on generated columns"
            checkError "(a,\"A\") AS SELECT 1,2" "already exists"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(spare INT);"
                , "CREATE TABLE t(rowid INT,a INT,UNIQUE(a),UNIQUE(a),PRIMARY KEY(rowid));"
                , "INSERT INTO t VALUES(3,7);"
                , "SELECT rowid,a FROM t;"
                ]
                "SELECT 3 AS rowid,7 AS a;"
                [1]
                []
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t AS SELECT 1 AS a,2 AS a;"
                , "SELECT * FROM t;"
                ]
                "SELECT 1 AS a,2 AS a_1;"
                []
                []
        , testCase "DuckDB binds explicit conflict assignments before either write effect" $ do
            let table = "CREATE TABLE t(k INT PRIMARY KEY,v INT DEFAULT 13,g INT GENERATED ALWAYS AS (v+1));"
                seed = "INSERT INTO t(k,v) VALUES (1,2);"
                insertAt key = "INSERT INTO t(k,v) VALUES (" <> key <> ",7) "
                terminal = "SELECT 42 AS result;"
                checkError key clause diagnostic = do
                    let input = [table, seed, insertAt key <> clause <> ";", terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            parsed <-
                parseSQL
                    (defaultParseOptions DuckDB)
                    (insertAt "1" <> "ON CONFLICT(k) DO UPDATE SET missing=excluded.v;")
                    >>= either (assertFailure . show) pure
            let groups = [ExplicitTargetColumns [Ident "k", Ident "v"], ConflictColumns [Ident "missing"] []]
                phaseTargets =
                    [ dataWriteExplicitTargetGroups write
                    | unit <- parsedUnits parsed
                    , Just facts <- [unitFacts unit]
                    , WriteDataOp write <- factOps (factSemantics facts)
                    ]
            assertEqual "both possible writes bind the same authored groups" [groups, groups] phaseTargets
            checkError "1" "ON CONFLICT(k) DO UPDATE SET missing=excluded.v" "not found in table"
            checkError "2" "ON CONFLICT(k) DO UPDATE SET g=DEFAULT" "because it is a generated column"
            checkError "2" "ON CONFLICT DO UPDATE SET rowid=10 WHERE false" "not found in table"
            checkError "1" "ON CONFLICT(k) DO UPDATE SET (v,\"V\")=(1,2)" "Multiple assignments to same column"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(spare INT);"
                , table
                , seed
                , insertAt "1" <> "ON CONFLICT(k) DO UPDATE SET v=excluded.v;"
                , insertAt "2" <> "ON CONFLICT(k) DO UPDATE SET v=DEFAULT;"
                , "SELECT k,v,g FROM t ORDER BY k;"
                ]
                "SELECT 1 AS k,7 AS v,8 AS g UNION ALL SELECT 2,7,8 ORDER BY k;"
                [1]
                []
        , testCase "DuckDB validates explicit MERGE write columns per arm" $ do
            let table = "CREATE TABLE t(k INT,v INT,g INT GENERATED ALWAYS AS (v+1));"
                seed = "INSERT INTO t(k,v) VALUES(1,2),(2,3);"
                merge = "MERGE INTO t AS d USING (VALUES (1,7),(2,8),(3,9)) AS s(k,z) ON d.k=s.k "
                terminal = "SELECT 42 AS result;"
                checkError arm diagnostic = do
                    let input = [table, seed, merge <> arm <> ";", terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError "WHEN MATCHED AND FALSE THEN UPDATE SET missing=DEFAULT" "not found in table"
            checkError "WHEN MATCHED THEN UPDATE SET g=s.z" "because it is a generated column"
            checkError "WHEN MATCHED THEN UPDATE SET v=s.z,\"V\"=s.z" "Multiple assignments to same column"
            checkError "WHEN NOT MATCHED THEN INSERT (rowid) VALUES(s.z)" "does not have a column with name"
            checkError
                "WHEN NOT MATCHED AND FALSE THEN INSERT (g) VALUES(DEFAULT)"
                "Cannot insert into a generated column"
            checkError "WHEN NOT MATCHED THEN INSERT (v,v) VALUES(s.z,s.z)" "Duplicate column name"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(spare INT);"
                , table
                , seed
                , merge
                    <> "WHEN MATCHED AND d.k=1 THEN UPDATE SET v=s.z "
                    <> "WHEN MATCHED THEN UPDATE SET v=s.z+1 "
                    <> "WHEN NOT MATCHED THEN INSERT (k,v) VALUES(s.k,s.z);"
                , "SELECT k,v,g FROM t ORDER BY k;"
                ]
                "SELECT 1 AS k,7 AS v,8 AS g UNION ALL SELECT 2,9,10 UNION ALL SELECT 3,9,10 ORDER BY k;"
                [1]
                []
        , testCase "DuckDB preserves duplicate explicit write targets without guessing source names" $ do
            let table = "CREATE TABLE t(a INT,b INT);"
                terminal = "SELECT 42 AS result;"
                checkError setup operation diagnostic = do
                    let input = setup ++ [operation, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError [table] "INSERT INTO t(a,a) VALUES(1,2);" "Duplicate column name"
            checkError [table] "INSERT INTO t(a,\"A\") SELECT 1,2;" "Duplicate column name"
            checkError [table] "UPDATE t SET a=1,\"A\"=2 WHERE FALSE;" "Multiple assignments to same column"
            checkError [table] "UPDATE t SET (a,a)=(1,2);" "Multiple assignments to same column"
            checkError
                ["CREATE TABLE t AS SELECT 1 AS a;"]
                "UPDATE t SET a=1,a=2;"
                "Multiple assignments to same column"
            checkNativeSlice
                DuckDB
                [ table
                , "INSERT INTO t(a,b) SELECT 7 AS x,8 AS x;"
                , "UPDATE t SET (a,b)=(9,10);"
                , "SELECT a,b FROM t;"
                ]
                "SELECT 9 AS a,10 AS b;"
                []
                []
        , testCase "DuckDB preserves explicit INSERT and UPDATE column-binding errors" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE t(a INT,g INT GENERATED ALWAYS AS (a+1));"
                checkError setup operation diagnostic = do
                    let input = setup ++ [operation, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["missing", "rowid"] $ \column -> do
                checkError
                    [table]
                    ("INSERT INTO memory.main.t(" <> column <> ") VALUES(7);")
                    "does not have a column with name"
                checkError [table] ("UPDATE t SET " <> column <> "=7 WHERE FALSE;") "not found in table"
            checkError [table] "INSERT INTO t(g) SELECT 7;" "Cannot insert into a generated column"
            checkError
                [table]
                "UPDATE t AS x SET g=7 FROM (VALUES (1)) s(k) WHERE x.a=s.k;"
                "because it is a generated column"
            checkError
                ["CREATE TABLE t(a INT,rowid INT);", "CREATE TEMP TABLE t(a INT);"]
                "INSERT INTO t(rowid) VALUES(7);"
                "does not have a column with name"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t(rowid INT,a INT);"
                , "INSERT INTO t(rowid) VALUES(7);"
                , "UPDATE t SET rowid=8;"
                , "SELECT rowid FROM t;"
                ]
                "SELECT 8 AS rowid;"
                []
                []
            checkNativeSlice
                DuckDB
                [table, "INSERT INTO t BY NAME SELECT 7 AS a;", "UPDATE t SET a=9;", "SELECT g FROM t;"]
                "SELECT 10 AS g;"
                []
                []
        , testCase "DuckDB writes preserve errors on a proven vacant target" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE t(k INT PRIMARY KEY,v INT);"
                mainName = "memory.main.t"
                tempName = "temp.main.t"
                writes target =
                    [ "INSERT INTO " <> target <> " VALUES(1,7);"
                    , "UPDATE " <> target <> " SET v=7 WHERE k=1;"
                    , "DELETE FROM " <> target <> " WHERE k=1;"
                    , "TRUNCATE TABLE " <> target <> ";"
                    , "MERGE INTO "
                        <> target
                        <> " AS d USING (VALUES(1,7)) AS s(k,v) ON d.k=s.k WHEN MATCHED THEN UPDATE SET v=s.v;"
                    ]
                checkError prefix operation = do
                    let input = prefix ++ [operation, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError "Table with name t does not exist" (BSC.unlines input)
                    checkDuckDBError "Table with name t does not exist" (replay kept)
            forM_ ["DROP TABLE " <> mainName <> ";", "ALTER TABLE " <> mainName <> " RENAME TO moved;"] $ \release ->
                forM_ (writes mainName) (checkError [table, release, "SELECT 1 WHERE FALSE;"])
            checkError
                [table, "CREATE TEMP TABLE t(k INT PRIMARY KEY,v INT);", "DROP TABLE temp.main.t;"]
                ("INSERT INTO " <> tempName <> " VALUES(1,7);")
            checkNativeSlice
                DuckDB
                [ table
                , "BEGIN;"
                , "DROP TABLE memory.main.t;"
                , "ROLLBACK;"
                , "INSERT INTO memory.main.t VALUES(1,7);"
                , "SELECT v FROM t;"
                ]
                "SELECT 7 AS v;"
                []
                []
        , testCase "DuckDB ALTER VIEW RENAME TO reuses a proven view binding" $ do
            let terminal = "SELECT 42 AS result;"
                view = "CREATE VIEW v AS SELECT 7 AS a;"
                table = "CREATE TABLE v(a INT);"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(k INT);"
                , view
                , "ALTER VIEW IF EXISTS memory.main.v RENAME TO \"w.x\";"
                , "SELECT a FROM \"w.x\";"
                ]
                "SELECT 7 AS a;"
                [1]
                []
            checkNativeSlice
                DuckDB
                [ table
                , "CREATE TEMP VIEW v AS SELECT 7 AS a;"
                , "ALTER VIEW v RENAME TO w;"
                , "SELECT a FROM temp.main.w;"
                ]
                "SELECT 7 AS a;"
                [1]
                []
            checkError [table] "ALTER VIEW IF EXISTS v RENAME TO w;" "Can only modify table"
            checkError [view, "CREATE TEMP TABLE v(a INT);"] "ALTER VIEW v RENAME TO w;" "Can only modify table"
            checkError [] "ALTER VIEW v RENAME TO w;" "View with name v does not exist"
            checkError [view] "ALTER VIEW v RENAME COLUMN a TO b;" "syntax error"
            checkError [view] "ALTER VIEW v RENAME TO main.w;" "syntax error"
            checkError
                [view, "CREATE TABLE w(a INT);"]
                "ALTER VIEW v RENAME TO w;"
                "another entry with this name already exists"
        , testCase "DuckDB exact vacant rename sources preserve later catalog binding errors" $ do
            let terminal = "SELECT 42 AS result;"
                setup =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,v INT);"
                    , "ALTER TABLE memory.main.t RENAME TO moved;"
                    , "SELECT 10 WHERE FALSE;"
                    ]
                checkError prefix operation = do
                    let input = prefix ++ [operation, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError "Table with name t does not exist" (BSC.unlines input)
                    checkDuckDBError "Table with name t does not exist" (replay kept)
            forM_
                [ "ALTER TABLE memory.main.t RENAME TO later;"
                , "ALTER TABLE memory.main.t ALTER COLUMN v SET DEFAULT 7;"
                , "CREATE INDEX ix ON memory.main.t(v);"
                , "DROP TABLE memory.main.t;"
                , "CREATE TABLE child(k INT REFERENCES memory.main.t(k));"
                , "CREATE TABLE child(k INT REFERENCES t(k));"
                ]
                (checkError setup)
            checkError
                [ "CREATE TEMP TABLE t(k INT,v INT);"
                , "BEGIN;"
                , "ALTER TABLE temp.main.t RENAME TO moved;"
                , "COMMIT;"
                ]
                "ALTER TABLE temp.main.t RENAME TO later;"
            checkNativeSlice
                DuckDB
                (setup ++ ["ALTER TABLE IF EXISTS memory.main.t RENAME TO later;", terminal])
                terminal
                [4]
                []
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t(k INT);"
                , "INSERT INTO t VALUES(7);"
                , "BEGIN;"
                , "ALTER TABLE memory.main.t RENAME TO moved;"
                , "ROLLBACK;"
                , "ALTER TABLE memory.main.t RENAME TO later;"
                , "SELECT k FROM later;"
                ]
                "SELECT 7 AS k;"
                []
                []
        , testCase "DuckDB relation rename checks the destination and view write mode" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE v(a INT);"
                view = "CREATE VIEW v AS SELECT 7 AS a;"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ [table, view] $ \source ->
                forM_ ["CREATE TABLE w(x INT);", "CREATE VIEW w AS SELECT 8 AS x;"] $ \target -> do
                    checkError
                        [source, target]
                        "ALTER TABLE memory.main.v RENAME TO w;"
                        "another entry with this name already exists"
                    checkError
                        [source, target]
                        "ALTER TABLE IF EXISTS memory.main.v RENAME TO w;"
                        "another entry with this name already exists"
            forM_ ["w", "v"] $ \dest ->
                checkError
                    [view, "BEGIN TRANSACTION READ ONLY;"]
                    ("ALTER TABLE v RENAME TO " <> dest <> ";")
                    "read-only mode"
            checkNativeSlice
                DuckDB
                [ "CREATE TEMP VIEW v AS SELECT 7 AS a;"
                , "BEGIN TRANSACTION READ ONLY;"
                , "ALTER TABLE temp.main.v RENAME TO w;"
                , "SELECT a FROM temp.main.w;"
                ]
                "SELECT 7 AS a;"
                []
                []
            forM_ ["CREATE TEMP TABLE w(x INT);", "CREATE SEQUENCE w;", "CREATE TYPE w AS ENUM ('x');"] $ \otherObject ->
                checkNativeSlice
                    DuckDB
                    [view, otherObject, "ALTER TABLE memory.main.v RENAME TO w;", "SELECT a FROM memory.main.w;"]
                    "SELECT 7 AS a;"
                    []
                    []
            checkNativeSlice
                DuckDB
                [view, "CREATE SEQUENCE w;", "ALTER TABLE v RENAME TO w;", terminal]
                terminal
                [1, 2, 3]
                []
            checkNativeSlice DuckDB [view, "ALTER TABLE v RENAME TO V;", terminal] terminal [1, 2] []
        , testCase "DuckDB ALTER TABLE preserves table-only metadata errors on bound views" $ do
            let terminal = "SELECT 42 AS result;"
                permanent = "CREATE VIEW v AS SELECT 7 AS a;"
                temporary = "CREATE TEMP VIEW v AS SELECT 7 AS a;"
                parent = "CREATE TABLE p(k INT PRIMARY KEY);"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ [[permanent], ["CREATE TABLE v(a INT);", temporary]] $ \setup ->
                forM_ ["ALTER TABLE ", "ALTER TABLE IF EXISTS "] $ \prefix -> do
                    forM_
                        [ "ALTER COLUMN a TYPE BIGINT"
                        , "ALTER COLUMN a SET DEFAULT 8"
                        , "ALTER COLUMN a DROP DEFAULT"
                        , "ALTER COLUMN a SET NOT NULL"
                        , "ALTER COLUMN a DROP NOT NULL"
                        , "RENAME COLUMN a TO b"
                        , "ADD CHECK (a>0)"
                        , "ADD FOREIGN KEY(a) REFERENCES p(k)"
                        ]
                        $ \action ->
                            checkError (parent : setup) (prefix <> "v " <> action <> ";") "Can only modify view"
                    forM_ ["ADD UNIQUE(a)", "ADD PRIMARY KEY(a)"] $ \action ->
                        checkError setup (prefix <> "v " <> action <> ";") "entries are accepted"
            checkNativeSlice
                DuckDB
                [permanent, "ALTER TABLE v RENAME TO w;", "SELECT a FROM w;"]
                "SELECT 7 AS a;"
                []
                []
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE v(a INT);"
                , temporary
                , "ALTER TABLE memory.main.v ALTER COLUMN a SET DEFAULT 8;"
                , "INSERT INTO memory.main.v DEFAULT VALUES;"
                , "SELECT a FROM memory.main.v;"
                ]
                "SELECT 8 AS a;"
                [2]
                []
        , testCase "DuckDB ADD keys preserve bound-member and duplicate errors" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE t(a INT,b INT);"
                primary = "CREATE TABLE t(a INT,b INT,PRIMARY KEY(a,b));"
                unique = "CREATE TABLE t(a INT,b INT,CONSTRAINT one UNIQUE(a,b));"
                generated = "CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1));"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["PRIMARY KEY", "UNIQUE"] $ \key -> do
                let alter cols = "ALTER TABLE IF EXISTS t ADD " <> key <> "(" <> cols <> ");"
                checkError [table] (alter "a,missing") "does not have a column named"
                checkError [table] (alter "rowid") "does not have a column named"
                checkError [table] (alter "a,\"A\"") "appears twice in primary key constraint"
                checkError [generated] (alter "a,b") "on a generated column"
                checkNativeSlice DuckDB [alter "a,a", terminal] terminal [1] []
            checkError [primary] "ALTER TABLE t ADD PRIMARY KEY(b);" "can have only one primary key"
            checkError
                [unique]
                "ALTER TABLE t ADD CONSTRAINT other UNIQUE(a,b);"
                "already has the constraint UNIQUE"
            checkError
                [unique, "ALTER TABLE t RENAME COLUMN a TO aa;"]
                "ALTER TABLE t ADD UNIQUE(aa,b);"
                "already has the constraint UNIQUE"
            checkNativeSlice DuckDB [unique, "ALTER TABLE t ADD UNIQUE(b,a);", terminal] terminal [1, 2] []
            checkNativeSlice DuckDB [unique, "ALTER TABLE t ADD PRIMARY KEY(a,b);", terminal] terminal [1, 2] []
            checkNativeSlice
                DuckDB
                [ table
                , "BEGIN;"
                , "ALTER TABLE t ADD PRIMARY KEY(a);"
                , "ROLLBACK;"
                , "ALTER TABLE t ADD PRIMARY KEY(b);"
                , terminal
                ]
                terminal
                [5]
                []
        , testCase "DuckDB constraint ALTER distinguishes declaration and bound-table rejection" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE t(a INT,b INT,CONSTRAINT c UNIQUE(a));"
                parent = "CREATE TABLE p(k INT PRIMARY KEY);"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["ALTER TABLE ", "ALTER TABLE IF EXISTS "] $ \prefix ->
                forM_ ["DROP CONSTRAINT c;", "DROP CONSTRAINT IF EXISTS c CASCADE;"] $ \action ->
                    forM_ [[], [table], [table, "BEGIN TRANSACTION READ ONLY;"]] $ \setup ->
                        checkError setup (prefix <> "t " <> action) "No support for that ALTER TABLE option"
            forM_
                [ ("ADD CONSTRAINT ck CHECK (a>b);", "No support for adding CHECK constraints")
                ,
                    ( "ADD CONSTRAINT fk FOREIGN KEY(b) REFERENCES p(k);"
                    , "No support for adding FOREIGN_KEY constraints"
                    )
                ]
                $ \(action, diagnostic) -> do
                    let alter = "ALTER TABLE IF EXISTS t " <> action
                    checkError [parent, table] alter diagnostic
                    checkError [parent, table, "BEGIN TRANSACTION READ ONLY;"] alter "read-only mode"
                    checkNativeSlice DuckDB [parent, alter, terminal] terminal [1, 2] []
            forM_ ["ADD UNIQUE(b);", "ADD PRIMARY KEY(b);"] $ \action ->
                checkNativeSlice
                    DuckDB
                    ["CREATE TABLE t(a INT,b INT);", "ALTER TABLE t " <> action, terminal]
                    terminal
                    [1, 2]
                    []
        , testCase "DuckDB ADD COLUMN rejects unsupported declarations before table lookup" $ do
            let terminal = "SELECT 42 AS result;"
                table = "CREATE TABLE t(a INT);"
                parent = "CREATE TABLE parent(k INT PRIMARY KEY);"
                declarations =
                    [ ("b INT PRIMARY KEY", "Adding columns with PRIMARY KEY constraints")
                    , ("b INT CHECK (b>0)", "Adding columns with CHECK constraints")
                    , ("b INT REFERENCES parent(k)", "Adding columns with FOREIGN KEY constraints")
                    , ("b INT GENERATED ALWAYS AS (a+1)", "Adding generated columns after table creation")
                    , ("IF NOT EXISTS b INT UNIQUE", "Adding a UNIQUE column with IF NOT EXISTS")
                    , ("IF NOT EXISTS b INT NOT NULL DEFAULT 7", "Adding a NOT NULL column with IF NOT EXISTS")
                    ]
            forM_ declarations $ \(declaration, diagnostic) ->
                forM_ [[], [table], [table, "BEGIN TRANSACTION READ ONLY;"]] $ \setup -> do
                    let altered = "ALTER TABLE IF EXISTS t ADD COLUMN " <> declaration <> ";"
                        input = parent : setup ++ [altered, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["b INT UNIQUE", "b INT NOT NULL DEFAULT 7", "IF NOT EXISTS b INT DEFAULT 7"] $ \declaration ->
                checkNativeSlice
                    DuckDB
                    [table, "ALTER TABLE IF EXISTS t ADD COLUMN " <> declaration <> ";", terminal]
                    terminal
                    [1, 2]
                    []
            checkNativeSlice
                DuckDB
                ["ALTER TABLE IF EXISTS t ADD COLUMN IF NOT EXISTS b INT DEFAULT 7;", terminal]
                terminal
                [1]
                []
        , testCase "DuckDB DROP COLUMN distinguishes a missing column from IF EXISTS" $ do
            let terminal = "SELECT 42 AS k;"
                table = "CREATE TABLE t(k INT,v INT);"
                temp = "CREATE TEMP TABLE t(k INT,other INT);"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["ALTER TABLE ", "ALTER TABLE IF EXISTS "] $ \tablePrefix -> do
                let required = tablePrefix <> "t DROP COLUMN missing;"
                    optional = tablePrefix <> "t DROP COLUMN IF EXISTS missing;"
                checkError [table] required "does not have a column with name"
                checkError [table, "CREATE INDEX i ON t(v);"] required "does not have a column with name"
                checkError [table, "BEGIN TRANSACTION READ ONLY;"] optional "read-only mode"
                checkNativeSlice DuckDB [table, optional, terminal] terminal [2] []
            checkError [table, temp] "ALTER TABLE IF EXISTS t DROP COLUMN v;" "does not have a column with name"
            checkNativeSlice
                DuckDB
                [ table
                , temp
                , "ALTER TABLE IF EXISTS memory.main.t DROP COLUMN IF EXISTS v;"
                , "INSERT INTO memory.main.t VALUES(7);"
                , "SELECT k FROM memory.main.t;"
                ]
                "SELECT 7 AS k;"
                [2]
                []
            checkNativeSlice
                DuckDB
                [table, "DROP TABLE memory.main.t;", "ALTER TABLE IF EXISTS memory.main.t DROP COLUMN v;", terminal]
                terminal
                [3]
                []
        , testCase "DuckDB DROP COLUMN preserves required storage and generated readers" $ do
            let terminal = "SELECT 42 AS k;"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["DROP COLUMN ", "DROP COLUMN IF EXISTS "] $ \dropPrefix -> do
                let dropA = "ALTER TABLE t " <> dropPrefix <> "a;"
                    dropB = "ALTER TABLE t " <> dropPrefix <> "b;"
                checkError ["CREATE TABLE t(a INT);"] dropA "one column remaining"
                checkError
                    ["CREATE TABLE t(a INT,b INT);", "ALTER TABLE t DROP COLUMN b;"]
                    dropA
                    "one column remaining"
                checkError
                    ["CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (1));"]
                    dropA
                    "without physical (non-generated) columns"
                checkError
                    ["CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1));"]
                    dropA
                    "dependency of 1 or more generated column"
                checkError
                    ["CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1),c INT GENERATED ALWAYS AS (b+1));"]
                    dropB
                    "dependency of 1 or more generated column"
                checkNativeSlice
                    DuckDB
                    [ "CREATE TABLE t(a INT,b INT GENERATED ALWAYS AS (a+1),k INT);"
                    , "ALTER TABLE t DROP COLUMN b;"
                    , dropA
                    , "INSERT INTO t VALUES(7);"
                    , "SELECT k FROM t;"
                    ]
                    "SELECT 7 AS k;"
                    []
                    []
                if dropPrefix == "DROP COLUMN "
                    then checkError ["CREATE TABLE t(a INT);"] dropB "does not have a column with name"
                    else checkNativeSlice DuckDB ["CREATE TABLE t(a INT);", dropB, terminal] terminal [1, 2] []
        , testCase "DuckDB ALTER COLUMN preserves invalid generated and primary-key attributes" $ do
            let terminal = "SELECT 42 AS result;"
                generated = "CREATE TABLE t(a INT,g INT GENERATED ALWAYS AS (a+1));"
                primary = "CREATE TABLE t(a INT,b INT,PRIMARY KEY(a,b));"
                unique = "CREATE TABLE t(a INT UNIQUE,b INT);"
                checkError setup alter diagnostic = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            forM_ ["ALTER TABLE ", "ALTER TABLE IF EXISTS "] $ \prefix -> do
                let alterG suffix = prefix <> "t ALTER COLUMN g " <> suffix <> ";"
                    alterA suffix = prefix <> "t ALTER COLUMN a " <> suffix <> ";"
                checkError [generated] (alterG "SET NOT NULL") "Unsupported constraint for generated column"
                checkError [generated] (alterG "SET DEFAULT 7") "Cannot SET DEFAULT for generated column"
                checkError [generated] (alterG "DROP DEFAULT") "Cannot SET DEFAULT for generated column"
                checkError [primary] (alterA "DROP NOT NULL") "is in a primary key"
                checkNativeSlice DuckDB [generated, alterG "DROP NOT NULL", terminal] terminal [1, 2] []
                checkNativeSlice DuckDB [primary, alterA "SET NOT NULL", terminal] terminal [1, 2] []
                checkNativeSlice DuckDB [unique, alterA "DROP NOT NULL", terminal] terminal [1, 2] []
            checkError
                [ "CREATE TABLE t(a INT,g INT);"
                , "CREATE TEMP TABLE t(a INT,g INT GENERATED ALWAYS AS (a+1));"
                ]
                "ALTER TABLE t ALTER COLUMN g SET DEFAULT 7;"
                "Cannot SET DEFAULT for generated column"
            checkNativeSlice
                DuckDB
                [ generated
                , "DROP TABLE memory.main.t;"
                , "ALTER TABLE IF EXISTS memory.main.t ALTER COLUMN g SET NOT NULL;"
                , terminal
                ]
                terminal
                [3]
                []
        , testCase "DuckDB ALTER COLUMN preserves a missing declared column on a live table" $ do
            let terminal = "SELECT 42 AS k;"
                table = "CREATE TABLE t(k INT,v INT);"
                temp = "CREATE TEMP TABLE t(k INT,other INT);"
                checkError setup alter = do
                    let input = setup ++ [alter, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError "does not have a column with name" (BSC.unlines input)
                    checkDuckDBError "does not have a column with name" (replay kept)
            forM_
                [ "TYPE BIGINT;"
                , "SET DEFAULT 7;"
                , "DROP DEFAULT;"
                , "SET NOT NULL;"
                , "DROP NOT NULL;"
                ]
                $ \action -> do
                    let make prefix = prefix <> " ALTER COLUMN v " <> action
                    checkError [table, temp] (make "ALTER TABLE t")
                    checkError [table, temp] (make "ALTER TABLE IF EXISTS temp.main.t")
                    checkError
                        [table, "ALTER TABLE t DROP COLUMN v;"]
                        (make "ALTER TABLE IF EXISTS memory.main.t")
                    checkNativeSlice
                        DuckDB
                        [table, temp, make "ALTER TABLE IF EXISTS memory.main.t", terminal]
                        terminal
                        [2, 3]
                        []
            checkError
                ["CREATE TABLE t(k INT);", "CREATE TEMP TABLE t(k INT,rowid INT);"]
                "ALTER TABLE memory.main.t ALTER COLUMN rowid SET DEFAULT 7;"
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE t(k INT,rowid INT);"
                , "ALTER TABLE memory.main.t ALTER COLUMN rowid SET DEFAULT 7;"
                , "INSERT INTO t(k) VALUES(1);"
                , "SELECT rowid AS k FROM t;"
                ]
                "SELECT 7 AS k;"
                []
                []
            checkNativeSlice
                DuckDB
                [ table
                , "BEGIN;"
                , "ALTER TABLE t DROP COLUMN v;"
                , "ROLLBACK;"
                , "ALTER TABLE IF EXISTS t ALTER COLUMN v SET DEFAULT 7;"
                , "INSERT INTO t(k) VALUES(1);"
                , "SELECT v FROM t;"
                ]
                "SELECT 7 AS v;"
                []
                []
        , testCase "DuckDB RENAME COLUMN preserves missing source columns and occupied destinations" $ do
            let terminal = "SELECT 42 AS k;"
                mainDef = "CREATE TABLE t(k INT,v INT);"
                tempDef = "CREATE TEMP TABLE t(next INT,v INT);"
                checkError setup rename diagnostic = do
                    let input = setup ++ [rename, terminal]
                    (kept, replay) <- nativeSlice DuckDB input
                    checkDuckDBError diagnostic (BSC.unlines input)
                    checkDuckDBError diagnostic (replay kept)
            checkError
                [mainDef, tempDef]
                "ALTER TABLE t RENAME COLUMN k TO next;"
                "does not have a column with name"
            checkError
                [mainDef]
                "ALTER TABLE IF EXISTS memory.main.t RENAME COLUMN missing TO next;"
                "does not have a column with name"
            checkError
                [mainDef]
                "ALTER TABLE memory.main.t RENAME COLUMN k TO \"V\";"
                "already exists"
            checkError
                [mainDef, "ALTER TABLE t DROP COLUMN v;"]
                "ALTER TABLE t RENAME COLUMN v TO next;"
                "does not have a column with name"
            checkNativeSlice
                DuckDB
                [ mainDef
                , tempDef
                , "INSERT INTO memory.main.t VALUES(7,0);"
                , "ALTER TABLE memory.main.t RENAME COLUMN k TO next;"
                , "SELECT next AS k FROM memory.main.t;"
                ]
                "SELECT 7 AS k;"
                [2]
                []
            checkNativeSlice
                DuckDB
                [ mainDef
                , "INSERT INTO t VALUES(7,0);"
                , "BEGIN;"
                , "ALTER TABLE t DROP COLUMN k;"
                , "ROLLBACK;"
                , "ALTER TABLE t RENAME COLUMN k TO \"K\";"
                , "SELECT \"K\" AS k FROM t;"
                ]
                "SELECT 7 AS k;"
                []
                []
        , testCase "DuckDB RENAME COLUMN keeps errors for owned foreign-key constraints" $ do
            let parent = "CREATE TABLE p(k INT PRIMARY KEY);"
                child = "CREATE TABLE t(k INT PRIMARY KEY,x INT REFERENCES p(k),z INT);"
                self = "CREATE TABLE t(k INT PRIMARY KEY,x INT REFERENCES t,z INT);"
                distinctKey = "CREATE TABLE t(k INT PRIMARY KEY,x INT UNIQUE,y INT REFERENCES t(x),z INT);"
                composite =
                    "CREATE TABLE t(k INT,m INT,x INT,y INT,z INT,PRIMARY KEY(k,m),FOREIGN KEY (x,y) REFERENCES t(k,m));"
                shadow = "CREATE TEMP TABLE t(k INT,x INT,z INT);"
                rename target old new = "ALTER TABLE " <> target <> " RENAME COLUMN " <> old <> " TO " <> new <> ";"
                check setup target old new = do
                    let input = setup ++ [rename target old new, "SELECT 42;"]
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the rejected rename" (Set.member (StatementId (length setup + 1)) retained)
                    checkDuckDBError "involved in the foreign key constraint" (BSC.unlines input)
                    checkDuckDBError "involved in the foreign key constraint" (render retained)
                allowed setup target old = do
                    let input = setup ++ [rename target old "n", "SELECT 42;"]
                    checkNativeSlice DuckDB input "SELECT 42;\n" [1 .. length setup + 1] []
            check [parent, child, shadow] "memory.main.t" "x" "X"
            check [self, "ALTER TABLE t RENAME TO u;"] "u" "k" "n"
            check [distinctKey] "t" "x" "n"
            check [composite] "t" "m" "n"
            check [composite] "t" "y" "n"
            allowed [parent, child, shadow] "t" "x"
            allowed [distinctKey] "t" "k"
            allowed [composite] "t" "z"
            allowed [parent, child, "DROP TABLE t;", "CREATE TABLE t(k INT,x INT,z INT);"] "t" "x"
        , testCase "DuckDB keeps a live foreign-key parent's DROP or replacement rejection" $
            forM_
                [ "DROP TABLE p"
                , "DROP TABLE IF EXISTS p CASCADE"
                , "CREATE OR REPLACE TABLE p(k INT PRIMARY KEY,l INT)"
                , "CREATE OR REPLACE TABLE p AS SELECT 7 AS l"
                ]
                \operation -> do
                    let setup =
                            [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                            , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                            ]
                        replacement = operation <> ";"
                        rejected = setup ++ [replacement, "SELECT 42;"]
                    (retained, render) <- nativeSlice DuckDB rejected
                    assertBool "retain the rejected DROP or replacement" (Set.member (StatementId 3) retained)
                    checkDuckDBError "main key table" (BSC.unlines rejected)
                    checkDuckDBError "main key table" (render retained)
                    checkNativeSlice
                        DuckDB
                        (setup ++ ["DROP TABLE c;", replacement, "SELECT 42;"])
                        "SELECT 42;\n"
                        [1, 2, 3, 4]
                        []
        , testCase "DuckDB TRUNCATE retains row-dependent foreign-key releases" $ do
            let external =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                    , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                    , "INSERT INTO p VALUES(1,7);"
                    , "INSERT INTO c VALUES(1,11);"
                    , "CREATE TABLE saved AS SELECT x FROM c;"
                    ]
                self =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,x INT REFERENCES p(k));"
                    , "INSERT INTO p VALUES(1,NULL);"
                    , "INSERT INTO p VALUES(2,1);"
                    , "CREATE TABLE saved AS SELECT x FROM p WHERE k=2;"
                    ]
                tailSql = ["TRUNCATE p;", "SELECT (SELECT COUNT(*) FROM p),saved.x FROM saved;"]
                check setup cleanup noise = do
                    let needed = StatementId (length setup + 1)
                        input = setup ++ [cleanup] ++ noise ++ tailSql
                        noiseIds = [length setup + 2 | not (null noise)]
                    checkNativeSlice DuckDB input (BSC.unlines (setup ++ [cleanup] ++ tailSql)) noiseIds []
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain the row-level release" (Set.member needed retained)
                    checkDuckDBError "still referenced by a foreign key" $
                        render (Set.delete needed retained)
            forM_ ["DELETE FROM c;", "TRUNCATE c;", "UPDATE c SET x=NULL;"] $ \cleanup ->
                check external cleanup ["UPDATE c SET z=999;"]
            check self "UPDATE p SET x=NULL WHERE k=2;" []
            let open = external ++ ["BEGIN;", "DELETE FROM c;"] ++ tailSql
                committed = external ++ ["BEGIN;", "DELETE FROM c;", "COMMIT;"] ++ tailSql
            (retained, render) <- nativeSlice DuckDB open
            assertBool "retain the opener and uncommitted child delete" $
                all (flip Set.member retained . StatementId) [6, 7]
            checkDuckDBError "still referenced by a foreign key" (BSC.unlines open)
            checkDuckDBError "still referenced by a foreign key" (render retained)
            checkNativeSlice DuckDB committed (BSC.unlines committed) [] []
            let withoutSnapshot = take 4 external
                withCommittedKey =
                    take 3 external ++ ["INSERT INTO c VALUES(NULL,11);", "UPDATE c SET x=1;"]
                end = ["TRUNCATE p;", "SELECT COUNT(*) FROM p;"]
            forM_
                [ (withoutSnapshot, "TRUNCATE c;", 4)
                , (withCommittedKey, "UPDATE c SET x=NULL;", 5)
                ]
                \(setup, cleanup, committedKey) -> do
                    let input = setup ++ ["BEGIN;", cleanup] ++ end
                    (kept, replay) <- nativeSlice DuckDB input
                    assertBool "retain the committed value before the pending cleanup" $
                        Set.member (StatementId committedKey) kept
                    checkDuckDBError "still referenced by a foreign key" (BSC.unlines input)
                    checkDuckDBError "still referenced by a foreign key" (replay kept)
        , testCase "DuckDB retains committed foreign-key values for transactional DELETE and key UPDATE" $ do
            let setup =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT);"
                    , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                    , "INSERT INTO p VALUES(1,7);"
                    , "INSERT INTO c VALUES(NULL,11);"
                    , "UPDATE c SET x=1;"
                    , "BEGIN;"
                    ]
            forM_ ["TRUNCATE c;", "UPDATE c SET x=NULL;"] $ \cleanup ->
                forM_ ["DELETE FROM p;", "DELETE FROM p WHERE k=1;", "UPDATE p SET k=3;"] $ \operation -> do
                    let ending = [operation, "SELECT * FROM p;"]
                        pending = setup ++ [cleanup] ++ ending
                        committed = setup ++ [cleanup, "COMMIT;"] ++ ending
                    (retained, render) <- nativeSlice DuckDB pending
                    assertBool "retain the old key, opener, and cleanup" $
                        all (flip Set.member retained . StatementId) [5, 6, 7]
                    checkDuckDBError "still referenced by a foreign key" (BSC.unlines pending)
                    checkDuckDBError "still referenced by a foreign key" (render retained)
                    checkNativeSlice DuckDB committed (BSC.unlines committed) [] []
            let control = setup ++ ["UPDATE c SET x=NULL;", "UPDATE p SET l=3;", "SELECT * FROM p;"]
            checkNativeSlice DuckDB control (BSC.unlines control) [5, 6, 7] []
        , testCase "DuckDB parent UPDATE reinsertion retains child-row and schema releases" $
            forM_
                [ ("INT[]", "[7]", "[9]", "", "DELETE FROM c;")
                , ("INT[1]", "[7]", "[9]", "", "DROP TABLE c;")
                , ("STRUCT(x INT[])", "{'x':[7]}", "{'x':[9]}", "", "UPDATE c SET x=NULL;")
                , ("UNION(n INT,s VARCHAR)", "7", "'new'", "", "DELETE FROM c;")
                , ("INT", "7", "9", " RETURNING 42", "DELETE FROM c;")
                ]
                \(payload, first, replacement, modifier, cleanup) -> do
                    let input =
                            [ "CREATE TABLE p(k INT PRIMARY KEY,l " <> payload <> ");"
                            , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                            , "INSERT INTO p VALUES(1," <> first <> ");"
                            , "INSERT INTO c VALUES(1,11);"
                            , "CREATE TABLE saved AS SELECT x FROM c;"
                            , cleanup
                            , "UPDATE p SET l=" <> replacement <> modifier <> ";"
                            , "SELECT CAST(p.l AS VARCHAR),saved.x FROM p,saved;"
                            ]
                    checkNativeSlice DuckDB input (BSC.unlines input) [] []
                    (retained, render) <- nativeSlice DuckDB input
                    let release = StatementId 6
                    assertBool "retain the foreign-key release" (Set.member release retained)
                    checkDuckDBError "still referenced by a foreign key" $
                        render (Set.delete release retained)
        , testCase "DuckDB MERGE preserves child releases and transactional foreign-key checks" $ do
            let setup =
                    [ "CREATE TABLE p(k INT PRIMARY KEY,l INT[],n INT);"
                    , "CREATE TABLE c(x INT REFERENCES p(k),z INT);"
                    , "INSERT INTO p VALUES(1,[7],7);"
                    , "INSERT INTO c VALUES(NULL,11);"
                    , "UPDATE c SET x=1;"
                    ]
                merge arm modifier =
                    "MERGE INTO p USING (VALUES(1),(2)) s(k) ON p.k=s.k " <> arm <> modifier <> ";"
                end arm modifier = [merge arm modifier, "SELECT k,CAST(l AS VARCHAR),n FROM p ORDER BY k;"]
                insertArm = " WHEN NOT MATCHED THEN INSERT VALUES(s.k,[9],9)"
                snapshot = "CREATE TABLE saved AS SELECT x FROM c;"
                observeSnapshot = "SELECT p.k,CAST(p.l AS VARCHAR),p.n,saved.x FROM p,saved ORDER BY p.k;"
                checkError = checkDuckDBError "still referenced by a foreign key"
            forM_
                [ ("WHEN MATCHED THEN UPDATE SET l=[9]" <> insertArm, "")
                , ("WHEN MATCHED THEN UPDATE SET n=9", " RETURNING 42")
                ]
                \(arm, modifier) ->
                    forM_ ["TRUNCATE c;", "DROP TABLE c;"] $ \release -> do
                        let input = setup ++ [snapshot, release, merge arm modifier, observeSnapshot]
                        checkNativeSlice DuckDB input (BSC.unlines input) [] []
                        (retained, render) <- nativeSlice DuckDB input
                        assertBool "retain the child release" (Set.member (StatementId 7) retained)
                        checkError (render (Set.delete (StatementId 7) retained))
            forM_
                [ "WHEN MATCHED THEN DELETE"
                , "WHEN MATCHED THEN UPDATE SET k=3"
                , "WHEN MATCHED THEN UPDATE SET l=[9]"
                ]
                $ \arm -> do
                    let input = setup ++ ["BEGIN;", "TRUNCATE c;"] ++ end arm ""
                    (retained, render) <- nativeSlice DuckDB input
                    assertBool "retain opening child value, opener and cleanup" $
                        all (flip Set.member retained . StatementId) [5, 6, 7]
                    checkError (BSC.unlines input)
                    checkError (render retained)
                    let committed = setup ++ ["BEGIN;", "TRUNCATE c;", "COMMIT;"] ++ end arm ""
                    checkNativeSlice DuckDB committed (BSC.unlines committed) [] []
            forM_ [("WHEN MATCHED THEN UPDATE SET n=9" <> insertArm, ""), (insertArm, " RETURNING 42")] $ \(arm, modifier) -> do
                let input = setup ++ ["BEGIN;", "TRUNCATE c;"] ++ end arm modifier
                checkNativeSlice DuckDB input (BSC.unlines input) [5, 6, 7] []
        , testCase "DuckDB ALTER TYPE to a bound alias preserves the selected comparison peer" $
            forM_
                [ (["CREATE TYPE fx AS FLOAT;"], "fx", "'0.0'", "'-0.0'")
                , (["CREATE TYPE f0 AS DOUBLE;", "CREATE TYPE fx AS f0;"], "fx", "'0.0'", "'-0.0'")
                ,
                    ( ["CREATE SCHEMA sch;", "CREATE TYPE sch.fx AS INTERVAL;"]
                    , "sch.fx"
                    , "'1 month'"
                    , "'30 days'"
                    )
                ]
                \(definitions, alias, first, second) ->
                    forM_
                        [ ["SELECT CAST(a AS VARCHAR) FROM (SELECT DISTINCT a FROM t) v;"]
                        , ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                        ]
                        \queries -> do
                            let setup =
                                    definitions
                                        ++ [ "CREATE TABLE t(k INT,g INT,a VARCHAR,spare INT);"
                                           , "INSERT INTO t VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
                                           , "ALTER TABLE t ALTER COLUMN a TYPE " <> alias <> ";"
                                           , "CREATE UNIQUE INDEX uk ON t(k);"
                                           ]
                                move = "UPDATE t SET k=20 WHERE k=1;"
                                moveId = length setup + 1
                                input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                            checkNativeSlice
                                DuckDB
                                input
                                (BSC.unlines (setup ++ [move] ++ queries))
                                [moveId + 1]
                                [(moveId, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB skipped conditional ADD cannot change signed-zero storage" $ do
            let setup = ["CREATE TABLE t(k INT,a FLOAT,spare INT);", "INSERT INTO t VALUES(1,'0.0',0),(2,'-0.0',0);"]
                add = "ALTER TABLE t ADD COLUMN IF NOT EXISTS a INT;"
                idx = "CREATE UNIQUE INDEX uk ON t(k);"
                move = "UPDATE t SET k=20 WHERE k=1;"
                root = "SELECT a FROM t ORDER BY a LIMIT 1;"
                input = setup ++ [add, idx, move, root]
            checkNativeSlice
                DuckDB
                input
                (BSC.unlines (setup ++ [idx, move, root]))
                [3]
                [(5, BSC.unlines (setup ++ [idx, root]))]
        , testCase "DuckDB validates the declared type before skipping an existing column" $ do
            let input =
                    [ "CREATE TABLE t(k INT);"
                    , "ALTER TABLE t ADD COLUMN IF NOT EXISTS k missing_type;"
                    , "SELECT 42;"
                    ]
                check sql = do
                    outcome <- executeDuckDBCandidateDetailedTimeout 5000000 sql
                    case outcome of
                        Left (DuckDBExecutionError msg) | T.isInfixOf "Type with name missing_type does not exist" msg -> pure ()
                        _ -> assertFailure ("Expected the early type-binding error, got " <> show outcome)
            (retained, render) <- nativeSlice DuckDB input
            assertBool "preserve the rejected declaration" (Set.member (StatementId 2) retained)
            check (BSC.unlines input)
            check (render retained)
        , testCase "DuckDB duplicate ADD COLUMN rejects the original and its raw slice" $
            checkDuplicateColumnError DuckDB "Column with name \"k\" already exists"
        , testCase "DuckDB ADD COLUMN with a bound alias retains observable sort peers" $
            forM_
                [ (["CREATE TYPE fx AS FLOAT;"], "", "t", "fx", "'0.0'", "'-0.0'")
                ,
                    (
                        [ "CREATE SCHEMA q;"
                        , "CREATE TYPE main.fx AS FLOAT;"
                        , "CREATE TYPE q.fx AS INT;"
                        , "SET search_path='q,main';"
                        ]
                    , "TEMP "
                    , "t"
                    , "memory.fx"
                    , "'0.0'"
                    , "'-0.0'"
                    )
                ,
                    ( ["CREATE SCHEMA sch;", "CREATE TYPE sch.fx AS INTERVAL;"]
                    , ""
                    , "t"
                    , "sch.fx"
                    , "'1 month'"
                    , "'30 days'"
                    )
                ]
                \(definitions, modifier, table, alias, first, second) -> do
                    let setup =
                            definitions
                                ++ [ "CREATE " <> modifier <> "TABLE " <> table <> "(k INT,g INT,spare INT);"
                                   , "ALTER TABLE " <> table <> " ADD COLUMN a " <> alias <> ";"
                                   , "INSERT INTO " <> table <> "(k,g,a,spare) VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
                                   , "CREATE UNIQUE INDEX uk ON " <> table <> "(k);"
                                   ]
                        move = "UPDATE " <> table <> " SET k=20 WHERE k=1;"
                        moveId = length setup + 1
                        queries =
                            [ "CREATE VIEW v AS SELECT g,a FROM " <> table <> " ORDER BY g,a LIMIT 1;"
                            , "SELECT CAST(a AS VARCHAR) FROM v;"
                            ]
                        input = setup ++ [move, "UPDATE " <> table <> " SET spare=42 WHERE k<0;"] ++ queries
                    checkNativeSlice
                        DuckDB
                        input
                        (BSC.unlines (setup ++ [move] ++ queries))
                        [moveId + 1]
                        [(moveId, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB generated outputs with explicit casts retain the chosen comparison peer" $
            forM_
                [ ("FLOAT", "AS (CAST(raw AS FLOAT))", "'0.0'", "'-0.0'")
                , ("FLOAT", "GENERATED ALWAYS AS ((raw::FLOAT))", "'0.0'", "'-0.0'")
                , ("INTERVAL", "AS (CAST(raw AS INTERVAL))", "INTERVAL '1 month'", "INTERVAL '30 days'")
                ]
                \(raw, generated, first, second) ->
                    forM_
                        [ ["SELECT CAST(a AS VARCHAR) FROM (SELECT DISTINCT a FROM t) v;"]
                        , ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                        ]
                        \queries -> do
                            let setup =
                                    [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,raw " <> raw <> ",a " <> generated <> ",spare INT);"
                                    , "INSERT INTO t(k,g,raw,spare) VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
                                    ]
                                move = "UPDATE t SET k=20 WHERE k=1;"
                                input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                            checkNativeSlice
                                DuckDB
                                input
                                (BSC.unlines (setup ++ [move] ++ queries))
                                [4]
                                [(3, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB CTAS with explicit casts retains the chosen comparison peer" $
            forM_
                [ ("CAST(0 AS FLOAT)", "'0.0'", "'-0.0'")
                , ("(0::DOUBLE)", "'0.0'", "'-0.0'")
                , ("CAST([] AS FLOAT[])", "['0.0'::FLOAT]", "['-0.0'::FLOAT]")
                , ("CAST('1 day' AS INTERVAL)", "INTERVAL '1 month'", "INTERVAL '30 days'")
                ]
                \(expr, first, second) ->
                    forM_
                        [ ["SELECT CAST(a AS VARCHAR) FROM (SELECT DISTINCT a FROM t) v;"]
                        , ["CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;", "SELECT CAST(a AS VARCHAR) FROM v;"]
                        ]
                        \queries -> do
                            let setup =
                                    [ "CREATE TABLE t AS SELECT 0 AS k,0 AS g," <> expr <> " AS a,0 AS spare WHERE FALSE;"
                                    , "CREATE UNIQUE INDEX ix ON t(k);"
                                    , "INSERT INTO t VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
                                    ]
                                move = "UPDATE t SET k=20 WHERE k=1;"
                                input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                            checkNativeSlice
                                DuckDB
                                input
                                (BSC.unlines (setup ++ [move] ++ queries))
                                [5]
                                [(4, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB declared storage can return distinct representations of comparison peers" $
            forM_
                [ ("FLOAT[]", "['0.0'::FLOAT]", "['-0.0'::FLOAT]")
                , ("DOUBLE[1]", "['0.0'::DOUBLE]", "['-0.0'::DOUBLE]")
                , ("STRUCT(x FLOAT[],y INT)", "{'x':['0.0'::FLOAT],'y':9}", "{'x':['-0.0'::FLOAT],'y':9}")
                , ("MAP(INT,DOUBLE)", "MAP([1],['0.0'::DOUBLE])", "MAP([1],['-0.0'::DOUBLE])")
                , ("UNION(x FLOAT,y INT)", "UNION_VALUE(x:='0.0'::FLOAT)", "UNION_VALUE(x:='-0.0'::FLOAT)")
                , ("VARIANT", "'0.0'::FLOAT::VARIANT", "'-0.0'::FLOAT::VARIANT")
                , ("STRUCT(x VARIANT)", "{'x':'0.0'::FLOAT::VARIANT}", "{'x':'-0.0'::FLOAT::VARIANT}")
                , ("INTERVAL", "INTERVAL '1 month'", "INTERVAL '30 days'")
                , ("INTERVAL[]", "[INTERVAL '1 day']", "[INTERVAL '24 hours']")
                ]
                \(ty, first, second) ->
                    forM_
                        [ "CREATE VIEW v AS SELECT DISTINCT a FROM t;"
                        , "CREATE VIEW v AS SELECT a FROM t ORDER BY g,a LIMIT 1;"
                        , "CREATE VIEW v AS SELECT a FROM t UNION SELECT NULL;"
                        ]
                        \definition ->
                            checkStoredPeerTailByExecution
                                DuckDB
                                ty
                                first
                                second
                                "UPDATE t SET k=20 WHERE k=1;"
                                [definition, "SELECT CAST(a AS VARCHAR) AS q FROM v ORDER BY q;"]
        , testCase "DuckDB signed zeros differ in DISTINCT, grouped output and extrema" $
            forM_
                [ "SELECT DISTINCT g,a FROM t;"
                , "SELECT g,a,COUNT(*) FROM t GROUP BY ALL;"
                , "SELECT MIN(a),MAX(a) FROM t;"
                , "SELECT COUNT(*) FROM t HAVING signbit(MIN(a));"
                ]
                (checkStoredPeerByExecution DuckDB "FLOAT" "'0.0'" "'-0.0'" "UPDATE t SET k=20 WHERE k=1;")
        , testCase "DuckDB window extrema retain signed zeros in values and QUALIFY" $
            forM_
                [ ["SELECT MIN(a) OVER () AS q FROM t ORDER BY q;"]
                ,
                    [ "CREATE VIEW v AS SELECT g FROM t QUALIFY signbit(MIN(a) OVER ());"
                    , "SELECT COUNT(*) FROM v;"
                    ]
                ,
                    [ "CREATE VIEW v AS SELECT MAX(a) OVER (PARTITION BY g) AS n FROM t QUALIFY signbit(n);"
                    , "SELECT EXISTS(SELECT 1 FROM v);"
                    ]
                ]
                ( checkStoredPeerTailByExecution
                    DuckDB
                    "FLOAT"
                    "'0.0'"
                    "'-0.0'"
                    "UPDATE t SET k=20 WHERE k=1;"
                )
        , testCase "DuckDB exact ranks and inferred histogram keys retain signed zeros" $
            forM_
                [ ["SELECT QUANTILE_DISC(a,0.0) AS q FROM t;"]
                , ["SELECT QUANTILE(a,0.0) AS q FROM t;"]
                , ["SELECT QUANTILE_CONT(a,0.0) OVER () AS q FROM t ORDER BY q;"]
                , ["SELECT MEDIAN(a) AS q FROM t;"]
                , ["SELECT CAST(QUANTILE_DISC(a,[0.0,0.5,1.0]) AS VARCHAR) AS q FROM t;"]
                , ["SELECT CAST(HISTOGRAM(a) AS VARCHAR) AS q FROM t;"]
                ,
                    [ "CREATE VIEW v AS SELECT QUANTILE_DISC(a,0.0) AS n FROM t HAVING signbit(n);"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS q;"
                    ]
                ]
                \queries -> do
                    let setup =
                            [ "CREATE TABLE t(k INT PRIMARY KEY,a FLOAT,spare INT);"
                            , "INSERT INTO t VALUES(1,'0.0',0),(2,'-0.0',0),(3,'1.0',0);"
                            ]
                        move = "UPDATE t SET k=20 WHERE k=1;"
                        input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                    checkNativeSlice
                        DuckDB
                        input
                        (BSC.unlines (setup ++ [move] ++ queries))
                        [4]
                        [(3, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB bounded MIN and MAX retain the representation of tied values" $ do
            let move = "UPDATE t SET k=20 WHERE k=1;"
            forM_
                [ ["SELECT CAST(MIN(a,1) AS VARCHAR) AS q FROM t;"]
                , ["SELECT CAST(MAX(a,2) OVER () AS VARCHAR) AS q FROM t ORDER BY q;"]
                ,
                    [ "CREATE VIEW v AS SELECT MIN(a,1) AS n FROM t HAVING CAST(n AS VARCHAR) = '[-0.0]';"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS q;"
                    ]
                ]
                (checkStoredPeerTailByExecution DuckDB "FLOAT" "'0.0'" "'-0.0'" move)
            checkStoredPeerTailByExecution
                DuckDB
                "VARCHAR"
                "'a'"
                "'A'"
                move
                ["SELECT CAST(MIN(a COLLATE NOCASE,1) AS VARCHAR) AS q FROM t;"]
        , testCase "DuckDB FILL interpolation observes ties beyond the current-row frame" $
            forM_
                [ ["SELECT id,FILL(a) OVER (ORDER BY x) AS n FROM t;"]
                , ["SELECT id,FILL(a) OVER (ORDER BY x ROWS CURRENT ROW) AS n FROM t;"]
                ,
                    [ "CREATE VIEW v AS SELECT id,FILL(a) OVER (ORDER BY x ROWS CURRENT ROW) AS n FROM t QUALIFY n>=3 AND id=3;"
                    , "SELECT COUNT(*) FROM v;"
                    ]
                ]
                \queries -> do
                    let setup =
                            [ "CREATE TABLE t(k INT PRIMARY KEY,id INT,x INT,a DOUBLE,spare INT);"
                            , "INSERT INTO t VALUES(1,1,0,1.0,0),(2,2,0,2.0,0),(3,3,1,NULL,0),(4,4,2,4.0,0);"
                            ]
                        move = "UPDATE t SET k=20 WHERE k=1;"
                        input = setup ++ [move, "UPDATE t SET spare=42 WHERE id<0;"] ++ queries
                    checkNativeSlice
                        DuckDB
                        input
                        (BSC.unlines (setup ++ [move] ++ queries))
                        [4]
                        [(3, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB approximate quantiles observe the input order of distinct values" $
            forM_
                [ ["SELECT APPROX_QUANTILE(a,0.503) AS q FROM t;"]
                , ["SELECT APPROX_QUANTILE(a,0.503) OVER () AS q FROM t ORDER BY q;"]
                , ["PIVOT t ON g USING APPROX_QUANTILE(a,0.503) GROUP BY p;"]
                ,
                    [ "CREATE VIEW v AS SELECT APPROX_QUANTILE(a,0.503) AS n FROM t HAVING n<515.0;"
                    , "SELECT COUNT(*) AS q FROM v;"
                    ]
                ]
                \queries -> do
                    let setup =
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,p INT,a DOUBLE,spare INT);"
                            , "INSERT INTO t SELECT i,0,0,i::DOUBLE+1.0,0 FROM range(1,1022) AS r(i);"
                            ]
                        move = "UPDATE t SET k=k+2042 WHERE k<=510;"
                        input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
                    checkNativeSlice
                        DuckDB
                        input
                        (BSC.unlines (setup ++ [move] ++ queries))
                        [4]
                        [(3, BSC.unlines (setup ++ queries))]
        , testCase "DuckDB ties in MODE observe physical input order" $
            forM_
                [ ["SELECT MODE(a) FILTER (WHERE g=0) AS answer FROM t;"]
                , ["SELECT MODE(a) OVER (PARTITION BY g) AS answer FROM t ORDER BY answer;"]
                , ["PIVOT t ON m USING MODE(a) GROUP BY g;"]
                ,
                    [ "CREATE VIEW v AS SELECT MODE(a) FILTER (WHERE g=0) AS n FROM t HAVING n=20;"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS answer;"
                    ]
                ]
                (checkStoredPeerTailByExecution DuckDB "INT" "10" "20" "UPDATE t SET k=20 WHERE k=1;")
        , testCase "DuckDB PIVOT retains signed-zero extrema and group keys" $
            forM_
                [ "PIVOT t ON m USING MIN(a) GROUP BY g;"
                , "PIVOT t ON m IN (0) USING MAX(a) GROUP BY g;"
                , "PIVOT t ON m USING COUNT(*) GROUP BY a;"
                ]
                (checkStoredPeerByExecution DuckDB "FLOAT" "'0.0'" "'-0.0'" "UPDATE t SET k=20 WHERE k=1;")
        , testCase "DuckDB set operations retain the selected signed zero" $
            forM_
                [ "SELECT a FROM t UNION SELECT NULL;"
                , "SELECT NULL AS a UNION BY NAME SELECT a FROM t;"
                , "SELECT a FROM t INTERSECT ALL SELECT 0.0;"
                , "SELECT a FROM t EXCEPT ALL SELECT 0.0;"
                ]
                (checkStoredPeerByExecution DuckDB "FLOAT" "'0.0'" "'-0.0'" "UPDATE t SET k=20 WHERE k=1;")
        , testCase "DuckDB view membership observes floating cancellation in HAVING" $ do
            let input =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE,spare INT);"
                    , "INSERT INTO t VALUES(1,1.0,0),(2,1e16,0),(3,-1e16,0);"
                    , "UPDATE t SET k=20 WHERE k=1;"
                    , "UPDATE t SET spare=42 WHERE k<0;"
                    , "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING SUM(a)>0;"
                    , "SELECT COUNT(*) AS answer FROM v;"
                    ]
            checkNativeSlice DuckDB input "SELECT 1::BIGINT AS answer;" [4] [(3, "SELECT 0::BIGINT AS answer;")]
        , testCase "DuckDB a view count observes row choice in direct QUALIFY" $
            forM_
                [ "CREATE VIEW v AS SELECT g FROM t QUALIFY ROW_NUMBER() OVER (ORDER BY g)=1 AND a=10;"
                , "CREATE VIEW v AS SELECT g FROM t WINDOW w AS (ORDER BY g) QUALIFY LAG(a) OVER w=10 AND a=20;"
                ]
                \definition -> do
                    let input =
                            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a INT,spare INT);"
                            , "INSERT INTO t VALUES(1,0,10,0),(2,0,20,0),(3,1,30,0);"
                            , "UPDATE t SET k=20 WHERE k=1;"
                            , "UPDATE t SET spare=42 WHERE a<0;"
                            , definition
                            , "SELECT COUNT(*) AS answer FROM v;"
                            ]
                    checkNativeSlice DuckDB input "SELECT 0::BIGINT AS answer;" [4] [(3, "SELECT 1::BIGINT AS answer;")]
        , testCase "DuckDB view membership observes a HAVING aggregate alias over an ungrouped source" $
            forM_ ["", ",n INT DEFAULT 1"] \shadow -> do
                let input =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE,spare INT" <> shadow <> ");"
                        , "INSERT INTO t(k,a,spare) VALUES(1,1.0,0),(2,1e16,0),(3,-1e16,0);"
                        , "UPDATE t SET k=20 WHERE k=1;"
                        , "UPDATE t SET spare=42 WHERE k<0;"
                        , "CREATE VIEW v AS SELECT SUM(a) AS n FROM t HAVING n>0;"
                        , "SELECT COUNT(*) AS answer FROM v;"
                        ]
                checkNativeSlice DuckDB input "SELECT 1::BIGINT AS answer;" [4] [(3, "SELECT 0::BIGINT AS answer;")]
        , testCase "DuckDB view existence observes a QUALIFY window alias" $ do
            let input =
                    [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a INT,spare INT);"
                    , "INSERT INTO t VALUES(1,0,10,0),(2,0,20,0),(3,1,30,0);"
                    , "UPDATE t SET k=20 WHERE k=1;"
                    , "UPDATE t SET spare=42 WHERE a<0;"
                    , "CREATE VIEW v AS SELECT g,ROW_NUMBER() OVER w AS n FROM t WINDOW w AS (ORDER BY g) QUALIFY n=1 AND a=10;"
                    , "SELECT EXISTS(SELECT 1 FROM v) AS answer;"
                    ]
            checkNativeSlice DuckDB input "SELECT FALSE AS answer;" [4] [(3, "SELECT TRUE AS answer;")]
        , testCase "DuckDB a view count observes the stored representative used by HAVING" $
            forM_ ["SELECT COUNT(*) FROM v;", "SELECT EXISTS(SELECT 1 FROM v);"] \consumer ->
                checkStoredPeerTailByExecution
                    DuckDB
                    "FLOAT"
                    "'0.0'"
                    "'-0.0'"
                    "UPDATE t SET k=20 WHERE k=1;"
                    [ "CREATE VIEW v AS SELECT COUNT(*) AS n FROM t HAVING signbit(MIN(a));"
                    , consumer
                    ]
        , testCase "DuckDB view existence observes an unshadowed HAVING output alias" $
            checkStoredPeerTailByExecution
                DuckDB
                "FLOAT"
                "'0.0'"
                "'-0.0'"
                "UPDATE t SET k=20 WHERE k=1;"
                [ "CREATE VIEW v AS SELECT MIN(a) AS n FROM t HAVING signbit(n);"
                , "SELECT EXISTS(SELECT 1 FROM v);"
                ]
        , testCase "DuckDB HAVING can use an aggregate alias over an ungrouped source column" $
            forM_
                [ "CREATE VIEW v AS SELECT MIN(a) AS g FROM t HAVING MAX(g)=0 AND signbit(g);"
                , "CREATE VIEW v AS SELECT MIN(a) AS m FROM t GROUP BY t.g HAVING signbit(m);"
                ]
                ( \definition ->
                    checkStoredPeerTailByExecution
                        DuckDB
                        "FLOAT"
                        "'0.0'"
                        "'-0.0'"
                        "UPDATE t SET k=20 WHERE k=1;"
                        [definition, "SELECT COUNT(*) FROM v;"]
                )
        , testCase "DuckDB sorted UNION ALL keeps signed zeros among complete sort peers" $
            forM_
                [ "SELECT g,a FROM t UNION ALL SELECT 9,NULL ORDER BY ALL LIMIT 1;"
                , "SELECT 9,NULL UNION ALL SELECT g,a FROM t ORDER BY 1,2 OFFSET 1;"
                ]
                (checkStoredPeerByExecution DuckDB "FLOAT" "'0.0'" "'-0.0'" "UPDATE t SET k=20 WHERE k=1;")
        , testCase "DuckDB ORDER BY ALL preserves non-binary projected peers" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL LIMIT 1;"
        , testCase "DuckDB repeated ORDER BY ALL preserves projected peers across query parentheses" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL DESC) ORDER BY ALL LIMIT 1;"
        , testCase "DuckDB a complete ordinal sort repeats an inner ORDER BY ALL" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1,2 LIMIT 1;"
        , testCase "DuckDB ORDER BY ALL repeats a complete named sort" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY a,g) ORDER BY ALL LIMIT 1;"
        , testCase "DuckDB a shorter outer sort preserves peers left by inner ORDER BY ALL" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY ALL) ORDER BY 1 OFFSET 1;"
        , testCase "DuckDB a shorter inner sort preserves peers left by a stronger explicit key" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a COLLATE NOCASE AS a FROM t ORDER BY 1) ORDER BY 1,2 LIMIT 1;"
        , testCase "DuckDB compound ORDER BY ALL observes a collation supplied by the other arm" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL SELECT 9,'fixed' COLLATE NOCASE ORDER BY ALL;"
        , testCase "DuckDB DISTINCT ON observes projected peers under ORDER BY ALL" $
            checkTiedCompoundByExecution
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT DISTINCT ON (g) g,a COLLATE NOCASE AS a FROM t ORDER BY ALL;"
        , testCase "DuckDB a named sort can repeat an explicitly qualified projected key" $
            checkOrderedPeerResult
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT q.a AS a,q.b AS b FROM t AS q ORDER BY q.a DESC) ORDER BY a;"
        , testCase "DuckDB a named sort can repeat an inner ordinal peer key" $
            checkOrderedPeerResult
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT a AS a,b AS b FROM t ORDER BY 1 DESC) ORDER BY a;"
        , testCase "DuckDB repeated ordinal sorts still expose the physical peer sequence" $
            checkOrderedPeerResult
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT a,b FROM t ORDER BY 1 DESC) ORDER BY 1;"
        , testCase "DuckDB observes the tied payload in a paged compound with a bare wrapper" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT g,a FROM t) UNION ALL SELECT 9,'fixed' ORDER BY 1 LIMIT 1;"
        , testCase "DuckDB compound pagination retains peers beside a separately paged arm" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION ALL (SELECT 9,'fixed' ORDER BY 1 LIMIT 1) ORDER BY 1 LIMIT 1;"
        , testCase "DuckDB set deduplication precedes a complete binary result order" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT g,a FROM t UNION (SELECT 9,'fixed' COLLATE NOCASE ORDER BY 1 LIMIT 1) ORDER BY g,a COLLATE \"C\" LIMIT 1;"
        , testCase "DuckDB complete inner binary order fixes a collated set representative" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise(x INT);"
                , "CREATE TABLE t(k INT PRIMARY KEY,a TEXT);"
                , "INSERT INTO t VALUES(1,'a'),(2,'A'),(3,'z');"
                , "UPDATE t SET k=20 WHERE k=1;"
                , "(SELECT a COLLATE NOCASE AS x FROM t ORDER BY a COLLATE \"C\") UNION (SELECT 'w') ORDER BY x COLLATE \"C\";"
                ]
                "SELECT x FROM (VALUES ('A'),('w'),('z')) v(x) ORDER BY x;"
                [1, 4]
                []
        , testCase "DuckDB a bare right set column can inherit a left collation" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "(SELECT 9 AS g,'fixed' COLLATE NOCASE AS a ORDER BY 1 LIMIT 1) UNION BY NAME (SELECT g,a FROM t ORDER BY 1) ORDER BY g,a COLLATE \"C\" LIMIT 1;"
        , testCase "DuckDB ordered pagination keeps a correlated scalar payload" $
            checkTiedScalarSubqueryPage DuckDB "UPDATE t SET k=20 WHERE k=1;"
        , testCase "DuckDB pagination preserves a computed value from tied rows" $
            checkTiedProjectedPage DuckDB "UPDATE t SET k=20 WHERE k=1;" "a||''" "'fixed'"
        , testCase "DuckDB keeps the comparison implied by a constant UNION ALL arm" $
            checkTiedUnionPage
                DuckDB
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT 9 AS g,UPPER('z' COLLATE NOCASE) AS a UNION ALL SELECT g,a FROM t ORDER BY 1,2 LIMIT 1;"
        , testCase "DuckDB pagination keeps row choice beside a pure constant expression" $
            checkTiedProjectedPage DuckDB "UPDATE t SET k=20 WHERE k=1;" "a" "UPPER('fixed')"
        , testCase "DuckDB SUM observes floating-point cancellation order" $
            checkDuckDBPhysicalMove
                [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE);"
                , "INSERT INTO t VALUES(1,1.0),(2,1e16),(3,-1e16);"
                ]
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT SUM(a) AS answer FROM t;"
        , testCase "DuckDB variance observes running accumulation order" $
            checkDuckDBPhysicalMove
                [ "CREATE TABLE t(k INT PRIMARY KEY,a DOUBLE);"
                , "INSERT INTO t VALUES(1,1e12),(2,1e12+1),(3,1e12+2),(4,1e12+8);"
                ]
                "UPDATE t SET k=20 WHERE k=1;"
                "SELECT VAR_POP(a) AS answer FROM t;"
        , testCase "DuckDB transaction rollback retains the committed value" $
            checkNativeSlice
                DuckDB
                [ "CREATE TABLE noise (x INT);"
                , "CREATE TABLE t (x INT);"
                , "INSERT INTO t VALUES (42);"
                , "BEGIN TRANSACTION;"
                , "UPDATE t SET x = 99;"
                , "ROLLBACK;"
                , "SELECT x AS answer FROM t;"
                ]
                "SELECT 42 AS answer;"
                [1]
                [(3, "SELECT 0 AS answer WHERE FALSE;")]
        ]

generatedNativeSliceChecks :: SQLDialect -> TestTree
generatedNativeSliceChecks dialect =
    testGroup
        "Generated native traces"
        ( [ testGroup
                "Consecutive transactions"
                [ testCase (show (dialect, keepFirst, keepSecond)) $
                    checkNativeSlice
                        dialect
                        (transactionInput keepFirst keepSecond)
                        (transactionResult keepFirst keepSecond)
                        [1]
                        []
                | keepFirst <- [False, True]
                , keepSecond <- [False, True]
                ]
          , testGroup
                "Primary key conflict after a transaction"
                [ testCase (show dialect) $
                    checkNativeConstraintSlice
                        dialect
                        [ noise
                        , "CREATE TABLE t (x INT PRIMARY KEY);"
                        , "BEGIN TRANSACTION;"
                        , "INSERT INTO t VALUES (1);"
                        , "COMMIT;"
                        , "INSERT INTO t VALUES (1);"
                        ]
                ]
          ]
            ++ ( if dialect == SQLite
                    then
                        [ testCase "SQLite cascade preserves the payload of surviving children" $
                            checkNativeSlice
                                SQLite
                                [ noise
                                , "PRAGMA foreign_keys = 1;"
                                , "CREATE TABLE parent (id INT PRIMARY KEY);"
                                , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE, payload INT);"
                                , "INSERT INTO parent VALUES (1), (2);"
                                , "INSERT INTO child VALUES (1, 0), (2, 0);"
                                , "UPDATE child SET payload = 42;"
                                , "DELETE FROM parent WHERE id = 1;"
                                , "SELECT payload FROM child;"
                                ]
                                "SELECT 42 AS payload;"
                                [1]
                                [(7, "SELECT 0 AS payload;")]
                        , testGroup
                            "SQLite savepoints with cascades and triggers"
                            [ testCase (show (reuseName, undoOuter, auditOnly)) $
                                checkNativeSlice
                                    SQLite
                                    (savepointInput reuseName undoOuter ++ [observer auditOnly])
                                    (savepointResult undoOuter auditOnly)
                                    [1]
                                    []
                            | (reuseName, undoOuter) <- [(False, False), (False, True), (True, False)]
                            , auditOnly <- [False, True]
                            ]
                        ]
                    else []
               )
        )
    where
        noise = "CREATE TABLE noise (x INT);"
        finish True = "COMMIT;"
        finish False = "ROLLBACK;"
        transactionInput keepFirst keepSecond =
            [ noise
            , "CREATE TABLE t (x INT PRIMARY KEY);"
            , "INSERT INTO t VALUES (1);"
            , "BEGIN TRANSACTION;"
            , "INSERT INTO t VALUES (2);"
            , finish keepFirst
            , "BEGIN TRANSACTION;"
            , "DELETE FROM t WHERE x = 1;"
            , "INSERT INTO t VALUES (3);"
            , finish keepSecond
            , "SELECT x FROM t ORDER BY x;"
            ]
        transactionResult keepFirst keepSecond =
            "WITH results(x) AS (VALUES (1), (2), (3)) SELECT x FROM results WHERE "
                <> BSC.intercalate
                    " OR "
                    (["x = 1" | not keepSecond] ++ ["x = 2" | keepFirst] ++ ["x = 3" | keepSecond])
                <> " ORDER BY x;"
        savepointInput reuseName undoOuter =
            [ noise
            , "PRAGMA foreign_keys = 1;"
            , "CREATE TABLE parent (id INT PRIMARY KEY);"
            , "CREATE TABLE child (id INT REFERENCES parent(id) ON DELETE CASCADE);"
            , "CREATE TABLE audit (id INT);"
            , "CREATE TRIGGER log_delete AFTER DELETE ON child BEGIN INSERT INTO audit VALUES (OLD.id); END;"
            , "INSERT INTO parent VALUES (1), (2);"
            , "INSERT INTO child VALUES (1), (2);"
            , "SAVEPOINT outer_sp;"
            , "DELETE FROM parent WHERE id = 1;"
            , "SAVEPOINT " <> inner <> ";"
            , "DELETE FROM parent WHERE id = 2;"
            , "ROLLBACK TO " <> (if undoOuter then "outer_sp" else inner) <> ";"
            ]
                ++ ["RELEASE " <> inner <> ";" | not undoOuter]
                ++ ["RELEASE outer_sp;"]
            where
                inner = if reuseName then "outer_sp" else "inner_sp"
        observer True = "SELECT id FROM audit ORDER BY id;"
        observer False =
            "SELECT 'audit' AS source, id FROM audit UNION ALL SELECT 'child', id FROM child UNION ALL SELECT 'parent', id FROM parent ORDER BY source, id;"
        savepointResult True True = "SELECT 0 AS id WHERE FALSE;"
        savepointResult False True = "SELECT 1 AS id;"
        savepointResult True False =
            "SELECT 'child' AS source, 1 AS id UNION ALL SELECT 'child', 2 UNION ALL SELECT 'parent', 1 UNION ALL SELECT 'parent', 2;"
        savepointResult False False =
            "SELECT 'audit' AS source, 1 AS id UNION ALL SELECT 'child', 2 UNION ALL SELECT 'parent', 2;"

sqliteForeignKeyBoundaryChecks :: TestTree
sqliteForeignKeyBoundaryChecks =
    testGroup
        "SQLite foreign-key PRAGMA transaction boundaries"
        [ testGroup
            label
            [ testCase "ignores disabling enforcement inside the transaction" $ do
                let input =
                        schema
                            ++ [ "PRAGMA foreign_keys = ON;"
                               , opener
                               , "PRAGMA main.foreign_keys(OFF);"
                               , deleteParent
                               , closer
                               , readChild
                               ]
                checkNativeSlice SQLite input emptyChild [1, 8] [(6, presentChild), (9, presentChild)]
                checkCascade input 9 True
            , testCase "ignored enable does not persist after the transaction" $ do
                let input = schema ++ [opener, "PRAGMA foreign_keys(YES);", closer, deleteParent, readChild]
                checkNativeSlice SQLite input presentChild [1, 7, 9] [(5, emptyChild)]
                checkCascade input 9 False
            , testCase "enabling after the transaction retains the exit boundary" $ do
                let input =
                        schema
                            ++ [opener, "PRAGMA foreign_keys = 0;", closer, "PRAGMA foreign_keys = 1;", deleteParent, readChild]
                checkNativeSlice SQLite input emptyChild [1, 7] [(8, presentChild), (9, presentChild)]
                checkCascade input 10 True
            ]
        | (label, opener, closer) <-
            [ ("BEGIN", "BEGIN;", "COMMIT;")
            , ("outer SAVEPOINT", "SAVEPOINT s;", "RELEASE s;")
            ]
        ]
    where
        schema =
            [ "CREATE TABLE noise (x INT);"
            , "CREATE TABLE parent (id INT PRIMARY KEY);"
            , "CREATE TABLE child (pid INT REFERENCES parent(id) ON DELETE CASCADE);"
            , "INSERT INTO parent VALUES (42);"
            , "INSERT INTO child VALUES (42);"
            ]
        deleteParent = "DELETE FROM parent WHERE id = 42;"
        readChild = "SELECT pid AS answer FROM child;"
        presentChild = "SELECT 42 AS answer;"
        emptyChild = "SELECT 0 AS answer WHERE 0;"
        checkCascade input sid expected = do
            parsed <-
                parseSQL (defaultParseOptions SQLite) (BSC.unlines input) >>= either (assertFailure . show) pure
            let cascades = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            assertEqual
                "cascade diagnostics agree with enforcement"
                expected
                (Map.member (StatementId sid) cascades)

checkDuckDistinctSetPage :: ByteString -> ByteString -> IO ()
checkDuckDistinctSetPage operator rightValues =
    checkNativeSlice
        DuckDB
        [ "CREATE TABLE noise(x INT);"
        , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
        , "CREATE TABLE u(g INT,a TEXT);"
        , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
        , "INSERT INTO u VALUES " <> rightValues <> ";"
        , "UPDATE t SET k=20 WHERE k=1;"
        , "SELECT g,a FROM t " <> operator <> " SELECT g,a FROM u ORDER BY 1 LIMIT 1;"
        ]
        "SELECT 0 AS g,'A' AS a;"
        [1]
        [(6, "SELECT 0 AS g,'a' AS a;")]

checkStoredPeerByExecution ::
    SQLDialect -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> IO ()
checkStoredPeerByExecution dialect ty first second move query =
    checkStoredPeerTailByExecution dialect ty first second move [query]

checkStoredPeerTailByExecution ::
    SQLDialect -> ByteString -> ByteString -> ByteString -> ByteString -> [ByteString] -> IO ()
checkStoredPeerTailByExecution dialect ty first second move queries =
    let setup =
            [ "CREATE TABLE t(k INT PRIMARY KEY,g INT,a " <> ty <> ",spare INT,m INT DEFAULT 0);"
            , "INSERT INTO t(k,g,a,spare) VALUES(1,0," <> first <> ",0),(2,0," <> second <> ",0);"
            ]
        reference = setup ++ [move] ++ queries
        input = setup ++ [move, "UPDATE t SET spare=42 WHERE k<0;"] ++ queries
     in checkNativeSlice dialect input (BSC.unlines reference) [4] [(3, BSC.unlines (setup ++ queries))]

checkTiedCompoundByExecution :: SQLDialect -> ByteString -> ByteString -> IO ()
checkTiedCompoundByExecution dialect move query =
    let setup =
            [ "CREATE TABLE noise(x INT);"
            , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
            , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
            ]
        input = setup ++ [move, query]
     in checkNativeSlice dialect input (BSC.unlines input) [1] [(4, BSC.unlines (setup ++ [query]))]

checkTiedUnionPage :: SQLDialect -> ByteString -> ByteString -> IO ()
checkTiedUnionPage dialect move query =
    checkNativeSlice
        dialect
        [ "CREATE TABLE noise(x INT);"
        , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
        , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
        , move
        , query
        ]
        "SELECT 0 AS g,'A' AS a;"
        [1]
        [(4, "SELECT 0 AS g,'a' AS a;")]

checkStandaloneOrderedPeers :: SQLDialect -> ByteString -> IO ()
checkStandaloneOrderedPeers dialect move =
    checkOrderedPeerResult dialect move "SELECT a,b FROM t ORDER BY a;"

checkOrderedPeerResult :: SQLDialect -> ByteString -> ByteString -> IO ()
checkOrderedPeerResult dialect move query =
    checkNativeSlice
        dialect
        [ "CREATE TABLE noise(x INT);"
        , "CREATE TABLE t(k INT PRIMARY KEY,a INT,b TEXT);"
        , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
        , move
        , query
        ]
        "SELECT a,b FROM (SELECT 1 AS p,0 AS a,'A' AS b UNION ALL SELECT 2,0,'a' UNION ALL SELECT 3,1,'z') ORDER BY p;"
        [1]
        [
            ( 4
            , "SELECT a,b FROM (SELECT 1 AS p,0 AS a,'a' AS b UNION ALL SELECT 2,0,'A' UNION ALL SELECT 3,1,'z') ORDER BY p;"
            )
        ]

checkTiedScalarSubqueryPage :: SQLDialect -> ByteString -> IO ()
checkTiedScalarSubqueryPage dialect move =
    checkNativeSlice
        dialect
        [ "CREATE TABLE noise(x INT);"
        , "CREATE TABLE t(k INT PRIMARY KEY,a TEXT,b TEXT);"
        , "INSERT INTO t VALUES(1,'same','a'),(2,'same','A');"
        , move
        , "SELECT a,(SELECT b) AS payload FROM t ORDER BY a LIMIT 1;"
        ]
        "SELECT 'same' AS a,'A' AS payload;"
        [1]
        [(4, "SELECT 'same' AS a,'a' AS payload;")]

checkTiedProjectedPage :: SQLDialect -> ByteString -> ByteString -> ByteString -> IO ()
checkTiedProjectedPage dialect move payload fixed =
    checkNativeSlice
        dialect
        [ "CREATE TABLE noise(x INT);"
        , "CREATE TABLE t(k INT PRIMARY KEY,g INT,a TEXT);"
        , "INSERT INTO t VALUES(1,0,'a'),(2,0,'A'),(3,1,'z');"
        , move
        , "SELECT " <> payload <> " AS q," <> fixed <> " AS label FROM t ORDER BY g LIMIT 1;"
        ]
        ("SELECT 'A' AS q," <> fixed <> " AS label;")
        [1]
        [(4, "SELECT 'a' AS q," <> fixed <> " AS label;")]

checkDuckDBPhysicalMove :: [ByteString] -> ByteString -> ByteString -> IO ()
checkDuckDBPhysicalMove setup move query =
    let prefix = "CREATE TABLE noise(x INT);" : setup
        input = prefix ++ [move, query]
     in checkNativeSlice
            DuckDB
            input
            (BSC.unlines input)
            [1]
            [(length prefix + 1, BSC.unlines (prefix ++ [query]))]

checkDuplicateColumnError :: SQLDialect -> T.Text -> IO ()
checkDuplicateColumnError dialect diagnostic = do
    let input =
            [ "CREATE TABLE t(k INT);"
            , "ALTER TABLE t ADD COLUMN k FLOAT;"
            , "SELECT 42;"
            ]
        check sql = case dialect of
            DuckDB -> checkDuckDBError diagnostic sql
            _ -> checkSQLiteError diagnostic sql
    (retained, render) <- nativeSlice dialect input
    assertBool "retain the rejected ADD" (Set.member (StatementId 2) retained)
    check (BSC.unlines input)
    check (render retained)

checkDuckDBError :: T.Text -> ByteString -> IO ()
checkDuckDBError diagnostic sql = do
    outcome <- executeDuckDBCandidateDetailedTimeout 5000000 sql
    case outcome of
        Left (DuckDBExecutionError msg) | T.isInfixOf diagnostic msg -> pure ()
        _ ->
            assertFailure (BSC.unpack sql <> "\nExpected " <> T.unpack diagnostic <> ", got " <> show outcome)

checkSQLiteError :: T.Text -> ByteString -> IO ()
checkSQLiteError diagnostic sql = do
    outcome <- executeSqliteCandidateDetailedTimeout 5000000 sql
    case outcome of
        Left (SqliteExecutionError msg) | diagnostic `T.isInfixOf` msg -> pure ()
        _ ->
            assertFailure (BSC.unpack sql <> "\nExpected " <> T.unpack diagnostic <> ", got " <> show outcome)

-- The native APIs currently expose execution errors as text. Match the
-- constraint diagnostic locally so an unrelated SQL error cannot pass.
checkNativeConstraintSlice :: SQLDialect -> [ByteString] -> IO ()
checkNativeConstraintSlice dialect input = do
    (retained, render) <- nativeSlice dialect input
    assertBool "irrelevant statement retained" (Set.notMember (StatementId 1) retained)
    checkConflict (BSC.unlines input)
    checkConflict (render retained)
    where
        checkConflict sql = do
            conflict <-
                case dialect of
                    DuckDB -> do
                        outcome <- executeDuckDBCandidateDetailedTimeout 5000000 sql
                        pure $ case outcome of
                            Left (DuckDBExecutionError msg) | "Duplicate key" `T.isInfixOf` msg -> Right ()
                            _ -> Left (show outcome)
                    _ -> do
                        outcome <- executeSqliteCandidateDetailedTimeout 5000000 sql
                        pure $ case outcome of
                            Left (SqliteExecutionError msg) | "UNIQUE constraint failed: t.x" `T.isInfixOf` msg -> Right ()
                            _ -> Left (show outcome)
            either
                (assertFailure . ((BSC.unpack sql <> "\nExpected a primary key conflict, got ") <>))
                pure
                conflict

nativeSlice ::
    SQLDialect -> [ByteString] -> IO (Set.Set StatementId, Set.Set StatementId -> ByteString)
nativeSlice dialect input = do
    let sql = BSC.unlines input
    parsed <- parseSQL (defaultParseOptions dialect) sql >>= either (assertFailure . show) pure
    let units = parsedUnits parsed
        statements = map unitStatement units
        graph = analyzeStatements (parsedInitialSession parsed) units
        retained = backwardSlice (StatementId (length input)) graph
    assertEqual "the frontend recognizes every fixture statement" (length input) (length statements)
    pure (retained, cutRemovedStatementIds sql statements)

checkNativeSlice ::
    SQLDialect -> [ByteString] -> ByteString -> [Int] -> [(Int, ByteString)] -> IO ()
checkNativeSlice dialect input reference irrelevant omissions = do
    let sql = BSC.unlines input
        micros = 5000000
        prepare expected =
            case dialect of
                DuckDB ->
                    fmap (duckdbContractOracleTimeout micros) <$> generateDuckDBContractTimeout micros expected
                _ ->
                    fmap (sqliteContractOracleTimeout micros) <$> generateSqliteContractTimeout micros expected
        checkResult oracle label candidate = do
            verdict <- oracle candidate
            assertEqual (label <> ": " <> BSC.unpack candidate) OracleAccepted verdict
    oracle <- prepare reference >>= either (assertFailure . show) pure
    (retained, render) <- nativeSlice dialect input
    checkResult oracle "original result" sql
    mapM_
        ( \sid ->
            assertBool
                ("irrelevant statement retained: " <> show sid)
                (Set.notMember (StatementId sid) retained)
        )
        irrelevant
    checkResult oracle "raw backward slice result" (render retained)
    mapM_
        ( \(sid, expected) -> do
            let omitted = StatementId sid
                candidate = render (Set.delete omitted retained)
            assertBool ("necessary statement omitted: " <> show sid) (Set.member omitted retained)
            different <- prepare expected >>= either (assertFailure . show) pure
            checkResult different ("omitting statement " <> show sid <> " changes the result") candidate
            verdict <- oracle candidate
            assertEqual "the original result contract detects the missing dependency" OracleRejected verdict
        )
        omissions
