{-# LANGUAGE OverloadedStrings #-}

-- | Six-engine live semantic alignment & backward-slice equivalence checks.
module SemanticAlignmentChecks (tests, engineTests) where

import Control.Monad (forM_, when, (<=<), (>=>))
import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import ExtraEngineOracles (
    ExtraOracles (..),
    MysqlServer,
    clickhouseLocalQuery,
    mysqlClientExecIsolated,
 )
import JoinContractFixtures qualified as Join
import Occam.Core (
    BarrierReason (
        DuckDBSampleOrderBarrier,
        ExecutableCommentBarrier,
        MariaDBRowCountBarrier,
        UnknownAlterBarrier,
        UnknownMySQLPipesModeBarrier,
        UnknownTriggerBarrier,
        UnmodeledMergeEngineSourcesBarrier,
        UnmodeledSequenceOwnershipBarrier,
        UnmodeledStorageEngineRollbackBarrier
    ),
    BarrierScope (..),
    BeginPolicy (..),
    CatalogOp (..),
    ColumnDef (columnNotNull),
    Constraint (PrimaryKeyConstraint),
    DeleteScope (..),
    Ident (..),
    ReadFact (readColumns, readMode, readSource),
    ReadMode (ReadData, ReadMariaDBSystemTime, ReadMySQLTableAccess, ReadPositionalInput, ReadSchema),
    RenameOp (..),
    ScopedBarrier (barrierReason, barrierScope),
    SemanticFacts (..),
    SequenceWrite (..),
    SessionEffect (SetSqliteRecursiveTriggers),
    Statement (stmtRaw),
    StatementId (..),
    TableDef (tableColumns, tableConstraints),
    TriggerBody (TriggerInline, TriggerOpaque),
    TriggerCreateMode (SkipNamedTrigger, SkipTriggerOnSameTable),
    TriggerDef (triggerBody, triggerCreateMode, triggerEvents),
    TriggerEvent (TriggerUpdate),
    TruncateBehavior (TruncateCascade),
    TruncateIdentity (RestartIdentity),
    UpdateScope (..),
    ViewDef (viewColumnLineage, viewSources),
    WriteKind (..),
    dataWriteColumns,
    dataWriteKind,
    dataWriteReads,
    dataWriteTarget,
    dataWriteUnqualifiedColumns,
    nameRefName,
    nameText,
    tableLikeReads,
 )
import Occam.Dependency (
    DependencyGraph (..),
    analyzeStatements,
    cascadeWrites,
 )
import Occam.Facts (ParserEdit (..), StatementFacts (..), StatementUnit (..))
import Occam.Frontend.Pipeline (parseFrontend)
import Occam.Oracle.Sqlite (executeSqliteCandidate)
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    SemanticsProfile (..),
    defaultParseOptions,
    dialectProfile,
    dialectSemantics,
 )
import Occam.Slicer (backwardSliceFast)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import TestSupport (executeDuckDBFixture)

tests :: TestTree
tests =
    testGroup
        "Multi-engine semantic alignment"
        [ catalogSourceTests
        , catalogHistoryTests
        , temporaryIndexTests
        , viewNameTests
        , viewOperandTests
        , viewBoundTests
        , viewKeyTests
        , sqliteSemanticTests
        , postgresSemanticTests
        , postgresRowsFromModelTests
        , postgresLateralSourceModelTests
        , mariadbCycleRestrictModelTests
        , mariaSystemTimeModelTests
        , mariaDeleteHistoryModelTests
        , mysqlFamilyTemporaryRollbackTests
        , mysqlFamilyEngineRollbackTests
        , mysqlFamilyExecutableCommentTests
        , mysqlFamilyTriggerHeaderTests
        , mysqlFamilyPipesModeTests
        , testCase "type release retains the definition that made DROP legal" $ do
            let check dialect sql expected = do
                    (_, graph, deps, _) <- parseAndSlice dialect (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only matching type releases participate" expected (IntSet.toList deps)
                first =
                    [ "CREATE TYPE q AS ENUM('abc');"
                    , "CREATE TABLE observed(k VARCHAR);"
                    , "CREATE TABLE a(i q);"
                    , "INSERT INTO a VALUES ('abc');"
                    , "INSERT INTO observed SELECT CAST(i AS VARCHAR) FROM a;"
                    ]
                later =
                    [ "CREATE TYPE q AS ENUM('xyz');"
                    , "CREATE TABLE b(y q);"
                    , "INSERT INTO b VALUES ('xyz');"
                    , "SELECT k,y FROM observed,b;"
                    ]
                row =
                    [ "CREATE TABLE q(y VARCHAR);"
                    , "INSERT INTO q VALUES ('xyz');"
                    , "SELECT k,y FROM observed,q;"
                    ]
            forM_ [PostgreSQL, DuckDB] $ \dialect -> do
                check dialect (first ++ ["DROP TABLE a;", "DROP TYPE q;"] ++ later) [1 .. 11]
                check dialect (first ++ ["DROP TYPE q CASCADE;"] ++ later) [1 .. 10]
                check
                    dialect
                    (first ++ ["DROP TYPE q CASCADE;"] ++ row)
                    (if dialect == PostgreSQL then [1 .. 9] else [1 .. 5] ++ [7 .. 9])
            let oldRow =
                    [ "CREATE TABLE q(i INT);"
                    , "INSERT INTO q VALUES (3);"
                    , "CREATE TABLE observed(k INT);"
                    , "INSERT INTO observed SELECT i FROM q;"
                    , "DROP TABLE q;"
                    ]
            check PostgreSQL (oldRow ++ later) [1 .. 9]
            check DuckDB (oldRow ++ later) ([1 .. 4] ++ [6 .. 9])
        , testCase "PostgreSQL row types read the relation shape without its rows" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only the bound row shape" expected (IntSet.toList deps)
            check ["CREATE TABLE q(k INT);", "INSERT INTO q VALUES(3);", "SELECT '(17)'::q;"] [1, 3]
            check
                [ "CREATE TABLE t(k INT);"
                , "INSERT INTO t VALUES(3);"
                , "CREATE VIEW q AS SELECT k FROM t;"
                , "SELECT CAST('(17)' AS public.q);"
                ]
                [1, 3, 4]
            check ["CREATE DOMAIN q AS TEXT;", "CREATE TEMP TABLE q(k INT);", "SELECT '(17)'::q;"] [2, 3]
            check
                ["CREATE DOMAIN q AS TEXT;", "CREATE TEMP TABLE q(k INT);", "SELECT 'hello'::public.q;"]
                [1, 3]
        , testCase "PostgreSQL nested row types follow ALTER and rename" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "live type, not the old spelling" expected (IntSet.toList deps)
            check
                [ "CREATE TABLE q(k INT);"
                , "CREATE TABLE sink(x q);"
                , "ALTER TABLE q RENAME TO r;"
                , "CREATE TABLE q(spare INT);"
                , "ALTER TABLE r ADD COLUMN b INT;"
                , "INSERT INTO sink VALUES('(17,4)');"
                , "SELECT x FROM sink;"
                ]
                [1, 2, 3, 5, 6, 7]
            check
                [ "CREATE TABLE q(k INT);"
                , "CREATE DOMAIN wrapper AS q;"
                , "ALTER TABLE q ADD COLUMN b INT;"
                , "SELECT CAST('(17,4)' AS wrapper);"
                ]
                [1, 2, 3, 4]
        , testCase "PostgreSQL row type drops reach dependent columns and domains" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only dependent objects" expected (IntSet.toList deps)
            check
                [ "CREATE TABLE q(i INT);"
                , "CREATE TABLE sink(k INT,x q);"
                , "CREATE TABLE spare(k INT);"
                , "DROP TABLE q CASCADE;"
                , "SELECT * FROM sink;"
                ]
                [1, 2, 4, 5]
            check
                [ "CREATE SCHEMA s;"
                , "CREATE TABLE s.q(i INT);"
                , "CREATE DOMAIN wrapper AS s.q;"
                , "CREATE TABLE sink(k INT,x wrapper);"
                , "DROP SCHEMA s CASCADE;"
                , "SELECT * FROM sink;"
                ]
                [1, 2, 3, 4, 5, 6]
            check
                [ "CREATE TABLE q(i INT);"
                , "CREATE TABLE sink(k INT,x q);"
                , "CREATE TABLE obs AS SELECT k FROM sink;"
                , "ALTER TABLE sink DROP COLUMN x;"
                , "DROP TABLE q RESTRICT;"
                , "CREATE TYPE q AS ENUM('a');"
                , "SELECT k, 'a'::q FROM obs;"
                ]
                [1, 2, 3, 4, 5, 6, 7]
        , testCase "PostgreSQL row type cascade drops a DEFAULT or CHECK without erasing the column type" $ do
            forM_
                [ ["CREATE TABLE sink(k e DEFAULT ((NULL::q)::text)::e);"]
                , ["CREATE TABLE sink(k e CHECK ((NULL::q) IS NULL));"]
                , ["CREATE TABLE sink(k e);", "ALTER TABLE sink ALTER COLUMN k SET DEFAULT ((NULL::q)::text)::e;"]
                ]
                $ \definition -> do
                    let sql =
                            ["CREATE TYPE e AS ENUM('a');", "CREATE TABLE q(i INT);"]
                                ++ definition
                                ++ [ "DROP TABLE q CASCADE;"
                                   , "ALTER TYPE e ADD VALUE 'b';"
                                   , "INSERT INTO sink(k) VALUES('b');"
                                   , "SELECT k FROM sink;"
                                   ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "the surviving column still uses e" [1 .. length sql] (IntSet.toList deps)
        , testCase "PostgreSQL row type in USING binds once, not as the new column type" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TYPE e AS ENUM('a');"
                        , "CREATE TABLE q(i INT);"
                        , "CREATE TABLE sink(k e);"
                        , "ALTER TABLE sink ALTER COLUMN k TYPE e USING ((NULL::q)::text)::e;"
                        , "DROP TABLE q CASCADE;"
                        , "ALTER TYPE e ADD VALUE 'b';"
                        , "INSERT INTO sink(k) VALUES('b');"
                        , "SELECT k FROM sink;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual
                "keep the cast owner and the live enum, not the unrelated drop"
                [1, 2, 3, 4, 6, 7, 8]
                (IntSet.toList deps)
        , testCase "PostgreSQL row type cascade into an explicit composite fences" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE q(i INT);"
                        , "CREATE TYPE wrapper AS (x q);"
                        , "DROP TABLE q CASCADE;"
                        , "SELECT NULL::wrapper;"
                        ]
            (_, graph, _, _) <- parseAndSlice PostgreSQL sql 4
            assertBool "an attribute can disappear without dropping its owner" (graphHasGlobalBarrier graph)
        , testCase "PostgreSQL skipped schema binds types, domains and row shapes, not unrelated rows" $ do
            forM_ ["missing", "\"$user\""] $ \first ->
                forM_
                    [ ("CREATE TYPE m AS ENUM ('z');", "SELECT 'z'::public.m;")
                    , ("CREATE DOMAIN m AS INTEGER;", "SELECT 7::public.m;")
                    , ("CREATE TABLE m(k INT);", "SELECT (ROW(42)::public.m).k;")
                    , ("CREATE VIEW m AS SELECT 42 AS k;", "SELECT (ROW(42)::public.m).k;")
                    ]
                    $ \(definition, query) -> do
                        let sql =
                                BSC.unlines
                                    ["SET search_path TO " <> first <> ",public;", definition, "CREATE TABLE spare(x INT);", query]
                        (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                        assertBool "unambiguous type read" (not (graphHasGlobalBarrier graph))
                        assertEqual "retain only the defining object and path" [1, 2, 4] (IntSet.toList deps)
        , testCase "PostgreSQL prior type candidates compete across enum, domain and row slots" $ do
            forM_
                [ ("CREATE TYPE m AS ENUM ('z');", "CREATE DOMAIN a.m AS INTEGER;", "SELECT 'z'::m;")
                , ("CREATE DOMAIN m AS INTEGER;", "CREATE TABLE a.m(x INT);", "SELECT 7::m;")
                , ("CREATE TABLE m(k INT);", "CREATE TYPE a.m AS ENUM ('z');", "SELECT (ROW(42)::m).k;")
                ]
                $ \(earlier, later, query) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE SCHEMA a;"
                                , "SET search_path TO missing,public;"
                                , earlier
                                , later
                                , "SET search_path TO public,a;"
                                , query
                                ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
                    assertBool "read alternatives, do not fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "retain both possible definitions" [1 .. 6] (IntSet.toList deps)
        , testCase "PostgreSQL type slots can be reused by a new row type or enum" $ do
            forM_
                [ ("CREATE TYPE m AS ENUM ('x');", "CREATE TABLE missing.m(k INT);", "SELECT (ROW(42)::missing.m).k;")
                , ("CREATE TABLE m(k INT);", "CREATE TYPE missing.m AS ENUM ('x');", "SELECT (ROW(42)::public.m).k;")
                ]
                $ \(prior, later, query) -> do
                    let sql = BSC.unlines ["SET search_path TO missing,public;", prior, "CREATE SCHEMA missing;", later, query]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                    assertBool "fence provisional cross-kind reuse" (graphHasGlobalBarrier graph)
                    assertEqual "retain both physical objects" [1 .. 5] (IntSet.toList deps)
        , testCase "PostgreSQL a provisional type release cannot erase an earlier cast" $ do
            forM_ ["DROP TYPE public.m;", "ALTER TYPE public.m RENAME TO saved;"] $ \release -> do
                let sql =
                        BSC.unlines
                            [ "SET search_path TO missing,public;"
                            , "CREATE TYPE m AS ENUM ('x');"
                            , "CREATE TABLE public.t AS SELECT 'x'::m::text AS k;"
                            , release
                            , "CREATE TYPE public.m AS ENUM ('y');"
                            , "SELECT k, 'y'::public.m FROM public.t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
                assertBool "fence provisional release" (graphHasGlobalBarrier graph)
                assertEqual "retain previous definition and release" [1 .. 6] (IntSet.toList deps)
        , testCase "PostgreSQL sequence reads follow skipped creation schemas" $ do
            forM_
                [["SELECT last_value FROM public.s;"], ["SET search_path=public;", "SELECT last_value FROM s;"]]
                $ \query -> do
                    let sql =
                            [ "SET search_path=missing, public;"
                            , "CREATE SEQUENCE s START 7;"
                            , "CREATE SEQUENCE public.unrelated;"
                            ]
                                ++ query
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "simple sequence read is precise" (not (graphHasGlobalBarrier graph))
                    assertBool "retain sequence, not its neighbor" (IntSet.member 2 deps && not (IntSet.member 3 deps))
        , testCase "PostgreSQL sequence alternatives are scoped and transactional" $ do
            let check sql expected = do
                    (_, graph, deps, _) <-
                        parseAndSlice PostgreSQL (BSC.unlines ("SET search_path=missing,public;" : sql)) (1 + length sql)
                    assertBool "no uncertain owner touched" (not (graphHasGlobalBarrier graph))
                    assertEqual "keep only the selected sequence and its schema" expected (IntSet.toList deps)
            check
                [ "CREATE SEQUENCE s;"
                , "CREATE SCHEMA b;"
                , "DROP SCHEMA b CASCADE;"
                , "SELECT last_value FROM public.s;"
                ]
                [1, 2, 5]
            check
                ["CREATE SEQUENCE s;", "CREATE SCHEMA b;", "CREATE SEQUENCE b.s;", "SELECT last_value FROM b.s;"]
                [1, 3, 4, 5]
            check
                [ "BEGIN;"
                , "CREATE SEQUENCE s;"
                , "ROLLBACK;"
                , "CREATE SEQUENCE public.s;"
                , "DROP SCHEMA IF EXISTS missing CASCADE;"
                , "SELECT last_value FROM public.s;"
                ]
                [1, 5, 7]
        , testCase "PostgreSQL provisional sequence releases and name reuse cannot erase old state" $ do
            forM_
                [ ["DROP SEQUENCE public.s;", "CREATE SEQUENCE public.s;"]
                , ["CREATE SCHEMA missing;", "CREATE SEQUENCE s;"]
                , ["CREATE TABLE IF NOT EXISTS public.s (k int);"]
                ]
                $ \mutation -> do
                    let sql =
                            ["SET search_path=missing,public;", "CREATE SEQUENCE s START 7;"]
                                ++ mutation
                                ++ ["SELECT last_value FROM public.s;"]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "uncertain sequence identity" (graphHasGlobalBarrier graph)
                    assertEqual "retain the release or both possible owners" [1 .. length sql] (IntSet.toList deps)
        , testCase "PostgreSQL DROP SCHEMA cannot discard objects with provisional owners" $ do
            forM_
                [ ("CREATE TABLE m(k int);", "SELECT k FROM public.m;")
                , ("CREATE VIEW m AS SELECT 7 AS k;", "SELECT k FROM public.m;")
                , ("CREATE SEQUENCE m START 7;", "SELECT last_value FROM public.m;")
                , ("CREATE TYPE m AS ENUM ('ok');", "SELECT 'ok'::public.m;")
                , ("CREATE DOMAIN m AS int;", "SELECT 7::public.m;")
                ]
                $ \(decl, query) -> do
                    let sql = ["SET search_path=missing, public;", decl, "DROP SCHEMA IF EXISTS missing CASCADE;", query]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) 4
                    assertBool "ambiguous schema mutation" (graphHasGlobalBarrier graph)
                    assertEqual "schema might not contain the object" [1 .. 4] (IntSet.toList deps)
        , testCase "PostgreSQL sequences do not occupy scalar type names" $ do
            forM_
                [
                    ( "CREATE SEQUENCE s START 7;"
                    , "CREATE TYPE missing.s AS ENUM ('k');"
                    , "SELECT last_value, 'k'::missing.s FROM public.s;"
                    )
                ,
                    ( "CREATE DOMAIN s AS int;"
                    , "CREATE SEQUENCE missing.s START 7;"
                    , "SELECT last_value, 8::public.s FROM missing.s;"
                    )
                ]
                $ \(prior, later, query) -> do
                    let sql = ["SET search_path=missing,public;", prior, "CREATE SCHEMA missing;", later, query]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) 5
                    assertBool "no false cross-namespace collision" (not (graphHasGlobalBarrier graph))
                    assertEqual "retain sequence and scalar type" [1 .. 5] (IntSet.toList deps)
        , testCase "PostgreSQL DROP INDEX keeps a unique-key release across a skipped schema" $ do
            let start =
                    [ "SET search_path=missing,public;"
                    , "CREATE TABLE t(k int);"
                    , "CREATE UNIQUE INDEX ix ON t(k);"
                    , "INSERT INTO t VALUES(1);"
                    ]
            forM_
                [ ["DROP INDEX public.ix;"]
                , ["SET search_path=public;", "DROP INDEX ix;"]
                , ["DROP INDEX IF EXISTS public.ix;"]
                ]
                $ \release -> do
                    let sql = start ++ release ++ ["INSERT INTO t VALUES(1);", "SELECT k FROM t;"]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "uncertain release" (graphHasGlobalBarrier graph)
                    assertEqual "keep the release and both one-row writes" [1 .. length sql] (IntSet.toList deps)
        , testCase "PostgreSQL a later schema cannot steal a provisional unique index" $ do
            let sql =
                    BSC.unlines
                        [ "SET search_path=missing,public;"
                        , "CREATE TABLE t(k int);"
                        , "CREATE UNIQUE INDEX ix ON t(k);"
                        , "CREATE SCHEMA missing;"
                        , "CREATE TABLE missing.u(k int);"
                        , "CREATE INDEX ix ON missing.u(k);"
                        , "INSERT INTO t VALUES(1),(1) ON CONFLICT DO NOTHING;"
                        , "SELECT k FROM t;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "provisional index reuse" (graphHasGlobalBarrier graph)
            assertEqual "keep both physical indexes" [1 .. 8] (IntSet.toList deps)
        , testCase "PostgreSQL exact index owners precede later possible aliases" $ do
            forM_ ["DROP INDEX b.ix;", "DROP INDEX ix;"] $ \release -> do
                let sql =
                        BSC.unlines
                            [ "SET search_path=missing,public;"
                            , "CREATE TABLE t(k int);"
                            , "CREATE UNIQUE INDEX ix ON t(k);"
                            , "CREATE SCHEMA b;"
                            , "CREATE TABLE b.u(k int);"
                            , "CREATE UNIQUE INDEX ix ON b.u(k);"
                            , "SET search_path=b,public;"
                            , release
                            , "INSERT INTO b.u VALUES(1),(1);"
                            , "SELECT k FROM b.u;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 10
                assertBool "exact release" (not (graphHasGlobalBarrier graph))
                assertBool "keep only the selected table's index" (IntSet.member 8 deps && IntSet.notMember 3 deps)
        , testCase "PostgreSQL type path looks up enums and domains together" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "search path and qualified references differ" expected (IntSet.toList deps)
            forM_
                [ ("CREATE TYPE s.q AS ENUM('abc');", "CREATE DOMAIN public.q AS VARCHAR;")
                , ("CREATE DOMAIN s.q AS VARCHAR;", "CREATE TYPE public.q AS ENUM('xyz');")
                ]
                $ \(first, second) -> do
                    let prefix = ["CREATE SCHEMA s;", first, second, "SET search_path=s,public;"]
                    check (prefix ++ ["SELECT CAST('abc' AS q);"]) [1, 2, 4, 5]
                    let copied =
                            prefix
                                ++ [ "CREATE TABLE public.observed(k VARCHAR);"
                                   , "INSERT INTO public.observed VALUES(CAST(CAST('abc' AS q) AS VARCHAR));"
                                   , "DROP TYPE s.q;"
                                   ]
                    check (copied ++ ["SELECT k, CAST('xyz' AS q) FROM public.observed;"]) [1 .. 8]
                    check (copied ++ ["SELECT k, CAST('xyz' AS public.q) FROM public.observed;"]) ([1 .. 6] ++ [8])
        , testCase "PostgreSQL implicit pg_temp precedes unresolved user type schemas" $ do
            let sql =
                    BSC.unlines
                        [ "SET search_path TO \"$user\",public;"
                        , "CREATE TYPE m AS ENUM ('x');"
                        , "CREATE TEMP TABLE m(k INT);"
                        , "SELECT (ROW(42)::m).k;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertBool "exact temp row type" (not (graphHasGlobalBarrier graph))
            assertEqual "skip the symbolic permanent owner" [1, 3, 4] (IntSet.toList deps)
        , testCase "PostgreSQL type path restores the pg_temp owner" $ do
            let check path spelling expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TYPE public.q AS ENUM('p');"
                                , "CREATE TYPE pg_temp.q AS ENUM('t');"
                                , "SET search_path=" <> path <> ";"
                                , "SELECT NULL::" <> spelling <> ";"
                                ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only the selected owner" [expected, 3, 4] (IntSet.toList deps)
            check "pg_temp,public" "q" 2
            check "public,pg_temp" "q" 1
            check "public" "q" 2
            check "public,pg_temp" "pg_temp.q" 2
            check "pg_temp,public" "public.q" 1
        , testCase "PostgreSQL generic type DDL releases the selected domain" $ do
            forM_ ["DROP TYPE q;", "ALTER TYPE q RENAME TO saved;", "ALTER TYPE q SET SCHEMA s;"] $ \release -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA s;"
                            , "CREATE DOMAIN q AS VARCHAR;"
                            , "CREATE TABLE observed(k VARCHAR);"
                            , "INSERT INTO observed VALUES(CAST('abc' AS q));"
                            , release
                            , "CREATE TYPE q AS ENUM('xyz');"
                            , "SELECT k, CAST('xyz' AS q) FROM observed;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual
                    "only a schema move needs the destination"
                    (if release == "ALTER TYPE q SET SCHEMA s;" then [1 .. 7] else [2 .. 7])
                    (IntSet.toList deps)
        , testCase "domain release shares the type namespace, not every pg_class name" $ do
            let readDeps sql = do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    pure (IntSet.toList deps)
                later =
                    [ "CREATE TYPE q AS ENUM('xyz');"
                    , "CREATE TABLE b(y q);"
                    , "INSERT INTO b VALUES ('xyz');"
                    , "SELECT k,y FROM observed,b;"
                    ]
                prior =
                    [ "CREATE DOMAIN q AS VARCHAR;"
                    , "CREATE TABLE observed(k VARCHAR);"
                    , "INSERT INTO observed VALUES(CAST('abc' AS q));"
                    ]
            forM_ ["DROP DOMAIN q;", "ALTER DOMAIN q RENAME TO saved;"] $ \statement ->
                readDeps (prior ++ [statement] ++ later) >>= assertEqual "old domain name released" [1 .. 8]
            readDeps
                ( [ "CREATE SEQUENCE q;"
                  , "CREATE TABLE observed(k INT);"
                  , "INSERT INTO observed VALUES(pg_catalog.nextval('q'));"
                  , "DROP SEQUENCE q;"
                  ]
                    ++ later
                )
                >>= assertEqual "a sequence is not a row type" ([1 .. 3] ++ [5 .. 8])
        , testCase "DuckDB defaults and checks rebind at the write, not the final scan" $ do
            let start = ["CREATE TYPE q AS ENUM('x','y');"]
                shadow = "CREATE TEMP TYPE q AS ENUM('y','x');"
                write = "INSERT INTO t DEFAULT VALUES;"
                check ddl dml = do
                    let sql = start ++ ddl ++ [shadow, dml, "DROP TYPE temp.q;", "SELECT k FROM t;"]
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertBool "retain write-time shadow" (IntSet.member (length ddl + 2) deps)
            check ["CREATE TABLE t(k BOOLEAN DEFAULT ('x'::q < 'y'::q));"] write
            check
                ["CREATE TABLE t(k BOOLEAN);", "ALTER TABLE t ALTER COLUMN k SET DEFAULT ('x'::q < 'y'::q);"]
                write
            check ["CREATE TABLE t(k BOOLEAN CHECK (k=('x'::q < 'y'::q)));"] "INSERT INTO t VALUES(false);"
            check ["CREATE TABLE t(k BOOLEAN, CHECK (k=('x'::q < 'y'::q)));"] "INSERT INTO t VALUES(false);"
        , testCase "DuckDB virtual casts rebind at scan; declarations and saved defaults do not" $ do
            let check ddl dml expected = do
                    let sql =
                            [ "CREATE TYPE q AS ENUM('x','y');"
                            , ddl
                            , dml
                            , "CREATE TEMP TYPE q AS ENUM('y','x');"
                            , "SELECT k FROM t;"
                            ]
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) 5
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "read-time shadow dependency" expected (IntSet.member 4 deps)
            check "CREATE TABLE t(i INT,k BOOLEAN AS ('x'::q < 'y'::q));" "INSERT INTO t VALUES(1);" True
            check
                "CREATE TABLE t(i INT,k BOOLEAN AS ('x'::memory.main.q < 'y'::memory.main.q));"
                "INSERT INTO t VALUES(1);"
                False
            check "CREATE TABLE t(k q);" "INSERT INTO t VALUES('x');" False
            check "CREATE TABLE t(k BOOLEAN DEFAULT ('x'::q < 'y'::q));" "INSERT INTO t DEFAULT VALUES;" False
        , testCase "DuckDB table defaults can use a different permanent schema at each bind" $ do
            let sql =
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE SCHEMA c;"
                    , "CREATE TYPE b.q AS ENUM('x','y');"
                    , "CREATE TYPE c.q AS ENUM('y','x');"
                    , "SET search_path='b,c,a';"
                    , "CREATE TABLE a.t(k BOOLEAN DEFAULT ('x'::memory.q < 'y'::memory.q));"
                    , "SET search_path='c,b,a';"
                    , "INSERT INTO a.t DEFAULT VALUES;"
                    , "SELECT k FROM a.t;"
                    ]
            (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) 10
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "definition and execution require both schemas" (all (`IntSet.member` deps) [4, 5])
        , testCase "DuckDB virtual casts can inherit the enclosing view schema" $ do
            let sql =
                    [ "CREATE SCHEMA b;"
                    , "CREATE TYPE q AS ENUM('x','y');"
                    , "CREATE TABLE t(i INT,k BOOLEAN AS ('x'::q < 'y'::q));"
                    , "INSERT INTO t VALUES(1);"
                    , "CREATE TEMP VIEW v AS SELECT k FROM t;"
                    , "CREATE VIEW b.w AS SELECT k FROM v;"
                    , "CREATE TYPE b.q AS ENUM('y','x');"
                    , "SELECT k FROM b.w;"
                    ]
            (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "nested scan requires the new type" (IntSet.member 7 deps)
        , testCase "DuckDB stored casts rebind after type replacement and temporary shadowing" $ do
            let check owner spelling mutation expected = do
                    let sql =
                            [ "CREATE TYPE q AS ENUM ('x','y');"
                            , "CREATE "
                                <> owner
                                <> "VIEW v AS SELECT 'x'::"
                                <> spelling
                                <> " < 'y'::"
                                <> spelling
                                <> " AS before_y;"
                            ]
                                ++ mutation
                                ++ ["SELECT before_y FROM v;"]
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "read the effective enum at both bind points" expected (IntSet.toList deps)
                shadow = ["CREATE TEMP TYPE q AS ENUM ('y','x');"]
            forM_ ["", "TEMP "] $ \owner -> do
                check owner "q" ["DROP TYPE q;", "CREATE TYPE q AS ENUM ('y','x');"] [1 .. 5]
                check owner "q" shadow [1 .. 4]
                check owner "q" ["CREATE TYPE other AS ENUM ('y','x');"] [1, 2, 4]
            check "" "memory.main.q" shadow [1 .. 4]
            check "TEMP " "memory.main.q" shadow [1, 2, 4]
        , testCase "DuckDB nested temporary views inherit the enclosing schema for memory.q" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA b;"
                        , "CREATE TYPE main.q AS ENUM ('x','y');"
                        , "CREATE TYPE b.q AS ENUM ('y','x');"
                        , "CREATE TEMP VIEW t AS SELECT 'x'::memory.q < 'y'::memory.q AS before_y;"
                        , "CREATE VIEW b.v AS SELECT before_y FROM t;"
                        , "SELECT before_y FROM b.v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice DuckDB sql 6
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "both the original and enclosing bindings survive" [1 .. 6] (IntSet.toList deps)
        , testCase "DuckDB nested scans retain releases exposing the view-local enum" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE TYPE a.q AS ENUM ('x','y');"
                        , "CREATE TEMP TYPE q AS ENUM ('y','x');"
                        , "CREATE VIEW a.v AS SELECT 'x'::q < 'y'::q AS before_y;"
                        , "CREATE VIEW w AS SELECT before_y FROM a.v;"
                        , "DROP TYPE temp.q;"
                        , "SELECT before_y FROM w;"
                        ]
            (_, graph, deps, _) <- parseAndSlice DuckDB sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "keep the hidden local type and intervening DROP" [1 .. 7] (IntSet.toList deps)
        , testCase "DuckDB bare types search the entire path before main" $ do
            let start =
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE TYPE main.q AS ENUM('fallback');"
                    , "CREATE TYPE b.q AS ENUM('chosen');"
                    , "SET search_path='a,memory.b';"
                    ]
                check statements expected = do
                    let sql = start ++ statements
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "retain only the visible type and its release history" expected (IntSet.toList deps)
            check ["SELECT 'chosen'::q;"] [1, 2, 4, 5, 6]
            check ["SELECT 'fallback'::memory.main.q;"] [1, 2, 3, 5, 6]
            check ["CREATE TEMP TYPE q AS ENUM('tmp');", "SELECT 'tmp'::q;"] [1, 2, 5, 6, 7]
            check
                [ "CREATE TABLE observed(k VARCHAR);"
                , "INSERT INTO observed VALUES(CAST('chosen'::q AS VARCHAR));"
                , "DROP TYPE q;"
                , "SELECT k,'fallback'::q FROM observed;"
                ]
                [1 .. 9]
        , testCase "DuckDB table-local types may precede the session search path" $ do
            forM_ ["CREATE TABLE c.t(k q);", "CREATE TABLE c.t(i INT); ALTER TABLE c.t ADD COLUMN k q;"] $ \ddl -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA a;"
                            , "CREATE SCHEMA b;"
                            , "CREATE SCHEMA c;"
                            , "CREATE TYPE b.q AS ENUM('session');"
                            , "CREATE TYPE c.q AS ENUM('owner');"
                            , "SET search_path='a,b';"
                            , ddl
                            , "INSERT INTO c.t(k) VALUES('owner');"
                            , "SELECT k FROM c.t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice DuckDB sql (BSC.count ';' sql)
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "column must keep the owner's definition" (IntSet.member 5 deps)
        , testCase "DuckDB possible type reads cannot veto a successful DROP and recreation" $ do
            let start =
                    [ "CREATE SCHEMA b;"
                    , "CREATE SCHEMA c;"
                    , "CREATE TYPE main.q AS ENUM ('m');"
                    , "CREATE TYPE b.q AS ENUM ('b');"
                    , "CREATE TYPE c.q AS ENUM ('c');"
                    , "SET search_path='b';"
                    , "CREATE TABLE c.t(k q);"
                    ]
                check sql fenced = do
                    (_, graph, deps, _) <- parseAndSlice DuckDB (BSC.unlines sql) (length sql)
                    assertEqual "guard only a possible release" fenced (graphHasGlobalBarrier graph)
                    when fenced $ assertEqual "preserve legal DROP" [1 .. length sql] (IntSet.toList deps)
            forM_ ["memory.main.q", "b.q"] $ \name ->
                check
                    ( start
                        ++ [ "DROP TYPE " <> name <> ";"
                           , "CREATE TYPE " <> name <> " AS ENUM ('new');"
                           , "SELECT 'new'::" <> name <> ";"
                           ]
                    )
                    True
            check (start ++ ["DROP SCHEMA b CASCADE;", "SELECT k FROM c.t;"]) True
            check (start ++ ["CREATE TYPE z AS ENUM('z');", "DROP TYPE z;", "SELECT k FROM c.t;"]) False
            check (start ++ ["DROP TABLE c.t;", "DROP TYPE c.q;", "SELECT 'm'::main.q;"]) False
            check
                [ "CREATE TYPE q AS ENUM('x');"
                , "CREATE TABLE t(i INT);"
                , "ALTER TABLE t ADD COLUMN k q;"
                , "DROP TYPE q;"
                , "CREATE TYPE q AS ENUM('y');"
                , "SELECT 'y'::q;"
                ]
                True
        , testCase "DuckDB type release distinguishes main from an explicit catalog" $ do
            let check spelling expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TYPE memory.main.q AS ENUM('perm');"
                                , "CREATE TEMP TYPE q AS ENUM('tmp');"
                                , "CREATE TABLE observed(k VARCHAR);"
                                , "INSERT INTO observed VALUES(CAST(CAST('tmp' AS q) AS VARCHAR));"
                                , "DROP TYPE temp.q;"
                                , "SELECT k, CAST('perm' AS " <> spelling <> ") FROM observed;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice DuckDB sql 6
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only the shadowed spelling requires DROP" expected (IntSet.toList deps)
            forM_ ["q", "main.q"] $ \name -> check name [1 .. 6]
            forM_ ["memory.q", "memory.main.q"] $ \name -> check name ([1 .. 4] ++ [6])
        , testCase "RESTRICT schema release excludes the owner but not its children" $ do
            forM_ [PostgreSQL, DuckDB] $ \dialect -> do
                let check = checkFence False
                    checkFence fenced sql expected = do
                        (_, graph, deps, _) <- parseAndSlice dialect (BSC.unlines sql) (length sql)
                        assertEqual "only the proven rejected DROP uses a global fence" fenced (graphHasGlobalBarrier graph)
                        assertEqual "the actual schema generation is retained" expected (IntSet.toList deps)
                check
                    [ "CREATE SCHEMA s;"
                    , "DROP SCHEMA s;"
                    , "CREATE SCHEMA s;"
                    , "CREATE TABLE s.t(i INT);"
                    , "SELECT i FROM s.t;"
                    ]
                    [1 .. 5]
                checkFence
                    (dialect == DuckDB)
                    ["CREATE SCHEMA s;", "CREATE TABLE s.t(i INT);", "DROP SCHEMA s RESTRICT;"]
                    [1, 2, 3]
                check
                    [ "CREATE SCHEMA s;"
                    , "CREATE TABLE s.t(i INT);"
                    , "INSERT INTO s.t VALUES (3);"
                    , "CREATE TABLE observed(k INT);"
                    , "INSERT INTO observed SELECT i FROM s.t;"
                    , "DROP TABLE s.t;"
                    , "DROP SCHEMA s;"
                    , "CREATE SCHEMA s;"
                    , "CREATE TABLE s.v(i INT);"
                    , "INSERT INTO s.v VALUES (11);"
                    , "SELECT k,i FROM observed,s.v;"
                    ]
                    [1 .. 11]
                check
                    [ "CREATE SCHEMA s;"
                    , "CREATE TABLE observed(k VARCHAR);"
                    , "CREATE TYPE s.q AS ENUM('3');"
                    , "CREATE TABLE other(i s.q);"
                    , "INSERT INTO other VALUES('3');"
                    , "INSERT INTO observed SELECT CAST(i AS VARCHAR) FROM other;"
                    , "DROP TABLE other;"
                    , "DROP TYPE s.q;"
                    , "DROP SCHEMA s;"
                    , "CREATE SCHEMA s;"
                    , "CREATE TABLE s.t(i INT);"
                    , "SELECT k FROM observed,s.t;"
                    ]
                    [1 .. 12]
        , testCase "a schema release precedes conditional same-name recreation" $ do
            forM_
                [ (PostgreSQL, "SCHEMA", " CASCADE")
                , (DuckDB, "SCHEMA", " CASCADE")
                , (MySQL, "DATABASE", "")
                , (MariaDB, "DATABASE", "")
                ]
                $ \(dialect, kind, mode) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE " <> kind <> " s;"
                                , "CREATE TABLE s.q(i INT);"
                                , "INSERT INTO s.q VALUES(3);"
                                , "CREATE TABLE observed(k INT);"
                                , "INSERT INTO observed SELECT i FROM s.q;"
                                , "DROP " <> kind <> " s" <> mode <> ";"
                                , "CREATE TABLE noise(i INT);"
                                , "CREATE " <> kind <> " IF NOT EXISTS s;"
                                , "CREATE TABLE IF NOT EXISTS s.q(i INT);"
                                , "INSERT INTO s.q VALUES(11);"
                                , "SELECT k,i FROM observed,s.q ORDER BY i;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 11
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual
                        "the old and new table are different generations"
                        [1, 2, 3, 4, 5, 6, 8, 9, 10, 11]
                        (IntSet.toList deps)
        , testCase "schema release leaves MySQL-family temporary tables in the session" $ do
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE DATABASE s;"
                            , "CREATE TEMPORARY TABLE s.q(i INT);"
                            , "INSERT INTO s.q VALUES(3);"
                            , "UPDATE s.q SET i=4;"
                            , "CREATE TABLE noise(i INT);"
                            , "DROP DATABASE s;"
                            , "SELECT i FROM s.q;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 7
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "session-owned rows survive" (all (`IntSet.member` deps) [1, 2, 3, 4, 7])
                assertBool "unrelated statements still removable" (IntSet.notMember 5 deps)
        , testCase "schema release respects unrelated temp objects and newly exposed sequences" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA s;"
                        , "CREATE TEMP TABLE s(k INT);"
                        , "CREATE SEQUENCE public.q START 11;"
                        , "CREATE SEQUENCE s.q START 3;"
                        , "SET search_path=s,public;"
                        , "INSERT INTO s VALUES(pg_catalog.nextval('q'));"
                        , "DROP SCHEMA s CASCADE;"
                        , "SELECT k,pg_catalog.nextval('q') FROM s;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "temporary s survives; public.q becomes visible" [1 .. 8] (IntSet.toList deps)
        , testCase "Foreign key removals protect parent writes after a snapshot" $
            forM_ [PostgreSQL, DuckDB, MySQL, MariaDB, SQLite] $ \dialect -> do
                let setup =
                        ["PRAGMA foreign_keys=ON;" | dialect == SQLite]
                            ++ [ "CREATE TABLE p(k INT PRIMARY KEY,x INT);"
                               , "CREATE TABLE c(k INT,v INT,FOREIGN KEY(k) REFERENCES p(k));"
                               , "INSERT INTO p VALUES(1,3);"
                               , "INSERT INTO c VALUES(1,7);"
                               , "CREATE TABLE snap AS SELECT v FROM c;"
                               , "DROP TABLE c;"
                               ]
                    writes =
                        [ ("DELETE FROM p WHERE k=1;", True)
                        , ("UPDATE p SET k=2;", True)
                        , ("UPDATE p SET x=8;", False)
                        , ("INSERT INTO p VALUES(2,4);", False)
                        ]
                            ++ [("TRUNCATE TABLE p;", True) | dialect /= SQLite]
                forM_ writes $ \(operation, needed) -> do
                    let sql = BSC.unlines (setup ++ [operation, "SELECT v,k,x FROM snap,p;"])
                    (_, graph, deps, _) <- parseAndSlice dialect sql (length setup + 2)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual (show (dialect, operation)) needed (IntSet.member (length setup) deps)
        , testCase "SQLite detached keys only affect writes with enforcement enabled" $
            forM_ [True, False] $ \enabled -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT REFERENCES p(k));"
                            , "INSERT INTO p VALUES(1);"
                            , "INSERT INTO c VALUES(1);"
                            , "CREATE TABLE snap AS SELECT k FROM c;"
                            , "DROP TABLE c;"
                            , if enabled then "PRAGMA foreign_keys=ON;" else "PRAGMA foreign_keys=OFF;"
                            , "UPDATE p SET k=2;"
                            , "SELECT * FROM snap,p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice SQLite sql 9
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "use checks at the time of the parent write" enabled (IntSet.member 6 deps)
        , testCase "PostgreSQL detached keys follow referenced columns through rename"
            $ forM_
                [ ("ALTER TABLE p DROP CONSTRAINT pk;", True)
                , ("ALTER TABLE p DROP COLUMN j;", True)
                , ("ALTER TABLE p ALTER COLUMN j TYPE text USING j::text;", True)
                , ("ALTER TABLE p DROP CONSTRAINT pk CASCADE;", False)
                , ("ALTER TABLE p DROP COLUMN j CASCADE;", False)
                , ("ALTER TABLE p DROP CONSTRAINT uq;", False)
                , ("ALTER TABLE p DROP COLUMN spare;", False)
                , ("ALTER TABLE p ALTER COLUMN spare TYPE text USING spare::text;", False)
                ]
            $ \(operation, needed) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE p(k INT CONSTRAINT pk PRIMARY KEY,x INT,spare INT CONSTRAINT uq UNIQUE);"
                            , "CREATE TABLE c(v INT REFERENCES p);"
                            , "CREATE TABLE snap AS SELECT v FROM c;"
                            , "DROP TABLE c;"
                            , "ALTER TABLE p RENAME COLUMN k TO j;"
                            , operation
                            , "SELECT v,x FROM snap,p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual (BSC.unpack operation) needed (IntSet.member 4 deps)
        , testCase "PostgreSQL parent index needs only its own key release" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(k INT, x INT CONSTRAINT uq UNIQUE);"
                        , "CREATE UNIQUE INDEX ux ON p(k);"
                        , "CREATE TABLE c(a INT CONSTRAINT f REFERENCES p(k),b INT CONSTRAINT g REFERENCES p(x));"
                        , "CREATE TABLE snap AS SELECT a FROM c;"
                        , "ALTER TABLE c DROP CONSTRAINT f;"
                        , "ALTER TABLE c DROP CONSTRAINT g;"
                        , "DROP INDEX ux;"
                        , "INSERT INTO p VALUES(1,3),(1,4);"
                        , "SELECT a,x FROM snap,p;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 9
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "release k, not x" (IntSet.member 5 deps && IntSet.notMember 6 deps)
        , testCase "Restrictive parent DROP keeps foreign key removals after a child snapshot" $
            forM_ [PostgreSQL, DuckDB, MySQL, MariaDB] $ \dialect -> do
                let variants = case dialect of
                        PostgreSQL ->
                            [ ("ALTER TABLE c DROP CONSTRAINT fk;", " RESTRICT", True)
                            , ("ALTER TABLE c DROP COLUMN k;", "", True)
                            , ("DROP TABLE c;", " CASCADE", False)
                            ]
                        DuckDB -> [("CREATE OR REPLACE TABLE c(x INT);", " CASCADE", True)]
                        _ -> []
                forM_ (("DROP TABLE c;", "", True) : variants) $ \(detach, mode, needed) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE p(k INT PRIMARY KEY);"
                                , "CREATE TABLE c(k INT,v INT,CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k));"
                                , "INSERT INTO p VALUES(1);"
                                , "INSERT INTO c VALUES(1,7);"
                                , "CREATE TABLE snap AS SELECT v FROM c;"
                                , detach
                                , "DROP TABLE p" <> mode <> ";"
                                , "CREATE TABLE p(n INT);"
                                , "SELECT v,n FROM snap,p;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 9
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual (show (dialect, detach, mode)) needed (IntSet.member 6 deps)
        , testCase "InnoDB parent DROP keeps a later DROP FOREIGN KEY" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY);"
                            , "CREATE TABLE c(k INT);"
                            , "ALTER TABLE c ADD CONSTRAINT fk FOREIGN KEY(k) REFERENCES p(k);"
                            , "CREATE TABLE snap AS SELECT k FROM c;"
                            , "ALTER TABLE c DROP FOREIGN KEY fk;"
                            , "DROP TABLE p CASCADE;"
                            , "CREATE TABLE p(n INT);"
                            , "SELECT k,n FROM snap,p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 8
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "released the parent" (IntSet.member 5 deps)
        , testCase "DuckDB parent replacement needs only the detached child that escaped" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(k INT PRIMARY KEY);"
                        , "CREATE TABLE c(k INT REFERENCES p(k));"
                        , "CREATE TABLE other(k INT REFERENCES p(k));"
                        , "CREATE TABLE snap AS SELECT k FROM c;"
                        , "DROP TABLE c;"
                        , "DROP TABLE other;"
                        , "CREATE OR REPLACE TABLE p AS SELECT 3 AS n;"
                        , "SELECT k,n FROM snap,p;"
                        ]
            (_, graph, deps, _) <- parseAndSlice DuckDB sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "referencing child released" (IntSet.member 5 deps)
            assertBool "independent child pruned" (IntSet.notMember 6 deps)
        , testCase "Foreign key checks ignore an unrelated temp shadow of the parent" $
            forM_ [DuckDB, MySQL, MariaDB] $ \dialect ->
                forM_ [True, False] $ \before -> do
                    let parent = ["CREATE TABLE p(k INT PRIMARY KEY);", "INSERT INTO p VALUES(1);"]
                        shadow = ["CREATE TEMPORARY TABLE p(k INT PRIMARY KEY);", "INSERT INTO p VALUES(2);"]
                        child = ["CREATE TABLE c(k INT, v INT, FOREIGN KEY(k) REFERENCES p(k));"]
                        sql =
                            BSC.unlines $
                                parent
                                    ++ (if before then shadow ++ child else child ++ shadow)
                                    ++ ["INSERT INTO c VALUES(1,7);", "SELECT v FROM c;"]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 7
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    -- The raw REFERENCES schema read can keep an earlier
                    -- namesake declaration, but not its unrelated rows.
                    assertBool "persistent parent and its row" (IntSet.member 1 deps && IntSet.member 2 deps)
                    assertBool "no temporary rows" (IntSet.notMember (if before then 4 else 5) deps)
        , testCase "SQLite rollback restores the parent link in cascade diagnostics" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys=ON;"
                        , "CREATE TABLE p(k INT PRIMARY KEY);"
                        , "CREATE TABLE c(k INT REFERENCES p(k) ON DELETE CASCADE);"
                        , "BEGIN;"
                        , "DROP TABLE c;"
                        , "ROLLBACK;"
                        , "DELETE FROM p;"
                        ]
            (parsed, _, _, _) <- parseAndSlice SQLite sql 7
            let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            assertEqual "restored child" ["main.c"] $
                map (nameText . nameRefName . dataWriteTarget) (Map.findWithDefault [] (StatementId 7) effects)
        , testCase "InnoDB cascade diagnostics use the active database and bound parent" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE DATABASE a;"
                            , "CREATE DATABASE b;"
                            , "CREATE TABLE a.p(k INT PRIMARY KEY);"
                            , "CREATE TABLE b.p(k INT PRIMARY KEY);"
                            , "USE a;"
                            , "CREATE TABLE c(k INT,FOREIGN KEY(k) REFERENCES p(k) ON DELETE CASCADE);"
                            , "USE b;"
                            , "DELETE FROM p;"
                            , "USE a;"
                            , "DELETE FROM p;"
                            ]
                (parsed, graph, _, _) <- parseAndSlice dialect sql 10
                let extra = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "only a.p cascades" [StatementId 10] (Map.keys extra)
                assertEqual
                    "resolved target"
                    ["a.c"]
                    (map (nameText . nameRefName . dataWriteTarget) (Map.findWithDefault [] (StatementId 10) extra))
        , testCase "InnoDB cascades select the parent database of the child" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE DATABASE aux;"
                            , "CREATE TABLE p(k INT PRIMARY KEY); INSERT INTO p VALUES(2);"
                            , "CREATE TABLE aux.p(k INT PRIMARY KEY); INSERT INTO aux.p VALUES(1);"
                            , "CREATE TABLE aux.c(k INT, FOREIGN KEY(k) REFERENCES p(k) ON DELETE CASCADE);"
                            , "INSERT INTO aux.c VALUES(1);"
                            , "DELETE FROM p WHERE k=2;"
                            , "DELETE FROM aux.p WHERE k=1;"
                            , "SELECT k FROM aux.c;"
                            ]
                (parsed, graph, deps, _) <- parseAndSlice dialect sql 10
                let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "only aux.p affects the result" (IntSet.notMember 8 deps && IntSet.member 9 deps)
                assertEqual "unrelated parent" [] (Map.findWithDefault [] (StatementId 8) effects)
                assertEqual
                    "cascade census"
                    ["aux.c"]
                    (map (nameText . nameRefName . dataWriteTarget) (Map.findWithDefault [] (StatementId 9) effects))
        , testCase "InnoDB cascade census follows a moved parent but not a moved child's database" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ [True, False] $ \moveChild -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE DATABASE a;"
                                , "CREATE DATABASE b;"
                                , "CREATE TABLE a.p(k INT PRIMARY KEY);"
                                , "CREATE TABLE a.c(k INT, FOREIGN KEY(k) REFERENCES p(k) ON DELETE CASCADE);"
                                , if moveChild then "RENAME TABLE a.c TO b.c;" else "RENAME TABLE a.p TO b.p;"
                                , if moveChild then "CREATE TABLE b.p(k INT PRIMARY KEY);" else "CREATE TABLE a.p(k INT PRIMARY KEY);"
                                , "DELETE FROM a.p;"
                                , "DELETE FROM b.p;"
                                ]
                    (parsed, graph, _, _) <- parseAndSlice dialect sql 8
                    let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                        targets i = map (nameText . nameRefName . dataWriteTarget) (Map.findWithDefault [] (StatementId i) effects)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "original database" ["b.c" | moveChild] (targets 7)
                    assertEqual "new database" ["a.c" | not moveChild] (targets 8)
        , testCase "DuckDB unqualified REFERENCES follows the child schema" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA s;"
                        , "CREATE TABLE s.p(k INT PRIMARY KEY); INSERT INTO s.p VALUES(1);"
                        , "CREATE TABLE p(k INT PRIMARY KEY); INSERT INTO p VALUES(2);"
                        , "CREATE TABLE s.c(k INT REFERENCES p(k),v INT);"
                        , "INSERT INTO s.c VALUES(1,7); SELECT v FROM s.c;"
                        ]
            (_, graph, deps, _) <- parseAndSlice DuckDB sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "s.p supplies the parent row" (IntSet.member 2 deps && IntSet.member 3 deps)
            assertBool "no main.p rows" (IntSet.notMember 5 deps)
        , testCase "MariaDB table replacement releases a trigger name, not unrelated triggers" $
            forM_ ["tr", "other"] $ \name -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT); CREATE TABLE u(k INT); CREATE TABLE log_t(k INT);"
                            , "CREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW INSERT INTO log_t VALUES(1);"
                            , "INSERT INTO t VALUES(2);"
                            , "CREATE OR REPLACE TABLE t(z INT);"
                            , "CREATE TRIGGER " <> name <> " AFTER INSERT ON u FOR EACH ROW INSERT INTO log_t VALUES(3);"
                            , "INSERT INTO u VALUES(4); SELECT k FROM log_t ORDER BY k;"
                            ]
                (_, graph, deps, _) <- parseAndSlice MariaDB sql 9
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "both trigger writes" (all (`IntSet.member` deps) [4, 5, 7, 8])
                assertEqual "only the reused name" (name == "tr") (IntSet.member 6 deps)
        , testCase "MariaDB sequence tables share table slots and release histories" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice MariaDB (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "the shared slot, not the spare" expected (IntSet.toList deps)
            forM_ ["DROP TABLE q;", "DROP SEQUENCE q;"] $ \release ->
                check
                    [ "CREATE SEQUENCE q START WITH 7;"
                    , "CREATE TABLE obs(k BIGINT);"
                    , "INSERT INTO obs SELECT next_not_cached_value FROM q;"
                    , release
                    , "CREATE TABLE q(x INT);"
                    , "CREATE TABLE spare(y INT);"
                    , "SELECT k,x FROM obs,q;"
                    ]
                    [1, 2, 3, 4, 5, 7]
            check
                [ "CREATE TABLE q(x INT);"
                , "CREATE TABLE obs(k INT);"
                , "INSERT INTO obs SELECT x FROM q;"
                , "DROP TABLE q;"
                , "CREATE SEQUENCE q START WITH 7;"
                , "SELECT k,next_not_cached_value FROM obs,q;"
                ]
                [1, 2, 3, 4, 5, 6]
        , testCase "MariaDB sequence tables obey temporary ownership in DROP and RENAME" $ do
            let check sql expected = do
                    (_, graph, deps, _) <- parseAndSlice MariaDB (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only the first table slot" expected (IntSet.toList deps)
            forM_ ["ALTER TABLE q RENAME TO r;", "RENAME TABLE q TO r;"] $ \ren ->
                check
                    [ "CREATE TABLE q(x INT);"
                    , "CREATE TEMPORARY SEQUENCE q START WITH 7;"
                    , ren
                    , "SELECT next_not_cached_value FROM r;"
                    ]
                    [2, 3, 4]
            check
                [ "CREATE TABLE q(x INT);"
                , "INSERT INTO q VALUES (5);"
                , "CREATE TEMPORARY SEQUENCE q START WITH 7;"
                , "DROP TABLE q;"
                , "SELECT x FROM q;"
                ]
                [1, 2, 3, 4, 5]
        , testCase "MariaDB sequence tables survive DROP DATABASE when temporary" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE DATABASE s;"
                        , "CREATE TEMPORARY SEQUENCE s.q START WITH 7;"
                        , "CREATE TABLE spare(k INT);"
                        , "DROP DATABASE s;"
                        , "SELECT next_not_cached_value FROM s.q;"
                        ]
            (_, graph, deps, _) <- parseAndSlice MariaDB sql 5
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "session-owned sequence survives" [1, 2, 5] (IntSet.toList deps)
        , testCase "MariaDB sequence tables retain state-row writes through rename and rollback" $ do
            forM_ ["INSERT INTO", "REPLACE INTO"] $ \verb -> do
                let write = verb <> " q VALUES(50,1,9223372036854775806,7,1,1000,0,0);"
                    prefix = ["CREATE SEQUENCE q START WITH 7;", "CREATE TABLE spare(i INT);"]
                    check writeId suffix = do
                        let sql = prefix ++ suffix
                        (_, graph, deps, _) <- parseAndSlice MariaDB (BSC.unlines sql) (length sql)
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                        assertBool "sequence owner and write" (all (`IntSet.member` deps) [1, writeId])
                        assertBool "unrelated table" (IntSet.notMember 2 deps)
                check 3 [write, "RENAME TABLE q TO z;", "SELECT next_not_cached_value FROM z;"]
                check 4 ["START TRANSACTION;", write, "ROLLBACK;", "SELECT next_not_cached_value FROM q;"]
        , testCase "MariaDB sequence tables fence cross-kind replacement but not a skipped definition" $ do
            let check create replace shouldFence = do
                    let sql = BSC.unlines [create, replace, "DROP TABLE q;", "CREATE TABLE q(x INT);", "SELECT * FROM q;"]
                    (_, graph, _, _) <- parseAndSlice MariaDB sql 5
                    assertEqual "only conflicting installs fence" shouldFence (graphHasGlobalBarrier graph)
            check "CREATE SEQUENCE q;" "CREATE OR REPLACE TABLE q(y INT);" True
            check "CREATE TABLE q(y INT);" "CREATE OR REPLACE SEQUENCE q;" True
            check "CREATE SEQUENCE q;" "CREATE TABLE IF NOT EXISTS q(y INT);" False
            check "CREATE TABLE q(y INT);" "CREATE SEQUENCE IF NOT EXISTS q;" False
        , testCase "PostgreSQL pg_class names are shared across object kinds, not schemas" $ do
            let check prefix suffix release expected = do
                    let sql = prefix ++ [release, "CREATE TABLE noise(i int);"] ++ suffix
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual
                        "only a competing or shadowing name requires its release"
                        expected
                        (IntSet.member (length prefix + 1) deps)
                    assertBool "unrelated DDL remains removable" (IntSet.notMember (length prefix + 2) deps)
                readOld kind =
                    [ "CREATE " <> kind <> "TABLE q(i INT);"
                    , "INSERT INTO q VALUES (3);"
                    , "CREATE TABLE observed(k INT);"
                    , "INSERT INTO observed SELECT i FROM q;"
                    ]
                newSeq kind =
                    [ "CREATE " <> kind <> "SEQUENCE IF NOT EXISTS q START 11;"
                    , "SELECT k,pg_catalog.nextval('q') FROM observed;"
                    ]
                oldSeq kind =
                    [ "CREATE " <> kind <> "SEQUENCE q START 3;"
                    , "CREATE TABLE observed(k INT);"
                    , "INSERT INTO observed VALUES(pg_catalog.nextval('q'));"
                    ]
                newTable kind =
                    [ "CREATE " <> kind <> "TABLE q(i INT);"
                    , "INSERT INTO q VALUES(11);"
                    , "SELECT k,i FROM observed,q;"
                    ]
            forM_ ["", "TEMP "] $ \kind -> do
                forM_ ["DROP TABLE q;", "ALTER TABLE q RENAME TO backup;"] $ \release ->
                    check (readOld kind) (newSeq kind) release True
                check (oldSeq kind) (newTable kind) "DROP SEQUENCE q;" True
                check
                    (readOld kind ++ ["CREATE " <> kind <> "SEQUENCE IF NOT EXISTS q START 9;"])
                    (newSeq kind)
                    "DROP TABLE q;"
                    True
                check
                    (oldSeq kind ++ ["CREATE " <> kind <> "TABLE IF NOT EXISTS q(x INT);"])
                    (newTable kind)
                    "DROP SEQUENCE q;"
                    True
                check
                    (oldSeq kind)
                    [ "CREATE " <> kind <> "TABLE t(i INT);"
                    , "CREATE UNIQUE INDEX q ON t(i);"
                    , "INSERT INTO t VALUES(11),(11) ON CONFLICT DO NOTHING;"
                    , "SELECT k,i FROM observed,t;"
                    ]
                    "DROP SEQUENCE q;"
                    True
            check (readOld "TEMP ") (newSeq "") "DROP TABLE q;" True
            check
                (readOld "TEMP ")
                [ "CREATE SEQUENCE public.q START 11;"
                , "SELECT k,pg_catalog.nextval('public.q') FROM observed;"
                ]
                "DROP TABLE q;"
                False
            check (oldSeq "TEMP ") (newTable "") "DROP SEQUENCE q;" True
            check
                (oldSeq "TEMP ")
                [ "CREATE TABLE public.q(i INT);"
                , "INSERT INTO public.q VALUES(11);"
                , "SELECT k,i FROM observed,public.q;"
                ]
                "DROP SEQUENCE q;"
                False
        , testCase "a skipped conditional sequence definition preserves the next value" $ do
            forM_ [(PostgreSQL, "pg_catalog.nextval('q')"), (DuckDB, "nextval('q')")] $ \(dialect, call) ->
                forM_ ["", "TEMP "] $ \temp -> do
                    let create = "CREATE " <> temp <> "SEQUENCE "
                        sql =
                            BSC.unlines
                                [ create <> "q START 3;"
                                , "SELECT " <> call <> ";"
                                , create <> "IF NOT EXISTS q START 11;"
                                , "SELECT " <> call <> ";"
                                ]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 4
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "the new declaration was a no-op" [1, 2, 4] (IntSet.toList deps)
        , testCase "sequence release survives same-name recreation and unshadowing" $ do
            forM_
                [ (PostgreSQL, "pg_catalog.nextval('q')", "pg_catalog.nextval('public.q')")
                , (DuckDB, "nextval('q')", "nextval('memory.main.q')")
                ]
                $ \(dialect, call, qualified) -> do
                    let script prefix suffix final =
                            BSC.unlines
                                ( prefix
                                    ++ [ "CREATE TABLE observed(firstvalue INT);"
                                       , "INSERT INTO observed VALUES (" <> call <> ");"
                                       , "DROP SEQUENCE q;"
                                       , "CREATE TABLE noise(i INT);"
                                       ]
                                    ++ suffix
                                    ++ ["SELECT firstvalue," <> final <> " FROM observed;"]
                                )
                        permanent = "CREATE SEQUENCE q START 11;"
                        shadow = [permanent, "CREATE TEMP SEQUENCE q START 3;"]
                        check sql expected = do
                            (_, graph, deps, _) <- parseAndSlice dialect sql 7
                            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                            assertEqual "only a relevant DROP is kept" expected (IntSet.toList deps)
                    forM_ ["", "IF NOT EXISTS "] $ \guard ->
                        check
                            (script ["CREATE SEQUENCE q START 3;"] ["CREATE SEQUENCE " <> guard <> "q START 11;"] call)
                            [1, 2, 3, 4, 6, 7]
                    check (script shadow [] call) [1, 2, 3, 4, 5, 7]
                    check (script shadow [] qualified) [1, 2, 3, 4, 7]
        , testCase "an ordinary INSERT can reuse a key freed by an UPDATE" $
            forM_ [SQLite, DuckDB, PostgreSQL, MySQL, MariaDB] $ \dialect ->
                forM_ ["UNIQUE", ""] $ \constraint -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(k INT " <> constraint <> " DEFAULT 1,p INT,spare INT);"
                                , "INSERT INTO t VALUES(1,2,0);"
                                , "UPDATE t SET k=42;"
                                , "UPDATE t SET spare=99;"
                                , "INSERT INTO t(p) VALUES(7);"
                                , "INSERT INTO t(k,p) VALUES(3,9);"
                                , "SELECT p FROM t ORDER BY p;"
                                ]
                        needsKey = constraint == "UNIQUE"
                    (_, graph, deps, cut) <- parseAndSlice dialect sql 7
                    assertBool "no fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only a unique input needs the release" needsKey (IntSet.member 3 deps)
                    assertBool "unrelated column remains removable" (IntSet.notMember 4 deps)
                    let lastInsert = Map.findWithDefault Set.empty (StatementId 6) (graphEdges graph)
                    assertBool "earlier rows stay transitive" (Set.notMember (StatementId 2) lastInsert)
                    when (dialect == SQLite) $
                        forM_
                            [sql, cut]
                            (assertEqual "all inserts succeed" [[Number 2], [Number 7], [Number 9]] <=< execSqliteOrFail)
        , testCase "SQLite plain and explicit error policies observe partial unique membership" $
            forM_ ["INSERT", "INSERT OR ABORT", "INSERT OR ROLLBACK", "INSERT OR FAIL"] $ \verb -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT,p INT,active INT);"
                            , "CREATE UNIQUE INDEX ix ON t(k) WHERE active=1;"
                            , "INSERT INTO t VALUES(1,2,1);"
                            , "UPDATE t SET active=0;"
                            , verb <> " INTO t VALUES(1,7,1);"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                assertBool
                    "membership update, not a fence"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 4 deps)
                forM_ [sql, cut] (assertEqual "both rows" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "ON CONFLICT(a) must still satisfy other unique keys" $
            forM_ [SQLite, DuckDB, PostgreSQL] $ \dialect ->
                forM_ ["DO NOTHING", "DO UPDATE SET p=excluded.p"] $ \action ->
                    forM_ ["UNIQUE", ""] $ \constraint -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(a INT UNIQUE,k INT " <> constraint <> ",p INT,spare INT);"
                                    , "INSERT INTO t VALUES(0,1,2,0);"
                                    , "UPDATE t SET k=42;"
                                    , "UPDATE t SET spare=99;"
                                    , "INSERT INTO t VALUES(1,1,7,0) ON CONFLICT(a) " <> action <> ";"
                                    , "SELECT p FROM t ORDER BY p;"
                                    ]
                        (_, graph, deps, cut) <- parseAndSlice dialect sql 6
                        assertBool "no fence" (not (graphHasGlobalBarrier graph))
                        assertEqual "check secondary key only if unique" (constraint == "UNIQUE") (IntSet.member 3 deps)
                        assertBool "unrelated column remains removable" (IntSet.notMember 4 deps)
                        when (dialect == SQLite) $
                            forM_ [sql, cut] (assertEqual "both inserts succeed" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "a secondary index depends on the expression and the predicate, not the whole row" $
            forM_ [SQLite, PostgreSQL] $ \dialect ->
                forM_ ["k=42", "active=0"] $ \change -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(a INT UNIQUE,k INT,p INT,active INT,spare INT);"
                                , "CREATE UNIQUE INDEX ix ON t((k+1)) WHERE active=1;"
                                , "INSERT INTO t VALUES(0,1,2,1,0);"
                                , "UPDATE t SET " <> change <> ";"
                                , "UPDATE t SET spare=99;"
                                , "INSERT INTO t VALUES(1,1,7,1,0) ON CONFLICT(a) DO NOTHING;"
                                , "SELECT p FROM t ORDER BY p;"
                                ]
                    (_, graph, deps, cut) <- parseAndSlice dialect sql 7
                    assertBool "no fence" (not (graphHasGlobalBarrier graph))
                    assertBool "secondary release" (IntSet.member 4 deps && IntSet.notMember 5 deps)
                    when (dialect == SQLite) $
                        forM_ [sql, cut] (assertEqual "both inserts succeed" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "SQLite boolean tokens can read a stored column, including the operand of IS" $
            forM_ ["TrUe", "FaLsE"] $ \name -> do
                let setup =
                        [ "CREATE TABLE t(k INT PRIMARY KEY,x INT,"
                            <> name
                            <> " INT,p INT,spare INT,g INT AS(x+"
                            <> name
                            <> ") STORED,CHECK(x<"
                            <> name
                            <> "));"
                        , "INSERT INTO t(k,x," <> name <> ",p,spare) VALUES(1,1,2,3,4);"
                        , "UPDATE t SET " <> name <> "=42;"
                        , "UPDATE t SET spare=99;"
                        ]
                forM_
                    [ (["SELECT p," <> name <> " FROM t;"], [[Number 3, Number 42]])
                    , (["SELECT p FROM t WHERE 42 IS " <> name <> ";"], [[Number 3]])
                    , (["SELECT g FROM t;"], [[Number 43]])
                    , (["UPDATE t SET x=10,p=7;", "SELECT p FROM t;"], [[Number 7]])
                    , (["UPDATE t SET p=" <> name <> ";", "SELECT p FROM t;"], [[Number 42]])
                    ,
                        ( ["INSERT INTO t(k) VALUES(1) ON CONFLICT(k) DO UPDATE SET p=" <> name <> ";", "SELECT p FROM t;"]
                        , [[Number 42]]
                        )
                    , (["CREATE VIEW v AS SELECT x," <> name <> " AS a FROM t;", "SELECT a FROM v;"], [[Number 42]])
                    ]
                    $ \(suffix, expected) -> do
                        let sql = BSC.unlines (setup ++ suffix)
                        (_, graph, deps, cut) <- parseAndSlice SQLite sql (length setup + length suffix)
                        assertBool
                            "preserve only the boolean-named write"
                            (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps && IntSet.notMember 4 deps)
                        forM_ [sql, cut] (assertEqual "read stored value" expected <=< execSqliteOrFail)
        , testCase "SQLite TRUE and FALSE stay constants when a known view has no such columns"
            $ forM_
                [ "SELECT p, TRUE, FALSE FROM v;"
                , "CREATE VIEW w AS SELECT p, TRUE AS b, FALSE AS c FROM v; SELECT p,b,c FROM w;"
                ]
            $ \query -> do
                let setup =
                        [ "CREATE TABLE t(p INT,spare INT);"
                        , "INSERT INTO t VALUES(3,4);"
                        , "UPDATE t SET p=42;"
                        , "UPDATE t SET spare=99;"
                        , "CREATE VIEW v AS SELECT p,spare FROM t;"
                        ]
                    sql = BSC.unlines (setup ++ [query])
                (_, graph, deps, cut) <- parseAndSlice SQLite sql (BSC.count ';' sql)
                assertBool
                    "do not widen the known view"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps && IntSet.notMember 4 deps)
                forM_
                    [sql, cut]
                    (assertEqual "read boolean constants" [[Number 42, Number 1, Number 0]] <=< execSqliteOrFail)
        , testCase "SQLite boolean view names become positional before collision handling" $
            forM_ ["TRUE", "false"] $ \name ->
                forM_
                    [ ("CREATE VIEW v AS SELECT p,x AS " <> name <> ",spare AS column2 FROM t;", True)
                    , ("CREATE VIEW v(p," <> name <> ",column2) AS SELECT p,x,spare FROM t;", True)
                    , ("CREATE VIEW v AS SELECT p,x AS " <> name <> ",spare FROM t;", False)
                    ]
                    $ \(definition, collision) -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(p INT,x INT,spare INT);"
                                    , "INSERT INTO t VALUES(1,2,3);"
                                    , "UPDATE t SET x=42;"
                                    , "UPDATE t SET spare=99;"
                                    , definition
                                    , "SELECT column2 FROM v;"
                                    ]
                        (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                        assertBool
                            "preserve the first output named column2"
                            (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps)
                        assertEqual "fallback only on collision" collision (IntSet.member 4 deps)
                        forM_ [sql, cut] (assertEqual "first output" [[Number 42]] <=< execSqliteOrFail)
        , testCase "a SQLite predicate can bind TRUE and FALSE to owner columns" $
            forM_ ["true", "false"] $ \name -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(a INT UNIQUE,k INT,p INT,flag INT," <> name <> " INT);"
                            , "CREATE UNIQUE INDEX ix ON t(k) WHERE flag IS " <> name <> ";"
                            , "INSERT INTO t VALUES(0,1,2,1,1);"
                            , "UPDATE t SET " <> name <> "=0;"
                            , "INSERT INTO t VALUES(1,1,7,1,1) ON CONFLICT(a) DO NOTHING;"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                assertBool
                    "preserve the membership change"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 4 deps)
                forM_ [sql, cut] (assertEqual "both inserts succeed" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "a SQLite partial index can acquire a TRUE binding after creation"
            $ forM_
                [ ("", ["ALTER TABLE t ADD COLUMN true INT DEFAULT 1;"], "true")
                , (",later INT DEFAULT 1", ["ALTER TABLE t RENAME COLUMN later TO true;"], "true")
                ,
                    ( ""
                    , ["ALTER TABLE t ADD COLUMN true INT DEFAULT 1;", "ALTER TABLE t RENAME COLUMN true TO renamed;"]
                    , "renamed"
                    )
                ]
            $ \(extra, changes, name) -> do
                let sql =
                        BSC.unlines $
                            [ "CREATE TABLE t(a INT UNIQUE,k INT,p INT,flag INT" <> extra <> ");"
                            , "CREATE UNIQUE INDEX ix ON t(k) WHERE flag IS TRUE;"
                            , "INSERT INTO t(a,k,p,flag) VALUES(0,1,2,1);"
                            ]
                                ++ changes
                                ++ [ "UPDATE t SET " <> name <> "=0;"
                                   , "INSERT INTO t(a,k,p,flag) VALUES(1,1,7,1);"
                                   , "SELECT p FROM t ORDER BY p;"
                                   ]
                    release = 4 + length changes
                (_, graph, deps, cut) <- parseAndSlice SQLite sql (release + 2)
                assertBool
                    "retain the newly bound column update"
                    (not (graphHasGlobalBarrier graph) && IntSet.member release deps)
                forM_ [sql, cut] (assertEqual "both inserts succeed" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "UPDATE rechecks all inputs of an affected standalone unique index" $
            forM_ [SQLite, DuckDB, PostgreSQL, MySQL, MariaDB] $ \dialect ->
                forM_ ["UNIQUE", ""] $ \unique ->
                    forM_ ["WHERE a=2", ""] $ \predicate -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(a INT,x INT,y INT,p INT,spare INT UNIQUE);"
                                    , "CREATE " <> unique <> " INDEX ix ON t(x,y);"
                                    , "INSERT INTO t VALUES(1,1,1,2,10),(2,2,1,3,20);"
                                    , "UPDATE t SET y=42 WHERE a=1;"
                                    , "UPDATE t SET spare=99 WHERE a=2;"
                                    , "UPDATE t SET x=1,p=7 " <> predicate <> ";"
                                    , "SELECT p FROM t ORDER BY p;"
                                    ]
                            expected = if BSC.null predicate then [[Number 7], [Number 7]] else [[Number 2], [Number 7]]
                        (_, graph, deps, cut) <- parseAndSlice dialect sql 7
                        assertBool "no fence" (not (graphHasGlobalBarrier graph))
                        assertEqual "only a unique key needs the release" (unique == "UNIQUE") (IntSet.member 4 deps)
                        assertBool "unrelated unique key remains removable" (IntSet.notMember 5 deps)
                        when (dialect == SQLite) $
                            forM_ [sql, cut] (assertEqual "update succeeds" expected <=< execSqliteOrFail)
        , testCase "UPDATE rechecks generated, expression and partial unique inputs"
            $ forM_
                [ ("", ["CREATE UNIQUE INDEX ix ON t((x+y));"])
                , ("", ["CREATE UNIQUE INDEX ix ON t(x) WHERE y=1;"])
                , (",g INT AS (x+y) STORED UNIQUE", [])
                ]
            $ \(extra, ix) -> do
                let sql =
                        BSC.unlines $
                            ["CREATE TABLE t(a INT,x INT,y INT,p INT,spare INT" <> extra <> ");"]
                                ++ ix
                                ++ [ "INSERT INTO t(a,x,y,p) VALUES(1,1,1,2),(2,2,1,3);"
                                   , "UPDATE t SET y=42 WHERE a=1;"
                                   , "UPDATE t SET spare=99;"
                                   , "UPDATE t SET x=1,p=7 WHERE a=2;"
                                   , "SELECT p FROM t ORDER BY p;"
                                   ]
                    release = 3 + length ix
                (_, graph, deps, cut) <- parseAndSlice SQLite sql (release + 3)
                assertBool "no fence" (not (graphHasGlobalBarrier graph))
                assertBool
                    "other input retained, spare omitted"
                    (IntSet.member release deps && IntSet.notMember (release + 1) deps)
                forM_ [sql, cut] (assertEqual "update succeeds" [[Number 2], [Number 7]] <=< execSqliteOrFail)
        , testCase "an unfiltered key overwrite may collide with a row not yet updated" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT,k INT UNIQUE,p INT);"
                        , "INSERT INTO t VALUES(1,10,1),(2,1,2);"
                        , "UPDATE t SET k=42 WHERE a=2;"
                        , "UPDATE t SET k=a,p=7;"
                        , "SELECT p FROM t ORDER BY p;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice SQLite sql 5
            assertBool
                "keep the intermediate key release"
                (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps)
            forM_ [sql, cut] (assertEqual "both rows overwritten" [[Number 7], [Number 7]] <=< execSqliteOrFail)
        , testCase "MERGE checks affected keys for UPDATE and omitted defaults for INSERT" $
            forM_ [DuckDB, PostgreSQL] $ \dialect ->
                forM_
                    [
                        ( ",spare INT UNIQUE"
                        , "CREATE UNIQUE INDEX ix ON t(x,y);"
                        , "(1,1,1,2,10),(2,2,1,3,20)"
                        , "WHEN MATCHED THEN UPDATE SET x=1,p=7"
                        )
                    ,
                        ( ",spare INT"
                        , "CREATE UNIQUE INDEX ix ON t(y);"
                        , "(1,1,1,2,10)"
                        , "WHEN NOT MATCHED THEN INSERT (a,x,p) VALUES(2,1,7)"
                        )
                    ]
                    $ \(extra, idx, rows, action) -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(a INT,x INT,y INT DEFAULT 1,p INT" <> extra <> ");"
                                    , "CREATE TABLE s(a INT);"
                                    , idx
                                    , "INSERT INTO t VALUES " <> rows <> ";"
                                    , "INSERT INTO s VALUES(2);"
                                    , "UPDATE t SET y=42 WHERE a=1;"
                                    , "UPDATE t SET spare=99 WHERE a=1;"
                                    , "MERGE INTO t USING s ON t.a=s.a " <> action <> ";"
                                    , "SELECT p FROM t ORDER BY p;"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice dialect sql 9
                        assertBool
                            "only the relevant release"
                            (not (graphHasGlobalBarrier graph) && IntSet.member 6 deps && IntSet.notMember 7 deps)
        , testCase "PostgreSQL MERGE propagates only applicable parent actions"
            $ forM_
                [ ("WHEN MATCHED THEN DELETE", True)
                , ("WHEN MATCHED THEN UPDATE SET k=42", True)
                , ("WHEN MATCHED THEN UPDATE SET spare=42", False)
                , ("WHEN NOT MATCHED THEN INSERT(k) VALUES(2)", False)
                , ("WHEN MATCHED THEN UPDATE SET spare=42 WHEN NOT MATCHED THEN INSERT(k) VALUES(2)", False)
                , ("WHEN MATCHED THEN DO NOTHING", False)
                ]
            $ \(action, keep) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE p(k INT PRIMARY KEY,spare INT);"
                            , "CREATE TABLE c(k INT REFERENCES p(k) ON UPDATE CASCADE ON DELETE CASCADE);"
                            , "CREATE TABLE s(k INT);"
                            , "INSERT INTO p VALUES(1,0);"
                            , "INSERT INTO c VALUES(1);"
                            , "INSERT INTO s VALUES(1);"
                            , "MERGE INTO p USING s ON p.k=s.k " <> action <> ";"
                            , "SELECT k FROM c;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "only MERGE arms changing a parent key can cascade" keep (IntSet.member 7 deps)
        , testCase "an INSERT DEFAULT VALUES arm checks keys outside MERGE assignments" $
            forM_ [DuckDB, PostgreSQL] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(a INT DEFAULT 3,k INT UNIQUE DEFAULT 1,p INT DEFAULT 7,spare INT);"
                            , "CREATE TABLE s(a INT);"
                            , "INSERT INTO t VALUES(1,1,2,0);"
                            , "INSERT INTO s VALUES(3);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=99;"
                            , "MERGE INTO t USING s ON t.a=s.a WHEN MATCHED THEN UPDATE SET p=9 WHEN NOT MATCHED THEN INSERT DEFAULT VALUES;"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 8
                assertBool
                    "only default key release"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 5 deps && IntSet.notMember 6 deps)
        , testCase "an unfiltered UPDATE can reuse other inputs of a CHECK or composite foreign key" $
            forM_ [SQLite, DuckDB, PostgreSQL, MySQL, MariaDB] $ \dialect ->
                forM_ ["CHECK(x<y)", "FOREIGN KEY(x,y) REFERENCES parent(x,y)"] $ \constraint ->
                    forM_ ["x=10,p=7", "x=10,y=42,p=7"] $ \assign -> do
                        let fk = "FOREIGN KEY" `BSC.isPrefixOf` constraint
                            parent =
                                [ "CREATE TABLE parent(x INT,y INT,PRIMARY KEY(x,y));"
                                , "INSERT INTO parent VALUES(1,2),(1,42),(10,42);"
                                ]
                            setup = ["PRAGMA foreign_keys=ON;" | fk && dialect == SQLite] ++ if fk then parent else []
                            sql =
                                BSC.unlines $
                                    setup
                                        ++ [ "CREATE TABLE t(x INT,y INT,p INT,spare INT," <> constraint <> ");"
                                           , "INSERT INTO t VALUES(1,2,3,4);"
                                           , "UPDATE t SET y=42;"
                                           , "UPDATE t SET spare=99;"
                                           , "UPDATE t SET " <> assign <> ";"
                                           , "SELECT p FROM t;"
                                           ]
                            prior = length setup + 3
                        (_, graph, deps, cut) <- parseAndSlice dialect sql (prior + 3)
                        assertBool
                            "no fence or spare"
                            (not (graphHasGlobalBarrier graph) && IntSet.notMember (prior + 1) deps)
                        assertEqual "need only unchanged inputs" (assign == "x=10,p=7") (IntSet.member prior deps)
                        when (dialect == SQLite) $
                            forM_ [sql, cut] (assertEqual "constraints hold" [[Number 7]] <=< execSqliteOrFail)
        , testCase "an affected generated CHECK input can depend on an unchanged column" $
            forM_ ["", " WHERE p=3"] $ \whereClause -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(x INT,y INT,p INT,spare INT,g INT AS (x-y) STORED,CHECK(g<0));"
                            , "INSERT INTO t(x,y,p,spare) VALUES(1,2,3,4);"
                            , "UPDATE t SET y=42;"
                            , "UPDATE t SET spare=99;"
                            , "UPDATE t SET x=10,p=7" <> whereClause <> ";"
                            , "SELECT p FROM t;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                assertBool
                    "generated input, no spare"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps && IntSet.notMember 4 deps)
                forM_ [sql, cut] (assertEqual "CHECK holds" [[Number 7]] <=< execSqliteOrFail)
        , testCase "UPDATE can fail while recomputing a generated value even without a CHECK or a key" $
            forM_ ["STORED", "VIRTUAL"] $ \storage ->
                forM_ ["", " WHERE p=3"] $ \whereClause ->
                    forM_ ["x=2,p=7", "x=2,y=42,p=7", "p=7"] $ \assign -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(x INT,y INT,p INT,spare INT,g INT AS (CASE WHEN x<y THEN 1 END) "
                                        <> storage
                                        <> " NOT NULL);"
                                    , "INSERT INTO t(x,y,p,spare) VALUES(1,2,3,4);"
                                    , "UPDATE t SET y=42;"
                                    , "UPDATE t SET spare=99;"
                                    , "UPDATE t SET " <> assign <> whereClause <> ";"
                                    , "SELECT p FROM t;"
                                    ]
                        (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                        assertBool "no fence or spare" (not (graphHasGlobalBarrier graph) && IntSet.notMember 4 deps)
                        when (BSC.null whereClause || assign /= "x=2,y=42,p=7") $
                            assertEqual
                                "only unchanged inputs of an affected output"
                                (assign == "x=2,p=7")
                                (IntSet.member 3 deps)
                        forM_ [sql, cut] (assertEqual "generated value is non-null" [[Number 7]] <=< execSqliteOrFail)
        , testCase "nonunique index expressions and predicates can reject a changed row" $
            forM_ [SQLite, PostgreSQL] $ \dialect ->
                forM_ [False, True] $ \dropped -> do
                    let expr =
                            if dialect == SQLite then "abs(CASE WHEN x=y THEN -9223372036854775808 ELSE 1 END)" else "10/(y-x)"
                    forM_
                        [ ("((" <> expr <> "))", True)
                        , ("(p) WHERE " <> expr <> ">0", True)
                        , ("(x,y)", False)
                        ]
                        $ \(key, checksRows) -> do
                            let sql =
                                    BSC.unlines
                                        [ "CREATE TABLE t(x INT,y INT,p INT,spare INT);"
                                        , "CREATE INDEX ix ON t" <> key <> ";"
                                        , "INSERT INTO t VALUES(1,2,3,4);"
                                        , if dropped then "DROP INDEX ix;" else "UPDATE t SET y=42;"
                                        , "UPDATE t SET spare=99;"
                                        , "UPDATE t SET x=2,p=7;"
                                        , "SELECT p FROM t;"
                                        ]
                            (_, graph, deps, cut) <- parseAndSlice dialect sql 7
                            assertBool "no fence or spare" (not (graphHasGlobalBarrier graph) && IntSet.notMember 5 deps)
                            assertEqual
                                "only expression indexes need the other input or release"
                                checksRows
                                (IntSet.member 4 deps)
                            when (dialect == SQLite) $
                                forM_ [sql, cut] (assertEqual "no integer overflow" [[Number 7]] <=< execSqliteOrFail)
        , testCase "INSERT IGNORE binds the target with or without INTO and consults unique keys" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ "INSERT IGNORE"
                    , "INSERT IGNORE INTO"
                    , "INSERT LOW_PRIORITY IGNORE"
                    , "INSERT HIGH_PRIORITY IGNORE INTO"
                    ]
                    $ \prefix -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT UNIQUE DEFAULT 42,p INT,spare INT);"
                                    , "INSERT INTO t VALUES(1,9,3);"
                                    , "UPDATE t SET k=42;"
                                    , "UPDATE t SET spare=777;"
                                    , prefix <> " t(k,p) VALUES(DEFAULT,7),(43,8);"
                                    , "SELECT p FROM t ORDER BY p;"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice dialect sql 6
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                        assertEqual (show (dialect, prefix)) (IntSet.fromList [1, 2, 3, 5, 6]) deps
        , mysqlFunctionalIndexTests Nothing
        , mysqlRecomputedIndexTests Nothing
        , mysqlLikeTests MySQL Nothing
        , mysqlLikeTests MariaDB Nothing
        , testCase "LIKE takes index releases only from the current owner generation" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let prefix = "CREATE TABLE src(k INT); CREATE INDEX ix ON src(k);"
                    copy = "CREATE TABLE t LIKE src; CREATE UNIQUE INDEX ix ON t(k); INSERT INTO t VALUES(1);"
                    old =
                        prefix
                            <> "DROP INDEX ix ON src; DROP TABLE src; CREATE TABLE src(k INT);"
                            <> copy
                            <> "SELECT k FROM t;"
                    live =
                        prefix
                            <> "INSERT INTO src VALUES(5); CREATE TABLE snap AS SELECT k FROM src; DROP INDEX ix ON src;"
                            <> copy
                            <> "SELECT snap.k,t.k FROM snap,t;"
                (_, _, oldDeps, _) <- parseAndSlice dialect old 9
                (_, _, liveDeps, _) <- parseAndSlice dialect live 9
                assertEqual "old generation is irrelevant" (IntSet.fromList [5 .. 9]) oldDeps
                assertBool "release needed to reuse ix" (IntSet.member 5 liveDeps)
        , testCase "LIKE checks a missing source before IF NOT EXISTS in MySQL but not MariaDB" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ ["LIKE missing", "(LIKE missing)"] $ \clause -> do
                    let sql = "CREATE TABLE t(k INT); CREATE TABLE IF NOT EXISTS t " <> clause <> "; SELECT k FROM t;"
                    (_, graph, deps, _) <- parseAndSlice dialect sql 3
                    assertEqual "source validation" (dialect == MySQL) (graphHasGlobalBarrier graph)
                    assertEqual "keep the error only" (dialect == MySQL) (IntSet.member 2 deps)
        , testCase "MySQL family LIKE cannot be mixed with columns or a trailing query" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ ["(LIKE src,k INT)", "LIKE src AS SELECT 1", "(LIKE src) ENGINE=InnoDB"] $ \clause -> do
                    (parsed, _, _, _) <- parseAndSlice dialect ("CREATE TABLE t " <> clause <> ";") 1
                    assertBool
                        "not a complete LIKE definition"
                        (any ((/= Nothing) . unitParseError) (parsedUnits parsed))
        , testCase "Dropping an inline unique index affects later inserts" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT,p INT,UNIQUE KEY ix(k));"
                            , "INSERT INTO t VALUES(1,2); DROP INDEX ix ON t;"
                            , "INSERT IGNORE INTO t VALUES(1,3); SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 5
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "keep the DROP" (IntSet.member 3 deps)
        , testCase "An omitted defaulted unique key still decides ON DUPLICATE KEY UPDATE" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT UNIQUE DEFAULT 42,p INT,spare INT);"
                            , "INSERT INTO t VALUES(1,9,3);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=777;"
                            , "INSERT INTO t(p) VALUES(7) ON DUPLICATE KEY UPDATE p=7;"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (parsed, _, deps, _) <- parseAndSlice dialect sql 6
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual (show dialect) (IntSet.fromList [1, 2, 3, 5, 6]) deps
        , testCase "A duplicate-key trigger can read a previously updated non-key column" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE c(id INT,k INT UNIQUE DEFAULT 42,p INT);"
                            , "CREATE TABLE log_t(id INT);"
                            , "INSERT INTO c VALUES(0,42,7);"
                            , "UPDATE c SET id=1;"
                            , "CREATE TRIGGER c_log AFTER UPDATE ON c FOR EACH ROW INSERT INTO log_t VALUES(OLD.id);"
                            , "INSERT INTO c(p) VALUES(8) ON DUPLICATE KEY UPDATE p=8;"
                            , "SELECT id FROM log_t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 7
                assertBool "modeled without a global fence" (not (graphHasGlobalBarrier graph))
                assertBool "keep the value observed as OLD.id" (IntSet.member 4 deps)
        , mysqlMutationModifierTests MySQL Nothing
        , mysqlMutationModifierTests MariaDB Nothing
        , mysqlFamilyCascadeTriggerTests
        , mysqlFamilyInsertSourceTests
        , mysqlStraightJoinDependencyTests
        , implicitJoinDependencyTests
        , mysqlShareModeEditTests
        , limitedDeleteDependencyTests
        , testCase "Generated reads keep input updates but not unrelated writes" $
            forM_
                [ (PostgreSQL, "STORED")
                , (PostgreSQL, "VIRTUAL")
                , (MySQL, "STORED")
                , (MySQL, "VIRTUAL")
                , (MariaDB, "STORED")
                , (MariaDB, "VIRTUAL")
                , (DuckDB, "VIRTUAL")
                ]
                (uncurry generatedInputSlice)
        , testCase "SQLite rowid aliases do not leak into MySQL-family generated inputs" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(i INT PRIMARY KEY,g INT GENERATED ALWAYS AS(i+1) STORED);"
                            , "CREATE TABLE u(rowid INT);"
                            , "INSERT INTO t(i) VALUES(1);"
                            , "INSERT INTO u VALUES(7);"
                            , "UPDATE t JOIN u ON t.i=1 SET rowid=42;"
                            , "SELECT g FROM t;"
                            ]
                (parsed, _, deps, _) <- parseAndSlice dialect sql 6
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "rowid belongs only to u" (IntSet.notMember 5 deps)
        , testCase "MySQL-family DEFAULT assignments read only the current default's inputs" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ ("UPDATE t SET y=DEFAULT;", True)
                    , ("UPDATE t SET y=DEFAULT WHERE k=1;", True)
                    , ("UPDATE t SET y=DEFAULT,x=12;", True)
                    , ("INSERT INTO t(k) VALUES(1) ON DUPLICATE KEY UPDATE y=DEFAULT;", True)
                    , ("UPDATE t SET y=8;", False)
                    ]
                    $ \(assignment, usesDefault) ->
                        forM_ [("(x+1)", True), ("7", False)] $ \(expr, needsInput) -> do
                            let sql =
                                    BSC.unlines
                                        [ "CREATE TABLE t(k INT PRIMARY KEY,x INT,y INT DEFAULT " <> expr <> ",spare INT);"
                                        , "INSERT INTO t VALUES(1,1,2,3);"
                                        , "UPDATE t SET x=41;"
                                        , "UPDATE t SET spare=99;"
                                        , assignment
                                        , "SELECT y FROM t;"
                                        ]
                            (_, graph, deps, _) <- parseAndSlice dialect sql 6
                            assertBool "no fence or spare" (not (graphHasGlobalBarrier graph) && IntSet.notMember 4 deps)
                            assertEqual "y can see the old x" (usesDefault && needsInput) (IntSet.member 3 deps)
        , testCase "MySQL-family AUTO_INCREMENT survives rollback and savepoint recovery" $ do
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ ["INT PRIMARY KEY AUTO_INCREMENT", "SERIAL", "INT PRIMARY KEY DEFAULT 2"] $ \decl ->
                    forM_ ["UPDATE t SET id=41;", "INSERT INTO t(id,x) VALUES(41,3);", "UPDATE t SET x=41;"] $ \write ->
                        forM_ [False, True] $ \savepoint -> do
                            let script =
                                    [ "CREATE TABLE t(id " <> decl <> ",x int) ENGINE=InnoDB;"
                                    , "INSERT INTO t(id,x) VALUES(1,1);"
                                    , "START TRANSACTION;"
                                    ]
                                        ++ ["SAVEPOINT a;" | savepoint]
                                        ++ [write]
                                        ++ (if savepoint then ["ROLLBACK TO a;", "COMMIT;"] else ["ROLLBACK;"])
                                        ++ ["INSERT INTO t(x) VALUES(2);", "SELECT id FROM t ORDER BY x;"]
                                mutation = if savepoint then 5 else 4
                                observes = decl /= "INT PRIMARY KEY DEFAULT 2" && write /= "UPDATE t SET x=41;"
                            (_, graph, deps, _) <- parseAndSlice dialect (BSC.unlines script) (length script)
                            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                            assertEqual (show (dialect, script)) observes (IntSet.member mutation deps)
        , testCase "MySQL-family AUTO_INCREMENT survives a replacement with and without rename" $ do
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ ["MODIFY id", "CHANGE oldid id"] $ \action ->
                    forM_ [False, True] $ \existing -> do
                        let old = if action == "MODIFY id" then "id" else "oldid"
                            create =
                                "CREATE TABLE t("
                                    <> old
                                    <> " INT PRIMARY KEY"
                                    <> (if existing then " AUTO_INCREMENT" else "")
                                    <> ",x INT) ENGINE=InnoDB;"
                            alter = "ALTER TABLE t " <> action <> " INT AUTO_INCREMENT;"
                            script =
                                [create, "INSERT INTO t VALUES(1,1);"]
                                    ++ [alter | not existing]
                                    ++ ["START TRANSACTION;", "UPDATE t SET " <> (if existing then old else "id") <> "=41;", "ROLLBACK;"]
                                    ++ [alter | existing]
                                    ++ ["INSERT INTO t(x) VALUES(2);", "SELECT id FROM t ORDER BY x;"]
                        (_, graph, deps, _) <- parseAndSlice dialect (BSC.unlines script) (length script)
                        assertBool
                            "retain allocation"
                            (not (graphHasGlobalBarrier graph) && IntSet.member (if existing then 4 else 5) deps)
        , testCase "MySQL-family AUTO_INCREMENT on a LIKE copy is independent and TRUNCATE resets it" $ do
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ [False, True] $ \reset -> do
                    let script =
                            [ "CREATE TABLE src(id INT PRIMARY KEY AUTO_INCREMENT,x INT) ENGINE=InnoDB;"
                            , "CREATE TABLE t LIKE src;"
                            , "START TRANSACTION;"
                            , "INSERT INTO src(id,x) VALUES (10,1);"
                            , "INSERT INTO t(id,x) VALUES (41,1);"
                            , "ROLLBACK;"
                            ]
                                ++ ["TRUNCATE TABLE t;" | reset]
                                ++ ["INSERT INTO t(x) VALUES (2);", "SELECT id FROM t;"]
                    (_, graph, deps, _) <- parseAndSlice dialect (BSC.unlines script) (length script)
                    assertBool
                        "no global fence or unrelated allocation"
                        (not (graphHasGlobalBarrier graph) && IntSet.notMember 4 deps)
                    assertEqual "truncate starts a new counter" (not reset) (IntSet.member 5 deps)
        , testCase "MySQL-family defaults follow LIKE, ADD and replacement" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ ("CREATE TABLE src(x INT,y INT DEFAULT (x+1));", "CREATE TABLE t LIKE src;", True)
                    , ("CREATE TABLE t(x INT);", "ALTER TABLE t ADD y INT DEFAULT (x+1);", True)
                    , ("CREATE TABLE t(x INT,y INT);", "ALTER TABLE t ALTER COLUMN y SET DEFAULT (x+1);", True)
                    , ("CREATE TABLE t(x INT,z INT DEFAULT (x+1));", "ALTER TABLE t CHANGE z y INT DEFAULT 7;", False)
                    , ("CREATE TABLE t(x INT,y INT DEFAULT (x+1));", "ALTER TABLE t ALTER COLUMN y SET DEFAULT 7;", False)
                    , ("CREATE TABLE t(x INT,y INT DEFAULT (x+1));", "ALTER TABLE t MODIFY y INT DEFAULT 7;", False)
                    ]
                    $ \(ddl, change, usesInput) -> do
                        let sql =
                                BSC.unlines
                                    [ ddl
                                    , change
                                    , "INSERT INTO t VALUES(1,2);"
                                    , "UPDATE t SET x=41;"
                                    , "UPDATE t SET y=DEFAULT;"
                                    , "SELECT y FROM t;"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice dialect sql 6
                        assertBool (show sql) (not (graphHasGlobalBarrier graph))
                        assertEqual (show sql) usesInput (IntSet.member 4 deps)
        , testCase "qualified DEFAULT in a joined UPDATE reads only its own target's inputs" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,x INT,y INT DEFAULT (x+1));"
                            , "CREATE TABLE u LIKE t;"
                            , "INSERT INTO t VALUES(1,1,2);"
                            , "INSERT INTO u VALUES(1,1,2);"
                            , "UPDATE t SET x=41;"
                            , "UPDATE u SET x=99;"
                            , "UPDATE t JOIN u ON t.k=u.k SET t.y=DEFAULT,u.y=3;"
                            , "SELECT y FROM t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 8
                assertBool
                    "only t.x supplies the default"
                    (not (graphHasGlobalBarrier graph) && IntSet.member 5 deps && IntSet.notMember 6 deps)
        , testCase "DELETE RETURNING cannot narrow OLD values read by a DELETE trigger" $
            forM_ [SQLite, MariaDB] $ \dialect ->
                forM_ ["BEFORE", "AFTER"] $ \timing ->
                    forM_ ["DELETE", "INSERT"] $ \event -> do
                        let body =
                                if event == "DELETE" then "INSERT INTO log_t VALUES(OLD.x);" else "INSERT INTO log_t VALUES(NEW.x);"
                            trigger =
                                "CREATE TRIGGER tr "
                                    <> timing
                                    <> " "
                                    <> event
                                    <> " ON t "
                                    <> if dialect == SQLite then "BEGIN " <> body <> " END;" else "FOR EACH ROW " <> body
                            sql =
                                BSC.unlines
                                    [ "CREATE TABLE t(k INT,x INT);"
                                    , "CREATE TABLE log_t(v INT);"
                                    , trigger
                                    , "INSERT INTO t VALUES(1,2);"
                                    , "UPDATE t SET x=42;"
                                    , "CREATE TABLE noise(k INT);"
                                    , "DELETE FROM t RETURNING k;"
                                    , "SELECT v FROM log_t;"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice dialect sql 7
                        assertBool "no fence or noise" (not (graphHasGlobalBarrier graph) && IntSet.notMember 6 deps)
                        assertEqual "only DELETE observes OLD.x" (event == "DELETE") (IntSet.member 5 deps)
                        when (dialect == SQLite && event == "DELETE") $ do
                            (_, _, _, cut) <- parseAndSlice SQLite sql 8
                            forM_ [sql, cut] (assertEqual "logged input" [[Number 42]] <=< execSqliteOrFail)
        , mysqlFamilyRollupModelTests
        , mysqlTableModifierModelTests
        , clickhouseMergeModelTests
        , clickhouseOrderFillModelTests
        , clickhouseIntervalOperandModelTest
        , clickhouseLimitTiesModelTests
        , clickhouseGroupModifiersModelTests
        , clickhouseJoinStrictnessModelTests
        , clickhousePasteJoinModelTests
        , clickhouseOptimizeDedupModelTests
        , clickhouseOptimizeClusterModelTests
        , clickhouseTypedParameterModelTests
        , clickhouseOffsetFetchModelTests
        , clickhouseCollationModelTests
        , clickhouseLightweightDmlModelTests
        ]

{- | The existing PostgreSQL semantic checks are model/graph tests, not
evaluations against a running PostgreSQL database.
-}
engineTests :: ExtraOracles -> SQLDialect -> Maybe TestTree
engineTests oracles = \case
    PostgreSQL -> Just postgresSemanticTests
    SQLite -> Just sqliteSemanticTests
    DuckDB -> Just duckdbSemanticTests
    ClickHouse
        | oracleClickHouse oracles -> Just clickhouseSemanticTests
        | otherwise -> Nothing
    MySQL -> mysqlSemanticTests <$> oracleMySQL oracles
    MariaDB -> mariadbSemanticTests <$> oracleMariaDB oracles

-- ---------------------------------------------------------------------------
-- Shared slice & inspection helpers
-- ---------------------------------------------------------------------------

parseAndSlice ::
    SQLDialect ->
    ByteString ->
    Int ->
    IO (ParsedSQL, DependencyGraph, IntSet.IntSet, ByteString)
parseAndSlice dialect sql rootIdx =
    case parseFrontend (defaultParseOptions dialect) sql of
        Left err -> assertFailure ("parseFrontend failed: " <> show err)
        Right parsed ->
            let units = parsedUnits parsed
                graph = analyzeStatements (parsedInitialSession parsed) units
                deps = backwardSliceFast rootIdx graph
                kept =
                    [ stmtRaw (unitStatement u)
                    | (idx, u) <- zip [1 ..] units
                    , IntSet.member idx deps
                    ]
                sliceSql = BSC.unlines (map (<> ";") kept)
             in pure (parsed, graph, deps, sliceSql)

singleUnitFacts :: ParsedSQL -> Int -> IO SemanticFacts
singleUnitFacts parsed idx =
    case drop (idx - 1) (parsedUnits parsed) of
        u : _ -> case unitFacts u of
            Just sf -> pure (factSemantics sf)
            Nothing -> assertFailure ("unit #" <> show idx <> " had no SemanticFacts")
        [] -> assertFailure ("missing unit #" <> show idx)

-- Check stored values or a native constraint rejection, not table_info's
-- declaration bit (which does not count INTEGER PRIMARY KEY as NOT NULL).
sqlitePrimaryKeyNullTest ::
    Either T.Text [[Value]] -> (String, ByteString, [T.Text], [Bool]) -> TestTree
sqlitePrimaryKeyNullTest expected (label, definition, keys, required) = testCase label $ do
    let sql =
            BSC.unlines
                [ "CREATE TABLE t" <> definition <> ";"
                , "INSERT INTO t(k) VALUES (NULL),(NULL);"
                , "SELECT k FROM t ORDER BY k;"
                ]
    (parsed, _, _, _) <- parseAndSlice SQLite sql 3
    facts <- singleUnitFacts parsed 1
    case [t | DefineTableOp t <- factOps facts] of
        [table] -> do
            assertEqual "column nullability" required (map columnNotNull (tableColumns table))
            assertEqual
                "primary key constraint is preserved"
                [map Ident keys]
                [ks | PrimaryKeyConstraint _ ks <- tableConstraints table]
        tables -> assertFailure ("expected one table fact, got " <> show tables)
    case expected of
        Right rows -> assertEqual "stored SQLite values" rows =<< execSqliteOrFail sql
        Left errText -> do
            result <- executeSqliteCandidate sql
            case result of
                Left err -> assertBool ("native error: " <> show err) (errText `T.isInfixOf` T.pack (show err))
                Right rows -> assertFailure ("expected SQLite to reject NULL, got " <> show rows)

execSqliteOrFail :: ByteString -> IO [[Value]]
execSqliteOrFail sql = do
    res <- executeSqliteCandidate sql
    case res of
        Left err -> assertFailure ("SQLite execution failed: " <> show err <> "\nSQL:\n" <> BSC.unpack sql)
        Right rows -> pure rows

execDuckOrFail :: ByteString -> IO [[Value]]
execDuckOrFail sql = do
    res <- executeDuckDBFixture sql
    case res of
        Left err -> assertFailure ("DuckDB execution failed: " <> show err <> "\nSQL:\n" <> BSC.unpack sql)
        Right rows -> pure rows

execMysqlOrFail :: String -> MysqlServer -> [ByteString] -> ByteString -> IO T.Text
execMysqlOrFail label srv extraDbs sql = do
    res <- mysqlClientExecIsolated srv extraDbs sql
    case res of
        Left err ->
            assertFailure (label <> " execution failed: " <> T.unpack err <> "\nSQL:\n" <> BSC.unpack sql)
        Right out -> pure (T.strip out)

execClickHouseOrFail :: ByteString -> IO T.Text
execClickHouseOrFail sql = do
    res <- clickhouseLocalQuery sql
    case res of
        Left err ->
            assertFailure ("clickhouse local failed: " <> T.unpack err <> "\nSQL:\n" <> BSC.unpack sql)
        Right out -> pure (T.strip out)

-- ---------------------------------------------------------------------------
-- 1. SQLite 3 in-process live semantic alignment
-- ---------------------------------------------------------------------------

windowFrameExclusionNativeTest :: SQLDialect -> (ByteString -> IO [[Value]]) -> TestTree
windowFrameExclusionNativeTest dialect execute =
    testCase "window frame exclusions preserve distinct peer counts after slicing" $
        forM_ rules \(rule, expected) -> do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT, x INT);"
                        , "INSERT INTO t VALUES (1,1), (2,2), (3,3);"
                        , "UPDATE t SET x=1 WHERE id=2;"
                        , "SELECT count(x) OVER (ORDER BY x ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING"
                            <> " EXCLUDE "
                            <> rule
                            <> ") FROM t ORDER BY id;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice dialect sql 4
            assertBool "the source and frame parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            when (rule `elem` ["GROUP", "TIES"]) $
                assertBool "the peer-group mutation affects the exclusion" (IntSet.member 3 deps)
            assertEqual "native result" (rows expected) =<< execute sql
            assertEqual "slice result" (rows expected) =<< execute sliceSql
    where
        rules = [("CURRENT ROW", [2, 2, 2]), ("GROUP", [1, 1, 2]), ("TIES", [2, 2, 3]), ("NO OTHERS", [3, 3, 3])]
        rows = map (pure . Number)

catalogSourceTests :: TestTree
catalogSourceTests =
    testCase "system catalogs can read DDL through unrelated relation names" $
        forM_
            [ (SQLite, "main.sqlite_schema", "name")
            , (DuckDB, "duckdb_tables", "table_name")
            , (PostgreSQL, "pg_class", "relname")
            , (PostgreSQL, "pg_catalog.pg_class", "relname")
            , (MySQL, "INFORMATION_SCHEMA.TABLES", "TABLE_NAME")
            , (MariaDB, "information_schema.tables", "table_name")
            , (ClickHouse, "system.tables", "name")
            ]
            \(dialect, source, col) -> do
                let setup =
                        if dialect == ClickHouse
                            then "CREATE TABLE occ_probe(k Int32) ENGINE=Memory;"
                            else "CREATE TABLE occ_probe(k INT);"
                    query = "SELECT count(*) FROM " <> source <> " WHERE " <> col <> "='occ_probe';"
                    sql = setup <> query
                (parsed, graph, deps, sliced) <- parseAndSlice dialect sql 2
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool (BSC.unpack query) (not (graphHasGlobalBarrier graph) && IntSet.member 1 deps)
                when (dialect == SQLite) $
                    forM_ [sql, sliced] (assertEqual "catalog result" [[Number 1]] <=< execSqliteOrFail)
                (_, _, observed, _) <- parseAndSlice dialect ("SELECT 9;" <> sql) 3
                assertEqual "catalog reads do not pin ordinary SELECT" (IntSet.fromList [2, 3]) observed
                (_, _, later, _) <- parseAndSlice dialect (sql <> "SELECT 8;") 3
                assertEqual "later ordinary SELECT stays independent" (IntSet.singleton 3) later
                let alias = BSC.takeWhileEnd (/= '.') source
                    shadow = "WITH " <> alias <> " AS (SELECT 7 AS k) SELECT k FROM " <> alias <> ";"
                (_, shadowGraph, shadowDeps, _) <- parseAndSlice dialect (setup <> shadow) 2
                assertBool
                    "a CTE is not a catalog scan"
                    (not (graphHasGlobalBarrier shadowGraph) && IntSet.notMember 1 shadowDeps)

catalogHistoryTests :: TestTree
catalogHistoryTests =
    testCase "catalog visibility includes rollback, writes and deferred view reads" $ do
        let setup = "CREATE TABLE occ_probe(k INT);"
            observation = "SELECT count(*) FROM sqlite_schema WHERE name='occ_probe';"
            sql = setup <> "BEGIN;DROP TABLE occ_probe;ROLLBACK;" <> observation
            deferred =
                "CREATE VIEW v AS SELECT name FROM sqlite_schema;"
                    <> setup
                    <> "SELECT count(*) FROM v WHERE name='occ_probe';"
        forM_ [(sql, 5), (deferred, 3)] \(script, root) -> do
            (_, _, deps, sliced) <- parseAndSlice SQLite script root
            assertEqual "visibility history" (IntSet.fromList [1 .. root]) deps
            forM_ [script, sliced] (assertEqual "catalog result" [[Number 1]] <=< execSqliteOrFail)
        (_, _, writes, _) <-
            parseAndSlice
                DuckDB
                ( setup
                    <> "INSERT INTO occ_probe VALUES(42);SELECT estimated_size FROM duckdb_tables WHERE table_name='occ_probe';"
                )
                3
        assertBool "catalog row counts depend on writes" (IntSet.member 2 writes)

temporaryIndexTests :: TestTree
temporaryIndexTests =
    testGroup
        "Temporary and permanent indexes have separate names"
        [ testCase "a later namesake cannot evict an earlier unique index" $
            forM_ [PostgreSQL, DuckDB, SQLite] $ \dialect ->
                forM_ [("", "TEMP "), ("TEMP ", "")] $ \(first, second) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE " <> first <> "TABLE t(k INT); CREATE UNIQUE INDEX ix ON t(k);"
                                , "CREATE " <> second <> "TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                                , "INSERT INTO t VALUES(1),(1) ON CONFLICT DO NOTHING; SELECT k FROM t;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 6
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual (show dialect) (IntSet.fromList [1, 2, 5, 6]) deps
        , testCase "DuckDB table replacement releases indexes in the old owner's schema" $
            forM_ ["", "TEMP "] $ \first ->
                forM_ ["", "TEMP "] $ \second ->
                    forM_ ["(z INT)", " AS SELECT 7 AS z"] $ \replacement -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE " <> first <> "TABLE t(k INT); CREATE UNIQUE INDEX ix ON t(k);"
                                    , "INSERT INTO t VALUES(1),(1) ON CONFLICT DO NOTHING;"
                                    , "CREATE TABLE snap AS SELECT k FROM t;"
                                    , "CREATE OR REPLACE " <> first <> "TABLE t" <> replacement <> ";"
                                    , "CREATE " <> second <> "TABLE u(v INT); CREATE UNIQUE INDEX ix ON u(v);"
                                    , "INSERT INTO u VALUES(3),(3) ON CONFLICT DO NOTHING;"
                                    , "SELECT k,v FROM snap,u;"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice DuckDB sql 9
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                        assertBool "both index definitions" (all (`IntSet.member` deps) [2, 7])
                        assertEqual "only the occupied slot" (first == second) (IntSet.member 5 deps)
        , testCase "PostgreSQL respects an explicit position of pg_temp in the index path" $
            forM_ [("pg_temp, s", True), ("s, pg_temp", False)] $ \(path, needed) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA s; CREATE TABLE s.t(k INT); CREATE UNIQUE INDEX ix ON s.t(k);"
                            , "CREATE TEMP TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                            , "INSERT INTO u VALUES(1),(1) ON CONFLICT DO NOTHING;"
                            , "CREATE TABLE s.snap AS SELECT k FROM u; SET search_path TO " <> path <> ";"
                            , "DROP INDEX pg_temp.ix; DROP INDEX ix;"
                            , "INSERT INTO s.t VALUES(2),(2); SELECT t.k,p.k FROM s.t,s.snap p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 12
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual (show path) needed (IntSet.member 9 deps)
        , testCase "a temporary release exposes the permanent index to the next DROP" $
            forM_ [(PostgreSQL, "pg_temp.ix"), (SQLite, "temp.ix"), (DuckDB, "temp.main.ix")] $ \(dialect, name) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT); CREATE UNIQUE INDEX ix ON t(k);"
                            , "CREATE TEMP TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                            , "INSERT INTO u VALUES(1),(1) ON CONFLICT DO NOTHING;"
                            , "DROP INDEX " <> name <> "; DROP INDEX ix;"
                            , "INSERT INTO t VALUES(2),(2); SELECT t.k, u.k FROM t,u;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice dialect sql 9
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual (show dialect) (IntSet.fromList [1 .. 9]) deps
                when (dialect == SQLite) $
                    assertEqual "both duplicates survive" (replicate 2 [Number 2, Number 1]) =<< execSqliteOrFail cut
        ]

viewNameTests :: TestTree
viewNameTests =
    testCase "repeated view output names can displace even a unique alias" $
        forM_ [SQLite, DuckDB] $ \dialect -> do
            let suffix = if dialect == SQLite then "\"z:1\"" else "z_1"
                cases =
                    [ ("v AS SELECT a AS z,b AS z", "z", 42, True)
                    , ("v(z,Z) AS SELECT a,b", "z", 42, True)
                    , ("v AS SELECT a AS z,b AS z,c AS " <> suffix, suffix, 88, True)
                    , ("v(z,q) AS SELECT a AS z,b AS z", "z", 42, False)
                    ]
            forM_ cases $ \(view, col, expected, needsB) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(a INT,b INT,c INT,spare INT);"
                            , "INSERT INTO t VALUES(1,2,3,0);"
                            , "CREATE VIEW " <> view <> " FROM t;"
                            , "UPDATE t SET a=42;"
                            , "UPDATE t SET b=88;"
                            , "UPDATE t SET spare=9;"
                            , "SELECT " <> col <> " FROM v;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice dialect sql 7
                assertBool (show dialect ++ ": " ++ BSC.unpack view) (IntSet.member 4 deps)
                assertEqual "an explicit unique list can still narrow" needsB (IntSet.member 5 deps)
                assertBool
                    "no unrelated update or global fence"
                    (not (graphHasGlobalBarrier graph) && IntSet.notMember 6 deps)
                when (dialect == SQLite) $
                    forM_ [sql, sliced] (assertEqual "returned value" [[Number expected]] <=< execSqliteOrFail)

viewOperandTests :: TestTree
viewOperandTests =
    testCase "view value lineage includes aggregate ordering and LIKE escape operands" $
        forM_ [SQLite, DuckDB, PostgreSQL, MySQL, MariaDB] $ \dialect -> do
            let mysqlFamily = dialect `elem` [MySQL, MariaDB]
                ordered = if mysqlFamily then "group_concat(a ORDER BY b)" else "string_agg(a,',' ORDER BY b)"
                cases =
                    [("min(a)", ordered, "b=3")]
                        ++ [("min(a)", "percentile_disc(0.5) WITHIN GROUP (ORDER BY b)", "b=3") | dialect == PostgreSQL]
                        ++ [("a", "a LIKE '!_%' ESCAPE esc", "esc='?'") | not mysqlFamily]
            forM_ cases $ \(key, expr, change) -> do
                let query projection =
                        BSC.unlines
                            [ "CREATE TABLE t(a VARCHAR(8),b INT,esc VARCHAR(1),spare INT);"
                            , "INSERT INTO t VALUES('_a',1,'!',0),('zz',2,'!',0);"
                            , "CREATE VIEW v AS SELECT " <> key <> " AS k," <> expr <> " AS p FROM t;"
                            , "UPDATE t SET " <> change <> " WHERE b=1;"
                            , "UPDATE t SET spare=9;"
                            , "SELECT " <> projection <> " FROM v ORDER BY k;"
                            ]
                    sql = query "k,p"
                (_, graph, deps, sliced) <- parseAndSlice dialect sql 6
                assertBool (show dialect ++ ": " ++ BSC.unpack expr) (IntSet.member 4 deps)
                assertBool
                    "no unrelated update or global fence"
                    (not (graphHasGlobalBarrier graph) && IntSet.notMember 5 deps)
                (_, _, keyOnly, _) <- parseAndSlice dialect (query "k") 6
                assertBool "unused view output can still narrow" (IntSet.notMember 4 keyOnly)
                when (dialect == SQLite) $ do
                    expected <- execSqliteOrFail sql
                    assertEqual "returned rows" expected =<< execSqliteOrFail sliced

viewBoundTests :: TestTree
viewBoundTests =
    testCase "a view can read a different relation just to choose a page" $
        forM_ [SQLite, DuckDB, PostgreSQL, ClickHouse] $ \dialect -> do
            let ch = dialect == ClickHouse
                create name fields = "CREATE TABLE " <> name <> "(" <> fields <> ")" <> (if ch then " ENGINE=Memory;" else ";")
                bound = if ch then "CAST((SELECT n FROM cap) AS UInt64)" else "(SELECT n FROM cap)"
                cases =
                    [("LIMIT " <> bound, [1, 2]), ("LIMIT 1 OFFSET " <> bound, [3])]
                        ++ [("FETCH FIRST " <> bound <> " ROWS ONLY", [1, 2]) | dialect `elem` [DuckDB, PostgreSQL]]
                change col =
                    if ch
                        then "ALTER TABLE cap UPDATE " <> col <> "=2 WHERE n>0 SETTINGS mutations_sync=2;"
                        else "UPDATE cap SET " <> col <> "=2 WHERE n>0;"
            forM_ cases $ \(clause, expected) -> do
                let sql =
                        BSC.unlines
                            [ create "t" (if ch then "a Int32" else "a INT")
                            , "INSERT INTO t VALUES(1),(2),(3);"
                            , create "cap" (if ch then "n Int32,unused Int32" else "n INT,unused INT")
                            , "INSERT INTO cap VALUES(1,0);"
                            , "CREATE VIEW v AS SELECT a FROM t ORDER BY a " <> clause <> ";"
                            , change "n"
                            , change "unused"
                            , "SELECT a FROM v ORDER BY a;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice dialect sql 8
                assertBool (show dialect ++ ": " ++ BSC.unpack clause) (IntSet.member 6 deps)
                assertBool
                    "no unrelated update or global fence"
                    (not (graphHasGlobalBarrier graph) && IntSet.notMember 7 deps)
                when (dialect == SQLite) $
                    forM_
                        [sql, sliced]
                        (assertEqual "returned rows" (map (pure . Number) expected) <=< execSqliteOrFail)

viewKeyTests :: TestTree
viewKeyTests =
    testGroup
        "View projections preserve row selection and multiplicity"
        [ testCase (show dialect) (check dialect)
        | dialect <- [SQLite, DuckDB, PostgreSQL, MySQL, MariaDB, ClickHouse]
        ]
    where
        check dialect = do
            let ch = dialect == ClickHouse
                table =
                    if ch
                        then "CREATE TABLE t(a Int32,b Int32,c Int32) ENGINE=Memory;"
                        else "CREATE TABLE t(a INT,b INT,c INT);"
                change col =
                    if ch
                        then "ALTER TABLE t UPDATE " <> col <> "=3 WHERE a=1 SETTINGS mutations_sync=2;"
                        else "UPDATE t SET " <> col <> "=3 WHERE a=1;"
                groups query kept = ("(1,1,0),(1,2,0)", query, kept, if kept then [1] else [1, 1])
                pick clause kept value = ("(1,1,0),(2,2,0)", "a,b AS k FROM t " <> clause, kept, [value])
                cases =
                    [ groups "DISTINCT a,b FROM t" True
                    , groups "ALL a,b FROM t" False
                    , groups "a,b FROM t" False
                    , groups "a,b AS k FROM t GROUP BY a,k" True
                    , groups "a,b FROM t GROUP BY 1,2" True
                    , pick "ORDER BY k LIMIT 1" True 2
                    , pick "ORDER BY 2 LIMIT 1" True 2
                    , pick "ORDER BY t.a LIMIT 1" False 1
                    ]
                        ++ [groups "DISTINCTROW a,b FROM t" True | dialect `elem` [MySQL, MariaDB]]
                        ++ [groups "DISTINCT ON (b) a FROM t" True | dialect `elem` [DuckDB, PostgreSQL, ClickHouse]]
                        ++ [pick "WHERE k=3" True 1 | dialect `elem` [SQLite, DuckDB, ClickHouse]]
                        ++ [pick "QUALIFY row_number() OVER (ORDER BY b)=1" True 2 | dialect `elem` [DuckDB, ClickHouse]]
                        ++ [groups "a,b AS k FROM t LIMIT 1 BY b" True | ch]
            forM_ cases $ \(rows, query, kept, expected) -> do
                let sql =
                        BSC.unlines
                            [ table
                            , "INSERT INTO t VALUES" <> rows <> ";"
                            , "CREATE VIEW v AS SELECT " <> query <> ";"
                            , change "b"
                            , change "c"
                            , "SELECT a FROM v ORDER BY a;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice dialect sql 6
                assertEqual (BSC.unpack query) kept (IntSet.member 4 deps)
                assertBool
                    "no unrelated update or global fence"
                    (not (graphHasGlobalBarrier graph) && IntSet.notMember 5 deps)
                when (dialect == SQLite) $
                    forM_
                        [sql, sliced]
                        (assertEqual "returned rows" (map (pure . Number) expected) <=< execSqliteOrFail)

updateReturningTests :: SQLDialect -> Maybe (ByteString -> IO [[Value]]) -> TestTree
updateReturningTests dialect execute =
    testCase "RETURNING stars observe target and dialect-specific joined rows" $
        forM_ cases $ \(stmt, keepsQ, keepsW, expected) -> do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise(x INT);"
                        , "CREATE TABLE t(k INT,p INT,q INT);"
                        , "INSERT INTO t VALUES(1,9,5);"
                        , "UPDATE t SET q=88;"
                        , "CREATE TABLE s(j INT,w INT);"
                        , "INSERT INTO s VALUES(1,0);"
                        , "UPDATE s SET w=66;"
                        , stmt
                        ]
            (_, graph, deps, sliced) <- parseAndSlice dialect sql 8
            assertBool "not a global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
            assertEqual (BSC.unpack stmt) keepsQ (IntSet.member 4 deps)
            assertEqual (BSC.unpack stmt) keepsW (IntSet.member 7 deps)
            forM_ execute $ \run ->
                forM_ [sql, sliced] (assertEqual (BSC.unpack stmt) [map Number expected] <=< run)
    where
        joined = dialect == PostgreSQL
        row = [1, 7, 88]
        cases =
            [ ("UPDATE t SET p=7 RETURNING *;", True, False, row)
            ,
                ( "UPDATE t SET p=7 FROM s WHERE k=j RETURNING *;"
                , True
                , joined
                , if joined then row ++ [1, 66] else row
                )
            , ("UPDATE t SET p=7 WHERE k=1 RETURNING p;", False, False, [7])
            ]
                ++ [("UPDATE t AS a SET p=7 RETURNING a.* EXCLUDE(k);", True, False, [7, 88]) | dialect == DuckDB]
                ++ [ ( "MERGE INTO t USING s ON k=j WHEN MATCHED THEN UPDATE SET p=7 RETURNING *;"
                     , True
                     , joined
                     , if joined then [1, 66] ++ row else row
                     )
                   | dialect /= SQLite
                   ]
                ++ if joined
                    then
                        [ ("DELETE FROM t USING s WHERE k=j RETURNING WITH (OLD AS o) *;", True, True, [1, 9, 88, 1, 66])
                        , ("UPDATE t SET p=7 FROM s WHERE k=j RETURNING t.*;", True, False, row)
                        , ("UPDATE t SET p=7 FROM s WHERE k=j RETURNING s.*;", False, True, [1, 66])
                        ]
                    else []

conflictReturningTests :: SQLDialect -> Maybe (ByteString -> IO [[Value]]) -> TestTree
conflictReturningTests dialect execute =
    testCase "conflict UPDATE RETURNING can observe stored columns outside the assignment list" $
        forM_ cases $ \(stmt, returnsStored, expected) -> do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise(x INT);"
                        , "CREATE TABLE t(k INT PRIMARY KEY DEFAULT 4,p INT DEFAULT 9,q INT DEFAULT 0);"
                        , "INSERT INTO t VALUES(1,11,5);"
                        , "UPDATE t SET k=4;"
                        , "UPDATE t SET q=88;"
                        , stmt <> " RETURNING p,q;"
                        ]
            (_, graph, deps, sliced) <- parseAndSlice dialect sql 6
            assertBool "not a global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
            assertEqual (BSC.unpack stmt) returnsStored (IntSet.member 5 deps)
            forM_ execute $ \run ->
                forM_ [sql, sliced] (assertEqual (BSC.unpack stmt) expected <=< run)
    where
        updated = [[Number 7, Number 88]]
        cases =
            [ ("INSERT INTO t(p) VALUES(7) ON CONFLICT(k) DO UPDATE SET p=excluded.p", True, updated)
            , ("INSERT INTO t(p) VALUES(7) ON CONFLICT DO NOTHING", False, [])
            , ("INSERT INTO t(k,p) VALUES(8,7)", False, [[Number 7, Number 0]])
            ]
                ++ [("INSERT OR REPLACE INTO t(p) VALUES(7)", True, updated) | dialect == DuckDB]

sqliteIgnoreConflictKeyTests :: TestTree
sqliteIgnoreConflictKeyTests =
    testGroup
        "SQLite insert conflict handling observes the existing unique state"
        ( [ check
                "inline unique key"
                [ "CREATE TABLE t(id INTEGER UNIQUE,v INTEGER);"
                , "INSERT INTO t VALUES(1,100);"
                , "UPDATE t SET id=2;"
                , "INSERT OR IGNORE INTO t VALUES(1,200);"
                ]
                3
                []
          , testCase "SQLite does not assume application-defined index collations are available" $
                forM_
                    [
                        ( ["CREATE TABLE t(k TEXT);", "CREATE UNIQUE INDEX ix ON t(k COLLATE unknown_collation);"]
                        , "no such collation sequence"
                        )
                    , (["CREATE TABLE t(k TEXT, UNIQUE((k COLLATE unknown_collation)));"], "no such collation sequence")
                    ,
                        (
                            [ "CREATE TABLE t(k TEXT,p TEXT);"
                            , "CREATE INDEX ix ON t(k COLLATE NOCASE) WHERE p COLLATE missing='yes';"
                            ]
                        , "no such collation sequence"
                        )
                    ,
                        (
                            [ "CREATE TABLE t(k TEXT UNIQUE);"
                            , "INSERT INTO t VALUES('A') ON CONFLICT(k COLLATE unknown_collation) DO NOTHING;"
                            ]
                        , "ON CONFLICT clause does not match"
                        )
                    ]
                    \(setup, reason) -> do
                        let sql = BSC.unlines (setup ++ ["SELECT 42;"])
                        (parsed, graph, deps, cut) <- parseAndSlice SQLite sql (length setup + 1)
                        assertBool "valid syntax" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                        assertBool
                            "semantic barrier keeps the failing statement"
                            (graphHasGlobalBarrier graph && IntSet.member (length setup) deps)
                        forM_ [sql, cut] $ \script -> do
                            result <- executeSqliteCandidate script
                            case result of
                                Left err -> assertBool (show err) (reason `T.isInfixOf` T.pack (show err))
                                Right rows -> assertFailure ("missing SQLite collation error: " <> show rows)
          , check
                "grouping preserves the first part of a composite SQLite key"
                [ "CREATE TABLE t(id INT,v INT,b INT,spare INT,UNIQUE(((id)),b));"
                , "INSERT INTO t VALUES(1,100,2,0);"
                , "UPDATE t SET id=2;"
                , "UPDATE t SET spare=9;"
                , "INSERT OR IGNORE INTO t VALUES(1,200,2,0);"
                ]
                3
                [4]
          , check
                "nested collation preserves a SQLite primary key input"
                [ "CREATE TABLE t(id TEXT,v INT,spare INT,PRIMARY KEY((id COLLATE NOCASE) DESC));"
                , "INSERT INTO t VALUES('A',100,0);"
                , "UPDATE t SET id='B';"
                , "UPDATE t SET spare=9;"
                , "INSERT INTO t VALUES('a',200,0) ON CONFLICT DO NOTHING;"
                ]
                3
                [4]
          , check
                "single-quoted SQLite DDL key with an escaped identifier"
                [ "CREATE TABLE t(\"k's\" TEXT,v INT,spare INT,UNIQUE(('k''s') COLLATE NOCASE));"
                , "INSERT INTO t VALUES('A',100,0);"
                , "UPDATE t SET \"k's\"='B';"
                , "UPDATE t SET spare=9;"
                , "INSERT OR IGNORE INTO t VALUES('a',200,0);"
                ]
                3
                [4]
          , check
                "SQLite COLLATE on an indexed column and conflict target"
                [ "CREATE TABLE t(id TEXT,v INT,spare INT);"
                , "CREATE UNIQUE INDEX ix ON t(id COLLATE 'NOCASE' DESC);"
                , "INSERT INTO t VALUES('A',100,0);"
                , "UPDATE t SET id='B';"
                , "UPDATE t SET spare=9;"
                , "INSERT INTO t VALUES('a',200,0) ON CONFLICT(id COLLATE NOCASE) DO NOTHING;"
                ]
                4
                [5]
          , check
                "explicit expression arbiter observes its input, not unrelated columns"
                [ "CREATE TABLE t(id INTEGER,v INTEGER,aux INTEGER);"
                , "CREATE UNIQUE INDEX idx_expr ON t((id+1));"
                , "INSERT INTO t VALUES(1,100,0);"
                , "UPDATE t SET id=2;"
                , "UPDATE t SET aux=99;"
                , "INSERT INTO t VALUES(1,200,0) ON CONFLICT((id+1)) DO NOTHING;"
                ]
                4
                [5]
          , check
                "targetless DO NOTHING after a targeted clause"
                [ "CREATE TABLE t(id INTEGER UNIQUE,v INTEGER,other INTEGER UNIQUE,aux INTEGER);"
                , "INSERT INTO t VALUES(1,100,5,0);"
                , "UPDATE t SET id=2;"
                , "UPDATE t SET aux=99;"
                , "INSERT INTO t VALUES(1,200,6,0) ON CONFLICT(other) DO NOTHING ON CONFLICT DO NOTHING;"
                ]
                3
                [4]
          , checkWithConflictResult
                [[Number 200]]
                "targetless DO UPDATE"
                [ "CREATE TABLE t(id INTEGER UNIQUE,v INTEGER);"
                , "INSERT INTO t VALUES(1,100);"
                , "UPDATE t SET id=2;"
                , "INSERT INTO t VALUES(1,200) ON CONFLICT DO UPDATE SET v=excluded.v;"
                ]
                3
                []
          , check
                "targetless DO NOTHING depends on partial unique index membership"
                [ "CREATE TABLE t(id INTEGER,v INTEGER,active INTEGER);"
                , "CREATE UNIQUE INDEX idx_active ON t(id) WHERE active=1;"
                , "INSERT INTO t VALUES(1,100,1);"
                , "UPDATE t SET active=0;"
                , "INSERT INTO t VALUES(1,200,1) ON CONFLICT DO NOTHING;"
                ]
                4
                []
          , check
                "explicit unique index; nonunique index and shadowed rowid column"
                [ "CREATE TABLE t(id INTEGER,v INTEGER,oid INTEGER);"
                , "CREATE UNIQUE INDEX idx_u ON t(id);"
                , "CREATE INDEX idx_n ON t(oid);"
                , "INSERT INTO t VALUES(1,100,0);"
                , "UPDATE t SET id=2;"
                , "UPDATE t SET oid=99;"
                , "INSERT OR IGNORE INTO t VALUES(1,200,0);"
                ]
                5
                [6]
          , check
                "partial unique index membership depends on the existing row"
                [ "CREATE TABLE t(id INTEGER,v INTEGER,active INTEGER);"
                , "CREATE UNIQUE INDEX idx_active ON t(id) WHERE active=1;"
                , "INSERT INTO t VALUES(1,100,1);"
                , "UPDATE t SET active=0;"
                , "INSERT OR IGNORE INTO t VALUES(1,200,1);"
                ]
                4
                []
          , check
                "unique expression index"
                [ "CREATE TABLE t(id INTEGER,v INTEGER);"
                , "CREATE UNIQUE INDEX idx_expr ON t(abs(id));"
                , "INSERT INTO t VALUES(1,100);"
                , "UPDATE t SET id=2;"
                , "INSERT OR IGNORE INTO t VALUES(-1,200);"
                ]
                4
                []
          , check
                "generated unique column keeps its source update"
                [ "CREATE TABLE t(id INTEGER,v INTEGER,g INTEGER GENERATED ALWAYS AS (id*2) VIRTUAL UNIQUE);"
                , "INSERT INTO t(id,v) VALUES(1,100);"
                , "UPDATE t SET id=2;"
                , "INSERT OR IGNORE INTO t(id,v) VALUES(1,200);"
                ]
                3
                []
          , check
                "INTEGER PRIMARY KEY conflict can observe a rowid-spelled update"
                [ "CREATE TABLE t(id INTEGER PRIMARY KEY,v INTEGER);"
                , "INSERT INTO t VALUES(1,100);"
                , "UPDATE t SET _rowid_=2;"
                , "INSERT OR IGNORE INTO t VALUES(1,200);"
                ]
                3
                []
          , check
                "implicit rowid uniqueness without a declared primary key"
                [ "CREATE TABLE t(v INTEGER);"
                , "INSERT INTO t(rowid,v) VALUES(1,100);"
                , "UPDATE t SET oid=2;"
                , "INSERT OR IGNORE INTO t(rowid,v) VALUES(1,200);"
                ]
                3
                []
          , check
                "dropped unique index no longer rejects a duplicate when CREATE is retained"
                [ "CREATE TABLE t(id INTEGER,v INTEGER);"
                , "CREATE UNIQUE INDEX idx_u ON t(id);"
                , "INSERT INTO t VALUES(1,100);"
                , "DROP INDEX idx_u;"
                , "INSERT OR IGNORE INTO t VALUES(1,200);"
                ]
                4
                []
          ]
            ++ [ check
                    ("composite UNIQUE component " <> BSC.unpack column)
                    [ "CREATE TABLE t(a INTEGER,b INTEGER,v INTEGER,UNIQUE(a,b));"
                    , "INSERT INTO t VALUES(1,1,100);"
                    , "UPDATE t SET " <> column <> "=2;"
                    , "INSERT OR IGNORE INTO t VALUES(1,1,200);"
                    ]
                    3
                    []
               | column <- ["a", "b"]
               ]
        )
    where
        check = checkWithConflictResult [[Number 100]]
        checkWithConflictResult conflictRows label body required irrelevant = testCase label $ do
            let sqls = body ++ ["SELECT v FROM t ORDER BY v;"]
                sql = BSC.unlines sqls
                withoutRequired = BSC.unlines [line | (i, line) <- zip [1 ..] sqls, i /= required]
                expected = [[Number 100], [Number 200]]
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite sql (length sqls)
            assertEqual
                "all statements parse"
                (replicate (length sqls) Nothing)
                (map unitParseError (parsedUnits parsed))
            assertBool "no global barrier masks missing edges" (not (graphHasGlobalBarrier graph))
            assertEqual "native original includes both rows" expected =<< execSqliteOrFail sql
            assertEqual "without the relevant operation, the conflict arm changes the result" conflictRows
                =<< execSqliteOrFail withoutRequired
            assertBool "retain the operation that changes the conflict decision" (IntSet.member required deps)
            assertBool "leave irrelevant payload writes out" (all (`IntSet.notMember` deps) irrelevant)
            when ("CREATE UNIQUE INDEX idx_u ON t(id);" `elem` body) $
                assertBool "unique index definition remains in the slice" (IntSet.member 2 deps)
            assertEqual "native slice has the same two rows" expected =<< execSqliteOrFail sliced

sqliteUpdateIgnoreTests :: TestTree
sqliteUpdateIgnoreTests =
    testGroup
        "SQLite UPDATE OR IGNORE preserves selective writes"
        [ check
            "composite conflict skips one row and preserves its last payload"
            [ "CREATE TABLE t(id INTEGER PRIMARY KEY,a INT,b INT,v INT,UNIQUE(a,b));"
            , "INSERT INTO t VALUES(1,1,7,100),(2,9,2,200),(3,3,8,300);"
            , "UPDATE t SET b=7 WHERE id=2;"
            , "UPDATE t SET v=111 WHERE id=1;"
            ]
            "UPDATE OR IGNORE t SET a=9,v=1000+id;"
            3
            [3, 4]
            [111, 1002, 1003]
            [1001, 1002, 1003]
        , check
            "CHECK consumes an unassigned input"
            [ "CREATE TABLE t(id INTEGER PRIMARY KEY,floor INT,v INT CHECK(v>=floor));"
            , "INSERT INTO t VALUES(1,0,100),(2,0,200);"
            , "UPDATE t SET floor=50 WHERE id=1;"
            ]
            "UPDATE OR IGNORE t SET v=id+9;"
            3
            [3]
            [100, 11]
            [10, 11]
        , check
            "NOT NULL skips just the row assigned NULL"
            [ "CREATE TABLE t(id INTEGER PRIMARY KEY,v INT NOT NULL);"
            , "INSERT INTO t VALUES(1,100),(2,200);"
            , "UPDATE t SET v=111 WHERE id=1;"
            ]
            "UPDATE OR IGNORE t SET v=CASE WHEN id=1 THEN NULL ELSE 2000+id END;"
            3
            [3]
            [111, 2002]
            [100, 2002]
        , check
            "generated unique key includes unassigned source columns"
            [ "CREATE TABLE t(id INTEGER PRIMARY KEY,a INT,b INT,v INT,g INT AS (a+b) UNIQUE);"
            , "INSERT INTO t(id,a,b,v) VALUES(1,1,7,100),(2,9,2,200),(3,3,9,300);"
            , "UPDATE t SET b=7 WHERE id=2;"
            ]
            "UPDATE OR IGNORE t SET a=9,v=1000+id;"
            3
            [3]
            [100, 1002, 1003]
            [1001, 1002, 1003]
        , check
            "DROP of a unique index changes whether a row is skipped"
            [ "CREATE TABLE t(id INTEGER PRIMARY KEY,a INT,v INT);"
            , "CREATE UNIQUE INDEX u ON t(a);"
            , "INSERT INTO t VALUES(1,1,100),(2,2,200);"
            , "DROP INDEX u;"
            ]
            "UPDATE OR IGNORE t SET a=1,v=1000+id;"
            4
            [2, 4]
            [1001, 1002]
            [1001, 200]
        , testCase "FROM alias does not redirect the write away from the named target" $ do
            let sql =
                    "CREATE TABLE t(v INT NOT NULL); INSERT INTO t VALUES(4); "
                        <> "CREATE TABLE cfg(n INT); INSERT INTO cfg VALUES(9); "
                        <> "UPDATE OR IGNORE t SET v=t.n FROM cfg AS t; SELECT v FROM t;"
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite sql 6
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "the source alias does not require a global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "the physical target and FROM input are both retained" [1 .. 6] (IntSet.toList deps)
            assertEqual "native original" (rows [9]) =<< execSqliteOrFail sql
            assertEqual "native graph slice" (rows [9]) =<< execSqliteOrFail sliced
        , testCase "an inherited trigger conflict policy fences an external unique state read" $ do
            let sqls =
                    [ "CREATE TABLE src(id INTEGER PRIMARY KEY,v INT);"
                    , "INSERT INTO src VALUES(1,0);"
                    , "CREATE TABLE audit(k INTEGER UNIQUE,v INT);"
                    , "INSERT INTO audit VALUES(1,100);"
                    , "UPDATE audit SET k=2;"
                    , "CREATE TRIGGER tr AFTER UPDATE ON src BEGIN INSERT INTO audit VALUES(1,200); END;"
                    , "UPDATE OR IGNORE src SET v=1;"
                    , "SELECT v FROM audit ORDER BY v;"
                    ]
                sql = BSC.unlines sqls
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite sql (length sqls)
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "only triggered OR IGNORE needs a scoped global protection" (graphHasGlobalBarrier graph)
            assertBool "retain the other table's key write" (IntSet.member 5 deps)
            assertEqual "original rows" (rows [100, 200]) =<< execSqliteOrFail sql
            assertEqual "slice rows" (rows [100, 200]) =<< execSqliteOrFail sliced
            assertEqual "omitting its key write suppresses the trigger insert" (rows [100])
                =<< execSqliteOrFail (omit 5 sqls)
        , testCase "modifier inside a trigger remains conservative when the trigger fires" $ do
            let sqls =
                    [ "CREATE TABLE t(id INTEGER PRIMARY KEY,v INT NOT NULL);"
                    , "INSERT INTO t VALUES(1,100),(2,200);"
                    , "CREATE TABLE src(id INTEGER PRIMARY KEY,v INT);"
                    , "INSERT INTO src VALUES(1,0);"
                    , "CREATE TRIGGER tr AFTER UPDATE ON src BEGIN UPDATE OR IGNORE t SET v=CASE WHEN id=1 THEN NULL ELSE 201 END; END;"
                    , "UPDATE src SET v=1;"
                    , "SELECT v FROM t ORDER BY id;"
                    ]
                sql = BSC.unlines sqls
            (parsed, graph, _, sliced) <- parseAndSlice SQLite sql (length sqls)
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool
                "trigger event lowering does not lose the unsupported conflict policy"
                (graphHasGlobalBarrier graph)
            assertEqual "original" (rows [100, 201]) =<< execSqliteOrFail sql
            assertEqual "slice" (rows [100, 201]) =<< execSqliteOrFail sliced
        ]
    where
        rows = map (pure . Number)
        omit n sqls = BSC.unlines [sql | (i, sql) <- zip [1 :: Int ..] sqls, i /= n]
        check label setup update required retained expected control = testCase label $ do
            let sqls = setup ++ ["CREATE TABLE irrelevant(n INT);", update, "SELECT v FROM t ORDER BY id;"]
                sql = BSC.unlines sqls
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite sql (length sqls)
            assertEqual
                "every statement parses"
                (replicate (length sqls) Nothing)
                (map unitParseError (parsedUnits parsed))
            assertBool "no global protection for ordinary tables" (not (graphHasGlobalBarrier graph))
            assertBool "preserve constraint and skipped-row inputs" (all (`IntSet.member` deps) retained)
            assertBool "drop unrelated relation" (IntSet.notMember (length setup + 1) deps)
            facts <- singleUnitFacts parsed (length sqls - 1)
            case [w | WriteDataOp w <- factOps facts] of
                [w] -> do
                    assertEqual
                        "not a guaranteed all-row overwrite"
                        (UpdateWrite UpdateSqliteIgnoreRows)
                        (dataWriteKind w)
                    assertBool "conservative old-row input" $
                        any
                            (\r -> readMode r == ReadData && null (readColumns r) && readSource r == dataWriteTarget w)
                            (dataWriteReads w)
                other -> assertFailure (show other)
            assertEqual "native original" (rows expected) =<< execSqliteOrFail sql
            assertEqual "native graph slice" (rows expected) =<< execSqliteOrFail sliced
            assertEqual "deleting the causal operation changes the result" (rows control)
                =<< execSqliteOrFail (omit required sqls)

sqliteLeftRightJoinTests :: TestTree
sqliteLeftRightJoinTests =
    testGroup
        "SQLite LEFT RIGHT JOIN equivalence and scope"
        [ testCase "FULL preserves unmatched rows and both unprojected USING inputs" $ do
            let leftKeyWrite = "UPDATE a SET k=2 WHERE p='matched-left';"
                rightKeyWrite = "UPDATE b SET k=2 WHERE q='matched-right';"
                setup =
                    [ "CREATE TABLE a(k INT,p TEXT);"
                    , "INSERT INTO a VALUES(1,'left'),(4,'matched-left'),(NULL,'null-left');"
                    , leftKeyWrite
                    , "CREATE TABLE b(k INT,q TEXT);"
                    , "INSERT INTO b VALUES(8,'matched-right'),(3,'right'),(NULL,'null-right');"
                    , rightKeyWrite
                    , "CREATE TABLE noise(z INT);"
                    ]
                query op = "SELECT l.p,r.q FROM a l " <> op <> " JOIN b r USING(k) ORDER BY l.p,r.q;"
                compatibilityQuery = query "LEFT RIGHT"
                sql = Join.script setup compatibilityQuery
                root = length setup + 1
                expected =
                    [ [Null, String "null-right"]
                    , [Null, String "right"]
                    , [String "left", Null]
                    , [String "matched-left", String "matched-right"]
                    , [String "null-left", Null]
                    ]
                noMatch =
                    [ [Null, String "matched-right"]
                    , [Null, String "null-right"]
                    , [Null, String "right"]
                    , [String "left", Null]
                    , [String "matched-left", Null]
                    , [String "null-left", Null]
                    ]
            (_, graph, deps, sliced) <- parseAndSlice SQLite sql root
            assertEqual "both key writes, not noise" ([1 .. root - 2] ++ [root]) (IntSet.toList deps)
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "native compatibility form" expected =<< execSqliteOrFail sql
            assertEqual "native canonical form" expected
                =<< execSqliteOrFail (Join.script setup (query "FULL OUTER"))
            assertEqual "native graph slice" expected =<< execSqliteOrFail sliced
            assertEqual "without the left key write, both rows are unmatched" noMatch
                =<< execSqliteOrFail (Join.script (List.delete leftKeyWrite setup) compatibilityQuery)
            assertEqual "without the right key write, both rows are unmatched" noMatch
                =<< execSqliteOrFail (Join.script (List.delete rightKeyWrite setup) compatibilityQuery)
        , testCase "later USING can see the left input of a conditionless join" $
            forM_ ["FULL", "LEFT RIGHT"] \op -> do
                let leftKeyWrite = "UPDATE a SET k=2;"
                    setup =
                        [ "CREATE TABLE a(k INT,p TEXT);"
                        , "INSERT INTO a VALUES (1,'a');"
                        , leftKeyWrite
                        , "CREATE TABLE b(x INT);"
                        , "INSERT INTO b VALUES (7);"
                        , "CREATE TABLE c(k INT,q TEXT);"
                        , "INSERT INTO c VALUES (2,'c');"
                        ]
                    query = "SELECT a.p,c.q FROM a " <> op <> " JOIN b LEFT JOIN c USING(k);"
                    sql = Join.script setup query
                    root = length setup + 1
                    expected = [[String "a", String "c"]]
                (_, graph, deps, sliced) <- parseAndSlice SQLite sql root
                assertEqual "all inputs and the left key write survive" [1 .. root] (IntSet.toList deps)
                assertBool "no blanket protection" (not (graphHasGlobalBarrier graph))
                assertEqual "native original" expected =<< execSqliteOrFail sql
                assertEqual "native graph slice" expected =<< execSqliteOrFail sliced
                assertEqual "without the left key write, c is unmatched" [[String "a", Null]]
                    =<< execSqliteOrFail (Join.script (List.delete leftKeyWrite setup) query)
        ]

validateSqliteTrigger :: ParsedSQL -> DependencyGraph -> IO ()
validateSqliteTrigger parsed graph = do
    assertBool "all statements modeled" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
    assertBool "no global fence masks missed edges" (not (graphHasGlobalBarrier graph))

sqliteTriggerUpdateOfTests :: TestTree
sqliteTriggerUpdateOfTests =
    testGroup
        "SQLite UPDATE OF trigger dependencies"
        [ testCase "SET x=x fires, despite unchanged value and an unknown adjacent name" $ do
            let statements =
                    [ "CREATE TABLE t(x INT,y INT);"
                    , "INSERT INTO t VALUES(4,7);"
                    , "CREATE TABLE log(v INT);"
                    , "CREATE TRIGGER tr AFTER UPDATE OF nonexistent,'X' ON t BEGIN INSERT INTO log VALUES (OLD.x); END;"
                    , "CREATE TRIGGER missing AFTER UPDATE OF nonexistent ON t BEGIN INSERT INTO log VALUES (99); END;"
                    , "UPDATE t SET x=x;"
                    , "SELECT v FROM log;"
                    ]
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite (BSC.unlines statements) 7
            validateSqliteTrigger parsed graph
            facts <- singleUnitFacts parsed 4
            assertEqual
                "native ASCII case folding preserves the unbound name"
                [[TriggerUpdate [Ident "nonexistent", Ident "x"]]]
                [triggerEvents tr | DefineTriggerOp tr <- factOps facts]
            assertBool "the no-op assignment still triggers an external write" (IntSet.member 6 deps)
            assertEqual "original" [[Number 4]] =<< execSqliteOrFail (BSC.unlines statements)
            assertEqual "slice" [[Number 4]] =<< execSqliteOrFail sliced
            assertEqual "without matching assignment" [] =<< execSqliteOrFail (omit 6 statements)
            let nonmatching = BSC.unlines (take 5 statements ++ ["UPDATE t SET y=y;"] ++ drop 6 statements)
            (_, _, notNeeded, nonmatchingSlice) <- parseAndSlice SQLite nonmatching 7
            assertBool "the unlisted assignment does not write log" (IntSet.notMember 6 notNeeded)
            assertEqual "nonmatching original" [] =<< execSqliteOrFail nonmatching
            assertEqual "nonmatching slice" [] =<< execSqliteOrFail nonmatchingSlice
        , testCase "OLD and NEW preserve earlier writes before an all-row update" $ do
            let statements =
                    [ "CREATE TABLE t(x INT,y INT);"
                    , "INSERT INTO t VALUES(1,0);"
                    , "UPDATE t SET x=5;"
                    , "CREATE TABLE log(v INT);"
                    , "CREATE TRIGGER tr AFTER UPDATE OF x ON t WHEN NEW.y=7 BEGIN INSERT INTO log VALUES (OLD.x); END;"
                    , "UPDATE t SET y=7;"
                    , "CREATE TABLE noise(n INT);"
                    , "UPDATE t SET x=8;"
                    , "SELECT v FROM log;"
                    ]
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite (BSC.unlines statements) 9
            validateSqliteTrigger parsed graph
            assertEqual
                "keep OLD.x and NEW.y but not the unrelated table"
                [1, 2, 3, 4, 5, 6, 8, 9]
                (IntSet.toList deps)
            assertEqual "original" [[Number 5]] =<< execSqliteOrFail (BSC.unlines statements)
            assertEqual "slice" [[Number 5]] =<< execSqliteOrFail sliced
            assertEqual "without x write" [[Number 1]] =<< execSqliteOrFail (omit 3 statements)
            assertEqual "without y write" [] =<< execSqliteOrFail (omit 6 statements)
        , testCase "renaming the subject column rewrites the filter without losing unknown names" $ do
            let sql =
                    "CREATE TABLE t(x INT,y INT); INSERT INTO t VALUES(5,0); CREATE TABLE log(v INT); "
                        <> "CREATE TRIGGER tr AFTER UPDATE OF X,missing ON t BEGIN INSERT INTO log VALUES(1); END; "
                        <> "ALTER TABLE t RENAME COLUMN x TO z; UPDATE t SET z=z; SELECT v FROM log;"
            check 7 [4, 5, 6] [[Number 1]] sql
        , testCase "rowid aliases do not share a matching spelling" $
            forM_ [("rowid", "oid"), ("_rowid_", "rowid"), ("id", "_rowid_")] \(match, nonmatch) -> do
                let setup =
                        "CREATE TABLE t(id INTEGER PRIMARY KEY,x INT); INSERT INTO t VALUES(1,7); CREATE TABLE log(v INT); "
                            <> "CREATE TRIGGER tr AFTER UPDATE OF "
                            <> match
                            <> " ON t BEGIN INSERT INTO log VALUES(7); END; "
                    runWith column = setup <> "UPDATE t SET " <> column <> "=" <> column <> "; SELECT v FROM log;"
                check 6 [5] [[Number 7]] (runWith match)
                (_, _, deps, sliced) <- parseAndSlice SQLite (runWith nonmatch) 6
                assertBool "same storage, but no syntactic match" (IntSet.notMember 5 deps)
                assertEqual "nonmatching native columns" [] =<< execSqliteOrFail (runWith nonmatch)
                assertEqual "nonmatching slice" [] =<< execSqliteOrFail sliced
        , testCase "view INSTEAD OF filter and chained UPDATE filters keep both firing operations" $ do
            let sql =
                    "CREATE TABLE t(x INT,y INT); INSERT INTO t VALUES(1,7); CREATE TABLE log(v INT); "
                        <> "CREATE VIEW v AS SELECT x,y FROM t; "
                        <> "CREATE TRIGGER first_tr INSTEAD OF UPDATE OF x ON v BEGIN UPDATE t SET y=NEW.y; END; "
                        <> "CREATE TRIGGER second_tr AFTER UPDATE OF y ON t BEGIN INSERT INTO log VALUES(OLD.y); END; "
                        <> "UPDATE v SET x=x; SELECT v FROM log;"
            check 8 [2, 4, 5, 6, 7] [[Number 7]] sql
        , testCase "a FROM alias cannot redirect trigger activation away from the SQLite subject" $ do
            let sql =
                    "CREATE TABLE t(x INT); INSERT INTO t VALUES(1); CREATE TABLE log(v INT); "
                        <> "CREATE TABLE cfg(n INT); INSERT INTO cfg VALUES(8); "
                        <> "CREATE TRIGGER tr AFTER UPDATE OF x ON t BEGIN INSERT INTO log VALUES(NEW.x); END; "
                        <> "UPDATE t SET x=t.n FROM cfg AS t; SELECT v FROM log;"
            check 8 [4, 5, 6, 7] [[Number 8]] sql
        ]
    where
        omit n statements = BSC.unlines [sql | (idx, sql) <- zip [1 :: Int ..] statements, idx /= n]
        check count required expected sql = do
            (parsed, graph, deps, sliced) <- parseAndSlice SQLite sql count
            validateSqliteTrigger parsed graph
            assertBool "required statements remain" (all (`IntSet.member` deps) required)
            assertEqual "native original" expected =<< execSqliteOrFail sql
            assertEqual "native slice" expected =<< execSqliteOrFail sliced

sqliteSemanticTests :: TestTree
sqliteSemanticTests =
    testGroup
        "SQLite 3 live semantic alignment"
        [ windowFrameExclusionNativeTest SQLite execSqliteOrFail
        , updateReturningTests SQLite (Just execSqliteOrFail)
        , conflictReturningTests SQLite (Just execSqliteOrFail)
        , sqliteIgnoreConflictKeyTests
        , sqliteUpdateIgnoreTests
        , sqliteLeftRightJoinTests
        , sqliteTriggerUpdateOfTests
        , testCase "SQLite trigger reads and writes use the trigger database" $ do
            let check declaration predicate expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT); INSERT INTO t VALUES(1);"
                                , "CREATE TEMP TABLE t(k INT); INSERT INTO t VALUES(2);"
                                , "CREATE "
                                    <> declaration
                                    <> " AFTER INSERT ON main.x WHEN (SELECT k FROM t)="
                                    <> predicate
                                    <> " BEGIN UPDATE t SET k=k+NEW.k; END;"
                                , "INSERT INTO x VALUES(8); SELECT a.k,b.k FROM main.t a,temp.t b;"
                                ]
                    (parsed, graph, _, cut) <- parseAndSlice SQLite sql 8
                    validateSqliteTrigger parsed graph
                    assertEqual "native original" expected =<< execSqliteOrFail sql
                    assertEqual "native dependency slice" expected =<< execSqliteOrFail cut
            check "TRIGGER tr" "1" [[Number 9, Number 2]]
            check "TRIGGER main.tr" "1" [[Number 9, Number 2]]
            forM_ ["TEMP TRIGGER tr", "TEMPORARY TRIGGER tr", "TRIGGER temp.tr"] $ \decl ->
                check decl "2" [[Number 1, Number 10]]
        , testCase "SQLite TEMP trigger rename with two possible target bindings fences only on firing" $ do
            let prefix =
                    "CREATE TABLE x(k INT); CREATE TABLE t(k INT); INSERT INTO t VALUES(1); CREATE TEMP TABLE t(k INT); "
                        <> "CREATE TEMP TRIGGER tr AFTER INSERT ON x BEGIN UPDATE t SET k=7; END; ALTER TABLE main.t RENAME TO u; "
            (_, idle, _, _) <- parseAndSlice SQLite (prefix <> "SELECT k FROM u;") 7
            assertBool "idle trigger" (not (graphHasGlobalBarrier idle))
            let sql = prefix <> "INSERT INTO x VALUES(1); SELECT k FROM u;"
            (_, fired, _, sliced) <- parseAndSlice SQLite sql 8
            assertBool "ambiguous rewrite" (graphHasGlobalBarrier fired)
            assertEqual "actual rewritten target" [[Number 7]] =<< execSqliteOrFail sql
            assertEqual "protected slice" [[Number 7]] =<< execSqliteOrFail sliced
        , testCase "SQLite TEMP trigger follows a rename even if the new name is shadowed" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT);"
                        , "CREATE TEMP TRIGGER tr AFTER INSERT ON x BEGIN UPDATE t SET k=7; END;"
                        , "ALTER TABLE t RENAME TO u;"
                        , "CREATE TEMP TABLE u(k INT); INSERT INTO u VALUES(2);"
                        , "INSERT INTO x VALUES(8); SELECT k FROM temp.u;"
                        ]
            (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 8
            validateSqliteTrigger parsed graph
            assertBool "rewrite retained" (IntSet.member 4 deps)
            assertEqual "original" [[Number 7]] =<< execSqliteOrFail sql
            assertEqual "slice" [[Number 7]] =<< execSqliteOrFail cut
        , testCase "SQLite TEMP trigger keeps column rewrites before a shadow supplies the table" $ do
            let check action query expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT);"
                                , "CREATE TEMP TRIGGER tr AFTER INSERT ON x " <> action <> " END;"
                                , "ALTER TABLE t RENAME COLUMN k TO v;"
                                , "CREATE TEMP TABLE t(v INT); INSERT INTO t VALUES(2);"
                                , "INSERT INTO x VALUES(8);"
                                , query
                                ]
                    (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 8
                    validateSqliteTrigger parsed graph
                    assertBool "column rewrite retained" (IntSet.member 4 deps)
                    assertEqual "original" expected =<< execSqliteOrFail sql
                    assertEqual "slice" expected =<< execSqliteOrFail cut
            check "BEGIN UPDATE t SET k=7;" "SELECT v FROM temp.t;" [[Number 7]]
            check
                "BEGIN INSERT INTO t(k) VALUES(NEW.k);"
                "SELECT v FROM temp.t ORDER BY v;"
                [[Number 2], [Number 8]]
            check "BEGIN UPDATE x SET k=(SELECT k FROM t);" "SELECT k FROM x;" [[Number 2]]
            check "WHEN (SELECT k FROM t)=2 BEGIN UPDATE x SET k=7;" "SELECT k FROM x;" [[Number 7]]
        , testCase "SQLite IF NOT EXISTS preserves the original trigger owner and body" $ do
            forM_ ["TRIGGER", "TEMP TRIGGER", "TEMPORARY TRIGGER"] $ \kind -> do
                let header = "CREATE " <> kind <> " IF NOT EXISTS tr AFTER INSERT ON "
                    sql =
                        BSC.unlines
                            [ "CREATE TABLE x(k INT); CREATE TABLE y(k INT); CREATE TABLE t(k INT);"
                            , header <> "x BEGIN INSERT INTO t VALUES(NEW.k); END;"
                            , header <> "y BEGIN INSERT INTO t VALUES(99); END;"
                            , "INSERT INTO x VALUES(8); INSERT INTO y VALUES(11); SELECT k FROM t;"
                            ]
                (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 8
                validateSqliteTrigger parsed graph
                assertEqual
                    "the ignored trigger and unrelated owner are removable"
                    [1, 3, 4, 6, 8]
                    (IntSet.toAscList deps)
                assertEqual "original" [[Number 8]] =<< execSqliteOrFail sql
                assertEqual "slice" [[Number 8]] =<< execSqliteOrFail cut
        , testCase "SQLite resolves the trigger owner even when IF NOT EXISTS would skip the body" $ do
            forM_ ["TRIGGER", "TEMP TRIGGER"] $ \kind ->
                forM_ [True, False] $ \existing -> do
                    let setup =
                            ["CREATE TABLE x(k INT);", "CREATE TABLE log(k INT);"]
                                ++ ["CREATE " <> kind <> " tr AFTER INSERT ON x BEGIN INSERT INTO log VALUES(NEW.k); END;" | existing]
                        stmts =
                            setup
                                ++ [ "CREATE "
                                        <> kind
                                        <> " IF NOT EXISTS tr AFTER INSERT ON missing BEGIN INSERT INTO log VALUES(99); END;"
                                   , "INSERT INTO x VALUES(2);"
                                   , "SELECT k FROM log;"
                                   ]
                        sql = BSC.unlines stmts
                    (parsed, graph, deps, cut) <- parseAndSlice SQLite sql (length stmts)
                    assertBool "header parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "missing owner is fenced" (graphHasGlobalBarrier graph)
                    assertBool "rejected definition remains" (IntSet.member (length setup + 1) deps)
                    forM_ [sql, cut] $ \script -> do
                        result <- executeSqliteCandidate script
                        case result of
                            Left err -> assertBool "native owner error" ("no such table" `T.isInfixOf` T.pack (show err))
                            Right rows -> assertFailure ("missing trigger owner unexpectedly succeeded: " <> show rows)
        , testCase "SQLite skips a duplicate before checking the new owner's trigger timing" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE log(k INT); CREATE VIEW v AS SELECT k FROM x;"
                        , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN INSERT INTO log VALUES(NEW.k); END;"
                        , "CREATE TRIGGER IF NOT EXISTS tr AFTER INSERT ON v BEGIN INSERT INTO log VALUES(99); END;"
                        , "INSERT INTO x VALUES(2); SELECT k FROM log;"
                        ]
            (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 7
            validateSqliteTrigger parsed graph
            assertBool "ignored definition is removable" (not (IntSet.member 5 deps))
            assertEqual "original" [[Number 2]] =<< execSqliteOrFail sql
            assertEqual "slice" [[Number 2]] =<< execSqliteOrFail cut
        , testCase "SQLite conditional triggers require the complete IF NOT EXISTS clause" $ do
            forM_ ["IF EXISTS tr", "IF NOT tr", "IF NOT EXISTS main.tr"] $ \name -> do
                let sql = "CREATE TEMP TRIGGER " <> name <> " AFTER INSERT ON x BEGIN UPDATE t SET k=7; END;"
                (parsed, _, _, _) <- parseAndSlice SQLite sql 1
                assertBool "invalid header" (any ((/= Nothing) . unitParseError) (parsedUnits parsed))
        , testCase "SQLite TEMP trigger cannot have a qualified name" $ do
            forM_ ["main.tr", "temp.tr"] $ \name -> do
                let sql = "CREATE TEMP TRIGGER " <> name <> " AFTER INSERT ON x BEGIN UPDATE t SET k=7; END;"
                (parsed, _, _, _) <- parseAndSlice SQLite sql 1
                assertBool
                    "TEMP and schema qualifier conflict"
                    (any ((/= Nothing) . unitParseError) (parsedUnits parsed))
        , testCase "SQLite renaming a temporary shadow can rewrite a trigger's ON clause" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT); INSERT INTO t VALUES(1);"
                        , "CREATE TEMP TRIGGER tr AFTER INSERT ON x BEGIN UPDATE t SET k=7; END;"
                        , "CREATE TEMP TABLE x(k INT); ALTER TABLE temp.x RENAME TO y;"
                        , "INSERT INTO main.x VALUES(8); SELECT k FROM t;"
                        ]
            (_, graph, _, sliced) <- parseAndSlice SQLite sql 8
            assertBool "attachment is ambiguous" (graphHasGlobalBarrier graph)
            original <- execSqliteOrFail sql
            assertEqual "protected slice" original =<< execSqliteOrFail sliced
        , testCase "SQLite explicit index database selects the ON table despite a temporary shadow" $ do
            let check name owner value expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE x(k INT); INSERT INTO x VALUES(1);"
                                , "CREATE TEMP TABLE x(k INT); INSERT INTO x VALUES(2);"
                                , "CREATE UNIQUE INDEX " <> name <> " ON x(k);"
                                , "INSERT OR IGNORE INTO " <> owner <> " VALUES(" <> value <> ");"
                                , "SELECT k FROM " <> owner <> ";"
                                ]
                    (parsed, graph, _, cut) <- parseAndSlice SQLite sql 7
                    assertBool "all statements parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "original" expected =<< execSqliteOrFail sql
                    assertEqual "slice" expected =<< execSqliteOrFail cut
            check "main.ix" "main.x" "1" [[Number 1]]
            check "main.ix" "temp.x" "2" [[Number 2], [Number 2]]
            forM_ ["ix", "temp.ix"] $ \name -> do
                check name "main.x" "1" [[Number 1], [Number 1]]
                check name "temp.x" "2" [[Number 2]]
        , testCase "SQLite cannot create an index on a namesake from the wrong database" $ do
            forM_ [("TEMP ", "main.ix"), ("", "temp.ix")] $ \(kind, name) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE " <> kind <> "TABLE x(k INT);"
                            , "CREATE UNIQUE INDEX " <> name <> " ON x(k);"
                            , "INSERT INTO x VALUES(2); SELECT k FROM x;"
                            ]
                (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 4
                assertBool "parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "missing owner" (graphHasGlobalBarrier graph)
                assertBool "rejection retained" (IntSet.member 2 deps)
                forM_ [sql, cut] $ \script -> do
                    result <- executeSqliteCandidate script
                    case result of
                        Left _ -> pure ()
                        Right rows -> assertFailure ("wrong database unexpectedly succeeded: " <> show rows)
        , testCase "SQLite conditional indexes keep the first owner and skip replacement keys" $ do
            forM_ [("", "ix"), ("", "main.ix"), ("TEMP ", "temp.ix"), ("", "main.\"if\"")] $ \(kind, name) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE noise(z INT);"
                            , "CREATE " <> kind <> "TABLE t(k INT);"
                            , "CREATE " <> kind <> "TABLE u(k INT);"
                            , "CREATE UNIQUE INDEX IF NOT EXISTS " <> name <> " ON t(k);"
                            , "CREATE INDEX IF NOT EXISTS " <> name <> " ON u(missing);"
                            , "INSERT OR IGNORE INTO t VALUES(1),(1);"
                            , "INSERT OR IGNORE INTO u VALUES(2),(2);"
                            , "SELECT t.k,u.k FROM t,u;"
                            ]
                (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 8
                assertBool
                    "normal conditional index syntax"
                    (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool
                    "only the installed definition"
                    (IntSet.member 4 deps && IntSet.notMember 5 deps && IntSet.notMember 1 deps)
                forM_
                    [sql, cut]
                    ( assertEqual "only t enforces uniqueness" [[Number 1, Number 2], [Number 1, Number 2]]
                        <=< execSqliteOrFail
                    )
        , testCase "SQLite conditional indexes preserve invalid owners, collisions, keys and duplicate data" $ do
            forM_
                [ ("CREATE INDEX ix ON t(k);", "ix ON missing(k)")
                , ("CREATE INDEX ix ON t(k);", "ix ON t((k + TABLE))")
                , ("CREATE INDEX ix ON t(k);", "ix ON t(k) WHERE k > TABLE")
                , ("CREATE INDEX ix ON t(k); CREATE VIEW v AS SELECT k FROM t;", "ix ON v(k)")
                , ("CREATE TABLE ix(a INT);", "ix ON t(k)")
                , ("CREATE VIEW ix AS SELECT 1;", "ix ON t(k)")
                , ("", "ix ON t(missing)")
                , ("INSERT INTO t VALUES(1),(1);", "ix ON t(k)")
                , ("", "sqlite_reserved ON t(k)")
                ]
                $ \(setup, target) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(k INT);"
                                , setup
                                , "CREATE UNIQUE INDEX IF NOT EXISTS " <> target <> ";"
                                , "SELECT 42;"
                                ]
                        root = 3 + BSC.count ';' setup
                    (parsed, graph, _, cut) <- parseAndSlice SQLite sql root
                    assertBool "semantic, not syntax" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "uncertain install stays fenced" (graphHasGlobalBarrier graph)
                    forM_ [sql, cut] $ \script -> do
                        result <- executeSqliteCandidate script
                        case result of
                            Left _ -> pure ()
                            Right rows -> assertFailure ("expected SQLite rejection: " <> show rows)
        , testCase "SQLite conditional uniqueness on constant CTAS must check the original rows" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t AS SELECT 1 AS k UNION ALL SELECT 1;"
                        , "CREATE UNIQUE INDEX IF NOT EXISTS ix ON t(k);"
                        , "SELECT 42;"
                        ]
            (_, graph, deps, _) <- parseAndSlice SQLite sql 3
            assertBool
                "a query without a source can still have duplicate rows"
                (graphHasGlobalBarrier graph && IntSet.member 2 deps)
        , testCase "SQLite parses conditional index syntax even if the result is unused" $ do
            forM_
                [ "IF ON t(k)"
                , "main.IF ON t(k)"
                , "SELECT ON t(k)"
                , "ix ON main.t(k)"
                , "ix ON t(k NULLS LAST)"
                , "ix ON t((SELECT))"
                , "ix ON SELECT(k)"
                ]
                $ \target -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(k INT, \"SELECT\" INT);"
                                , "CREATE TABLE \"SELECT\"(k INT);"
                                , "CREATE INDEX IF NOT EXISTS " <> target <> ";"
                                , "SELECT 42;"
                                ]
                    (_, graph, deps, cut) <- parseAndSlice SQLite sql 4
                    assertBool "invalid declaration retained" (graphHasGlobalBarrier graph && IntSet.member 3 deps)
                    forM_ [sql, cut] $ \script -> do
                        result <- executeSqliteCandidate script
                        case result of
                            Left _ -> pure ()
                            Right rows -> assertFailure ("expected SQLite rejection: " <> show rows)
        , testCase "SQLite occupied table, view and index slots retain the native error" $ do
            forM_
                [ ("CREATE INDEX ix ON t(k);", "CREATE TABLE IF NOT EXISTS ix(k INT);")
                , ("CREATE INDEX ix ON t(k);", "CREATE VIEW IF NOT EXISTS ix AS SELECT 1;")
                , ("CREATE INDEX ix ON t(k);", "ALTER TABLE t RENAME TO ix;")
                , ("CREATE INDEX ix ON t(k);", "CREATE UNIQUE INDEX ix ON t(k);")
                , ("CREATE TABLE ix(k INT);", "CREATE INDEX ix ON t(k);")
                , ("CREATE VIEW ix AS SELECT 1;", "CREATE INDEX ix ON t(k);")
                , ("CREATE VIEW ix AS SELECT 1;", "CREATE TABLE ix(k INT);")
                , ("CREATE TABLE ix(k INT);", "CREATE VIEW ix AS SELECT 1;")
                , ("CREATE TEMP TABLE ix(k INT);", "CREATE TEMP TABLE ix(k INT);")
                ]
                $ \(existing, attempted) -> do
                    let sql = BSC.unlines ["CREATE TABLE t(k INT);", existing, attempted, "SELECT 42;"]
                    (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 4
                    assertBool "native syntax" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "name collision retained" (graphHasGlobalBarrier graph && IntSet.member 3 deps)
                    forM_ [sql, cut] $ \script -> do
                        result <- executeSqliteCandidate script
                        case result of
                            Left err -> assertBool ("native error: " <> show err) (T.isInfixOf "already" (T.pack (show err)))
                            Right rows -> assertFailure ("expected a name collision: " <> show rows)
        , testCase "SQLite legal skips and cross-database names remain independent" $ do
            forM_
                [ "CREATE TABLE IF NOT EXISTS ix(k INT);"
                , "CREATE VIEW IF NOT EXISTS ix AS SELECT 11 AS k;"
                , "CREATE INDEX temp.ix ON t(k);"
                , "CREATE TEMP VIEW ix AS SELECT 11 AS k;"
                , "ALTER TABLE temp.t RENAME TO ix;"
                ]
                $ \attempted -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE ix(k INT);"
                                , "INSERT INTO ix VALUES(7);"
                                , "CREATE TEMP TABLE t(k INT);"
                                , attempted
                                , "SELECT k FROM main.ix;"
                                ]
                    (_, graph, deps, cut) <- parseAndSlice SQLite sql 5
                    assertBool "no collision" (not (graphHasGlobalBarrier graph || IntSet.member 4 deps))
                    forM_ [sql, cut] (assertEqual "original table" [[Number 7]] <=< execSqliteOrFail)
        , testCase "SQLite tables and indexes share names within but not across databases" $ do
            forM_ [("", "main.ix"), ("TEMP ", "temp.ix")] $ \(origin, oldIndex) -> do
                forM_ [("", "main.ix"), ("TEMP ", "temp.ix")] $ \(target, newIndex) -> do
                    let check setup release suffix = do
                            let statements = ["CREATE TABLE noise(x INT);"] ++ setup ++ [release] ++ suffix
                                sql = BSC.unlines statements
                            (_, graph, deps, cut) <- parseAndSlice SQLite sql (length statements)
                            assertBool
                                "no global fence or unrelated setup"
                                (not (graphHasGlobalBarrier graph || IntSet.member 1 deps))
                            assertEqual
                                "only release the occupied slot"
                                (origin == target)
                                (IntSet.member (length setup + 2) deps)
                            forM_ [sql, cut] (assertEqual "both snapshots survive" [[Number 7, Number 1]] <=< execSqliteOrFail)
                    forM_ ["DROP TABLE ix;", "ALTER TABLE ix RENAME TO former;"] $ \release ->
                        check
                            [ "CREATE " <> origin <> "TABLE ix(k INT);"
                            , "INSERT INTO ix VALUES(7);"
                            , "CREATE TABLE snap AS SELECT k FROM ix;"
                            ]
                            release
                            [ "CREATE " <> target <> "TABLE t(k INT);"
                            , "CREATE UNIQUE INDEX " <> newIndex <> " ON t(k);"
                            , "INSERT OR IGNORE INTO t VALUES(1),(1);"
                            , "SELECT snap.k,t.k FROM snap,t;"
                            ]
                    forM_ ["DROP INDEX " <> oldIndex <> ";", "DROP TABLE t;"] $ \release ->
                        check
                            [ "CREATE " <> origin <> "TABLE t(k INT);"
                            , "CREATE UNIQUE INDEX ix ON t(k);"
                            , "INSERT OR IGNORE INTO t VALUES(1),(1);"
                            , "CREATE TABLE snap AS SELECT k FROM t;"
                            ]
                            release
                            [ "CREATE " <> target <> "TABLE ix(k INT);"
                            , "INSERT INTO ix VALUES(7);"
                            , "SELECT ix.k,snap.k FROM ix,snap;"
                            ]
        , testCase "SQLite DROP INDEX temp.ix finds an implicit temporary index beside main.ix" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); INSERT INTO x VALUES(1); CREATE UNIQUE INDEX ix ON x(k);"
                        , "CREATE TEMP TABLE x(k INT); INSERT INTO x VALUES(2); CREATE UNIQUE INDEX ix ON x(k);"
                        , "DROP INDEX temp.ix;"
                        , "INSERT OR IGNORE INTO main.x VALUES(1); INSERT OR IGNORE INTO temp.x VALUES(2);"
                        , "SELECT m.k,t.k FROM main.x m,temp.x t;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice SQLite sql 10
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "temporary index release" (IntSet.member 7 deps)
            assertEqual "slice" [[Number 1, Number 2], [Number 1, Number 2]] =<< execSqliteOrFail cut
        , testCase "SQLite plain writes can create duplicates after DROP INDEX" $ do
            let check action expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE x(k INT); CREATE UNIQUE INDEX ix ON x(k);"
                                , "INSERT INTO x VALUES(1),(2); DROP INDEX ix;"
                                , action
                                , "SELECT k FROM x ORDER BY k;"
                                ]
                    (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertBool "uniqueness removed before write" (IntSet.member 4 deps)
                    assertEqual "original" expected =<< execSqliteOrFail sql
                    assertEqual "slice" expected =<< execSqliteOrFail cut
            check "INSERT INTO x VALUES(1);" [[Number 1], [Number 1], [Number 2]]
            check "UPDATE x SET k=1;" [[Number 1], [Number 1]]
        , testCase "SQLite an index name can move between tables after a release" $ do
            forM_ ["DROP INDEX ix;", "DROP TABLE x;"] $ \release -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE x(k INT); CREATE TABLE y(k INT); CREATE INDEX ix ON x(k);"
                            , "INSERT INTO x VALUES(2); CREATE TABLE snap AS SELECT k FROM x;"
                            , release
                            , "CREATE UNIQUE INDEX ix ON y(k); INSERT INTO y VALUES(3);"
                            , "SELECT snap.k,y.k FROM snap,y;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 9
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "release retained" (IntSet.member 6 deps)
                assertEqual "slice" [[Number 2, Number 3]] =<< execSqliteOrFail cut
        , testCase "SQLite DROP TRIGGER prevents a second firing after a retained write" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT);"
                        , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN INSERT INTO t VALUES(NEW.k); END;"
                        , "INSERT INTO x VALUES(8); DROP TRIGGER tr; INSERT INTO x VALUES(11);"
                        , "SELECT x.k,t.k FROM x,t ORDER BY x.k,t.k;"
                        ]
                expected = [[Number 8, Number 8], [Number 11, Number 8]]
            (_, graph, deps, cut) <- parseAndSlice SQLite sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "release retained" (IntSet.member 5 deps)
            assertEqual "original" expected =<< execSqliteOrFail sql
            assertEqual "slice" expected =<< execSqliteOrFail cut
        , testCase "SQLite consecutive trigger drops retain earlier detachments transitively" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE t(k INT);"
                        , "CREATE TRIGGER a AFTER INSERT ON x BEGIN INSERT INTO t VALUES(NEW.k); END;"
                        , "CREATE TRIGGER b AFTER INSERT ON x BEGIN INSERT INTO t VALUES(NEW.k+1); END;"
                        , "INSERT INTO x VALUES(8); DROP TRIGGER a; DROP TRIGGER b; INSERT INTO x VALUES(11);"
                        , "SELECT x.k,t.k FROM x,t ORDER BY x.k,t.k;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice SQLite sql 9
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "both drops retained" (all (`IntSet.member` deps) [6, 7])
            original <- execSqliteOrFail sql
            assertEqual "slice" original =<< execSqliteOrFail cut
        , testCase "SQLite can reuse a released trigger name on a different table" $ do
            forM_ ["DROP TRIGGER tr;", "DROP TABLE x;"] $ \release -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE x(k INT); CREATE TABLE y(k INT); CREATE TABLE t(k INT);"
                            , "CREATE TRIGGER tr AFTER INSERT ON x BEGIN INSERT INTO t VALUES(NEW.k); END;"
                            , "INSERT INTO x VALUES(8);"
                            , release
                            , "CREATE TRIGGER tr AFTER INSERT ON y BEGIN INSERT INTO t VALUES(NEW.k); END;"
                            , "INSERT INTO y VALUES(11); SELECT k FROM t ORDER BY k;"
                            ]
                    expected = [[Number 8], [Number 11]]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 9
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertBool "release retained" (IntSet.member 6 deps)
                assertEqual "original" expected =<< execSqliteOrFail sql
                assertEqual "slice" expected =<< execSqliteOrFail cut
        , testCase "MATCH retains its FTS source, search term read and function effects" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE VIRTUAL TABLE ft USING fts5(x,y);"
                        , "INSERT INTO ft VALUES ('term','body'),('other','term');"
                        , "CREATE TABLE cfg(q TEXT);"
                        , "INSERT INTO cfg VALUES ('other');"
                        , "UPDATE cfg SET q='term';"
                        , "SELECT x FROM ft WHERE x MATCH (SELECT q FROM cfg) ORDER BY x;"
                        ]
            (parsed, _, deps, _) <- parseAndSlice SQLite sql 6
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            facts <- singleUnitFacts parsed 6
            let names = [nameText (nameRefName (readSource r)) | ReadOp r <- factOps facts]
            assertBool "both operands keep their source reads" (all (`elem` names) ["ft", "cfg"])
            assertBool "do not assume the SQLite match() implementation is pure" (factReadsSessionConfig facts)
            assertBool "both source mutations reach the result" (all (`IntSet.member` deps) [2, 5])
        , testCase "permanent CREATE VIEW ignores TEMP TABLE shadow and slice executes identically" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE s (a INT);"
                        , "INSERT INTO s VALUES (10);"
                        , "CREATE TEMP TABLE s (a INT);"
                        , "INSERT INTO s VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "CREATE VIEW v AS SELECT a FROM s;"
                        , "SELECT a FROM v;"
                        ]
            fullRows <- execSqliteOrFail sql
            assertEqual "live SQLite permanent view reads permanent s" [[Number 10]] fullRows
            (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "retains CREATE TABLE s" (IntSet.member 1 deps)
            assertBool "retains INSERT INTO s VALUES (10)" (IntSet.member 2 deps)
            assertBool "excludes CREATE TEMP TABLE s" (not (IntSet.member 3 deps))
            assertBool "excludes INSERT INTO TEMP s" (not (IntSet.member 4 deps))
            assertBool "excludes unrelated noise" (not (IntSet.member 5 deps))
            assertBool "retains CREATE VIEW v" (IntSet.member 6 deps)
            sliceRows <- execSqliteOrFail sliceSql
            assertEqual "slice produces identical live SQLite result" fullRows sliceRows
        , testCase "SQLite rewrites only references owned by the table or column being renamed" $ do
            let table = ("TO moved", "moved SET v=55;")
                column = ("COLUMN v TO changed", "t SET changed=55;")
            forM_
                [ ("", "main", table, 55, 9)
                , ("", "temp", table, 33, 6)
                , ("", "main", column, 55, 9)
                , ("", "temp", column, 33, 6)
                , ("TEMP ", "main", table, 44, 7)
                , ("TEMP ", "temp", table, 55, 9)
                , ("TEMP ", "main", column, 44, 7)
                ]
                $ \(owner, target, (rename, write), expected, sourceWrite) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(k INT,v INT);"
                                , "INSERT INTO t VALUES(1,11);"
                                , "CREATE TEMP TABLE t(k INT,v INT);"
                                , "INSERT INTO t VALUES(2,22);"
                                , "CREATE " <> owner <> "VIEW vw AS SELECT v AS z FROM t WHERE k>2;"
                                , "UPDATE main.t SET k=3,v=33;"
                                , "UPDATE t SET k=4,v=44;"
                                , "ALTER TABLE " <> target <> ".t RENAME " <> rename <> ";"
                                , "UPDATE " <> target <> "." <> write
                                , "SELECT z FROM vw;"
                                ]
                    fullRows <- execSqliteOrFail sql
                    assertEqual
                        "read through view namespace"
                        [[Number expected]]
                        fullRows
                    (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 10
                    assertBool
                        "keep the source's value"
                        (IntSet.member sourceWrite deps)
                    sliceRows <- execSqliteOrFail sliceSql
                    assertEqual "rename preserves source bindings" fullRows sliceRows
        , testCase "DROP TABLE removes TEMP shadow first and keeps permanent table intact" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE s (a INT);"
                        , "INSERT INTO s VALUES (10);"
                        , "CREATE TEMP TABLE s (a INT);"
                        , "INSERT INTO s VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "DROP TABLE s;"
                        , "SELECT a FROM s;"
                        ]
            fullRows <- execSqliteOrFail sql
            assertEqual "live SQLite keeps permanent s after DROP TABLE s" [[Number 10]] fullRows
            (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "excludes unrelated noise" (not (IntSet.member 5 deps))
            sliceRows <- execSqliteOrFail sliceSql
            assertEqual "slice matches live SQLite result" fullRows sliceRows
        , testCase
            "SQLite hidden state: dependency slices preserve temp_store, counters, and sequence results"
            $ do
                let tempStore =
                        [ "PRAGMA temp_store = MEMORY;"
                        , "CREATE TEMP TABLE t (a INT);"
                        , "CREATE TABLE main.t (a INT);"
                        , "INSERT INTO main.t VALUES (1);"
                        , "INSERT INTO temp.t VALUES (2);"
                        , "PRAGMA temp_store = FILE;"
                        , "SELECT a FROM t;"
                        ]
                    setup = ["CREATE TABLE t(id INTEGER PRIMARY KEY AUTOINCREMENT);", "INSERT INTO t VALUES (42);"]
                    counters = setup ++ ["SELECT changes(), total_changes(), last_insert_rowid();"]
                    sequenceRead = setup ++ ["DELETE FROM t;", "SELECT name, seq FROM main.sqlite_sequence;"]
                    cases =
                        [ (tempStore, 4, [[Number 1]])
                        , (counters, 2, [[Number 1, Number 1, Number 42]])
                        , (sequenceRead, 2, [[String "t", Number 42]])
                        ]
                forM_ cases \(statements, predecessor, expected) -> do
                    let sql = BSC.unlines statements
                    (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql (length statements)
                    assertBool "hidden state is fenced" (graphHasGlobalBarrier graph)
                    assertBool "the slice retains the relevant prior write" (IntSet.member predecessor deps)
                    assertEqual "original SQLite result" expected =<< execSqliteOrFail sql
                    assertEqual "slice preserves the SQLite result" expected =<< execSqliteOrFail sliceSql
        , testCase "SQLite generated column reads keep source updates and drop unrelated writes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT, noise INT, b INT GENERATED ALWAYS AS(a * 2) STORED);"
                        , "INSERT INTO t(a, noise) VALUES (1, 0);"
                        , "UPDATE t SET a = 3;"
                        , "UPDATE t SET noise = 99;"
                        , "SELECT b FROM t;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 5
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "source update retained" (IntSet.member 3 deps)
            assertBool "unrelated update excluded" (not (IntSet.member 4 deps))
            assertEqual "original result" [[Number 6]] =<< execSqliteOrFail sql
            assertEqual "slice result" [[Number 6]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite generated column chains follow renamed inputs and outputs" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT, b INT AS(a * 2) VIRTUAL, c INT AS(b + 1) STORED);"
                        , "INSERT INTO t(a) VALUES (1);"
                        , "ALTER TABLE t RENAME COLUMN a TO src;"
                        , "ALTER TABLE t RENAME COLUMN b TO derived;"
                        , "UPDATE t SET src = 4;"
                        , "SELECT c FROM t;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 6
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "transitive source update retained" (IntSet.member 5 deps)
            assertEqual "original result" [[Number 9]] =<< execSqliteOrFail sql
            assertEqual "slice result" [[Number 9]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite generated column add after drop replaces the old inputs" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT, z INT, b INT AS(a * 2) VIRTUAL);"
                        , "INSERT INTO t(a, z) VALUES (1, 1);"
                        , "ALTER TABLE t DROP COLUMN b;"
                        , "ALTER TABLE t ADD COLUMN b INT AS(z * 2) VIRTUAL;"
                        , "UPDATE t SET a = 3;"
                        , "UPDATE t SET z = 4;"
                        , "SELECT b FROM t;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "new source update retained" (IntSet.member 6 deps)
            assertBool "old source update excluded" (not (IntSet.member 5 deps))
            assertEqual "original result" [[Number 8]] =<< execSqliteOrFail sql
            assertEqual "slice result" [[Number 8]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite rowid storage aliases work both ways without generated columns"
            $ forM_
                [ ("id INTEGER PRIMARY KEY,p INT", "rowid", "id", True, 42)
                , ("id INTEGER PRIMARY KEY,p INT", "id", "_rowid_", True, 42)
                , ("id INT,p INT", "_rowid_", "oid", True, 42)
                , ("id INTEGER PRIMARY KEY,rowid INT", "rowid", "oid", False, 1)
                , ("id INTEGER PRIMARY KEY,rowid INT", "_rowid_", "rowid", False, 7)
                ]
            $ \(cols, written, projected, kept, value) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE noise(x INT);"
                            , "CREATE TABLE t(" <> cols <> ");"
                            , "INSERT INTO t VALUES(1,7);"
                            , "UPDATE t SET " <> written <> "=42;"
                            , "SELECT " <> projected <> " FROM t;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice SQLite sql 5
                assertBool "no global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
                assertEqual (BSC.unpack sql) kept (IntSet.member 4 deps)
                forM_ [sql, sliced] (assertEqual (BSC.unpack sql) [[Number value]] <=< execSqliteOrFail)
        , testCase "SQLite INSERT RETURNING can observe a prior change of maximum rowid" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(p INT);"
                        , "INSERT INTO t VALUES(1);"
                        , "UPDATE t SET rowid=42;"
                        , "UPDATE t SET p=19;"
                        , "INSERT INTO t VALUES(3) RETURNING rowid;"
                        ]
            (_, graph, deps, sliced) <- parseAndSlice SQLite sql 5
            assertBool "retain the changed rowid" (IntSet.member 3 deps)
            assertBool "not a whole-row read" (not (graphHasGlobalBarrier graph) && IntSet.notMember 4 deps)
            forM_ [sql, sliced] (assertEqual "next rowid" [[Number 43]] <=< execSqliteOrFail)
        , testCase "SQLite ON UPDATE CASCADE follows rowid storage, not SET spelling" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise(x INT);"
                        , "PRAGMA foreign_keys=ON;"
                        , "CREATE TABLE t(id INTEGER PRIMARY KEY);"
                        , "CREATE TABLE ch(pid INT REFERENCES t(id) ON UPDATE CASCADE);"
                        , "INSERT INTO t VALUES(1);"
                        , "INSERT INTO ch VALUES(1);"
                        , "UPDATE t SET oid=42;"
                        , "SELECT pid FROM ch;"
                        ]
            (_, graph, deps, sliced) <- parseAndSlice SQLite sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
            assertBool "parent update retained" (IntSet.member 7 deps)
            forM_ [sql, sliced] (assertEqual "cascaded key" [[Number 42]] <=< execSqliteOrFail)
        , testCase "a generated parent key propagates UPDATE effects, not unrelated assignments" $
            forM_ ["VIRTUAL", "STORED"] $ \storage ->
                forM_ [("CASCADE", 7), ("SET NULL", 0)] $ \(action, expected) -> do
                    let sql =
                            BSC.unlines
                                [ "PRAGMA foreign_keys=ON;"
                                , "CREATE TABLE p(a INT,spare INT,g INT AS (a+1) " <> storage <> " UNIQUE);"
                                , "CREATE TABLE c(k INT REFERENCES p(g) ON UPDATE " <> action <> ");"
                                , "INSERT INTO p(a,spare) VALUES(1,2);"
                                , "INSERT INTO c VALUES(2);"
                                , "UPDATE p SET a=6;"
                                , "UPDATE p SET spare=99;"
                                , "SELECT coalesce(k,0) FROM c;"
                                ]
                    (_, graph, deps, cut) <- parseAndSlice SQLite sql 8
                    assertBool
                        "only the generated-key write"
                        (not (graphHasGlobalBarrier graph) && IntSet.member 6 deps && IntSet.notMember 7 deps)
                    forM_ [sql, cut] (assertEqual "foreign key action" [[Number expected]] <=< execSqliteOrFail)
        , testCase "stored writes follow rowid aliases and generated chains without changing UPDATE OF" $ do
            let setup =
                    [ "PRAGMA foreign_keys=ON;"
                    , "CREATE TABLE p(a INTEGER PRIMARY KEY,b INT AS (a+1),g INT AS (b+1) STORED UNIQUE);"
                    , "CREATE TABLE c(k INT REFERENCES p(g) ON UPDATE CASCADE);"
                    , "CREATE TABLE log(k INT);"
                    , "CREATE TRIGGER tr AFTER UPDATE OF g ON p BEGIN INSERT INTO log VALUES(9); END;"
                    , "INSERT INTO p(a) VALUES(1);"
                    , "INSERT INTO c VALUES(3);"
                    , "UPDATE p SET rowid=6;"
                    ]
            forM_ [("SELECT k FROM c;", [[Number 8]], True), ("SELECT k FROM log;", [], False)] $ \(query, expected, keep) -> do
                let sql = BSC.unlines (setup ++ [query])
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 9
                assertBool "no barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "literal trigger targets" keep (IntSet.member 8 deps)
                forM_ [sql, cut] (assertEqual "native result" expected <=< execSqliteOrFail)
        , testCase "SQLite generated column sourced from INTEGER PRIMARY KEY keeps rowid writes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INTEGER PRIMARY KEY, b INT AS(id * 2) STORED);"
                        , "INSERT INTO t(id) VALUES (1);"
                        , "UPDATE t SET rowid = 4;"
                        , "SELECT b FROM t;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 4
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "rowid update retained" (IntSet.member 3 deps)
            assertEqual "original result" [[Number 8]] =<< execSqliteOrFail sql
            assertEqual "slice result" [[Number 8]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite generated column dependencies distinguish shadowed and real rowid aliases" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INTEGER PRIMARY KEY, rowid INT, b INT AS(id * 2) STORED);"
                        , "INSERT INTO t(id, rowid) VALUES (1, 0);"
                        , "UPDATE t SET rowid = 99;"
                        , "UPDATE t SET _rowid_ = 4;"
                        , "SELECT b FROM t;"
                        ]
            (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 5
            assertBool "the declared rowid column does not affect b" (not (IntSet.member 3 deps))
            assertBool "the unshadowed alias changes id" (IntSet.member 4 deps)
            assertEqual "original result" [[Number 8]] =<< execSqliteOrFail sql
            assertEqual "slice result" [[Number 8]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite UPSERT keeps the ON UPDATE cascade and its child trigger" $ do
            let setup =
                    [ "PRAGMA foreign_keys = ON;"
                    , "CREATE TABLE p(k INTEGER PRIMARY KEY, payload INT);"
                    , "CREATE TABLE c(v REFERENCES p(k) ON UPDATE CASCADE);"
                    , "CREATE TABLE cascade_log(v INT);"
                    , "CREATE TRIGGER cu AFTER UPDATE ON c BEGIN INSERT INTO cascade_log VALUES(NEW.v); END;"
                    , "INSERT INTO p VALUES(1,0);"
                    , "INSERT INTO c VALUES(1);"
                    , "CREATE TABLE noise(v INT);"
                    , "INSERT INTO p VALUES(1,0) ON CONFLICT(k) DO UPDATE SET k=2;"
                    ]
            forM_ ["SELECT v FROM c;", "SELECT v FROM cascade_log;"] \query -> do
                let sql = BSC.unlines (setup ++ [query])
                (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 10
                let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                assertEqual
                    "dump-facts cascade expansion also sees the filtered child update"
                    [UpdateWrite UpdateFilteredRows]
                    (map dataWriteKind (Map.findWithDefault [] (StatementId 9) effects))
                assertBool "UPSERT stays in the slice" (IntSet.member 9 deps)
                assertBool "unrelated table remains removable" (not (IntSet.member 8 deps))
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "SQLite cascades the new key" [[Number 2]] =<< execSqliteOrFail sql
                assertEqual "slice preserves the cascade" [[Number 2]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite UPSERT can INSERT or UPDATE but does not DELETE" $ do
            let setup =
                    [ "CREATE TABLE p(k INTEGER PRIMARY KEY, payload INT);"
                    , "CREATE TABLE inserted(v INT);"
                    , "CREATE TABLE updated(v INT);"
                    , "CREATE TABLE deletions(v INT);"
                    , "CREATE TRIGGER pi AFTER INSERT ON p BEGIN INSERT INTO inserted VALUES(NEW.k); END;"
                    , "CREATE TRIGGER pu AFTER UPDATE ON p BEGIN INSERT INTO updated VALUES(NEW.payload); END;"
                    , "CREATE TRIGGER pd AFTER DELETE ON p BEGIN INSERT INTO deletions VALUES(OLD.k); END;"
                    , "INSERT INTO p VALUES(1,0);"
                    , "INSERT INTO p(k,payload) VALUES(1,7),(2,9) ON CONFLICT(k) DO UPDATE SET payload=excluded.payload;"
                    ]
                cases =
                    [ ("SELECT v FROM inserted ORDER BY v;", [[Number 1], [Number 2]], True)
                    , ("SELECT v FROM updated;", [[Number 7]], True)
                    , ("SELECT v FROM deletions;", [], False)
                    ]
            forM_ cases \(query, expected, keepUpsert) -> do
                let sql = BSC.unlines (setup ++ [query])
                (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 10
                assertEqual
                    "only INSERT and UPDATE triggers depend on UPSERT"
                    keepUpsert
                    (IntSet.member 9 deps)
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "SQLite result" expected =<< execSqliteOrFail sql
                assertEqual "slice preserves result" expected =<< execSqliteOrFail sliceSql
        , testCase "SQLite UPSERT proposed key is not a foreign-key UPDATE" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = ON;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY, payload INT);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON UPDATE CASCADE);"
                        , "INSERT INTO p VALUES(1,0);"
                        , "INSERT INTO c VALUES(1);"
                        , "INSERT INTO p(k,payload) VALUES(1,7) ON CONFLICT(k) DO UPDATE SET payload=7;"
                        , "SELECT v FROM c;"
                        ]
            (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
            let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            assertBool "no potential child write" (Map.notMember (StatementId 6) effects)
            assertBool "UPSERT does not change the child's key" (not (IntSet.member 6 deps))
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertEqual "SQLite child is unaffected" [[Number 1]] =<< execSqliteOrFail sql
            assertEqual "slice preserves result" [[Number 1]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite DO NOTHING has no UPDATE effect" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(k INTEGER PRIMARY KEY, payload INT);"
                        , "CREATE TABLE updated(v INT);"
                        , "CREATE TRIGGER pu AFTER UPDATE ON p BEGIN INSERT INTO updated VALUES(NEW.payload); END;"
                        , "INSERT INTO p VALUES(1,0);"
                        , "INSERT INTO p VALUES(1,7) ON CONFLICT(k) DO NOTHING;"
                        , "SELECT v FROM updated;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 6
            assertBool "DO NOTHING is not an UPDATE" (not (IntSet.member 5 deps))
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertEqual "SQLite does not fire the update trigger" [] =<< execSqliteOrFail sql
            assertEqual "slice preserves result" [] =<< execSqliteOrFail sliceSql
        , testCase "SQLite UPSERT inside an inline trigger retains its possible UPDATE" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(k INTEGER PRIMARY KEY, payload INT);"
                        , "CREATE TABLE input(k INT);"
                        , "CREATE TABLE updated(v INT);"
                        , "CREATE TRIGGER pu AFTER UPDATE ON p BEGIN INSERT INTO updated VALUES(NEW.payload); END;"
                        , "CREATE TRIGGER replay AFTER INSERT ON input BEGIN"
                        , "  INSERT INTO p VALUES(NEW.k,7) ON CONFLICT(k) DO UPDATE SET payload=excluded.payload;"
                        , "END;"
                        , "INSERT INTO p VALUES(1,0);"
                        , "INSERT INTO input VALUES(1);"
                        , "SELECT v FROM updated;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 8
            assertBool "effect from nested UPSERT keeps the outer INSERT" (IntSet.member 7 deps)
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertEqual "SQLite fires the nested update trigger" [[Number 7]] =<< execSqliteOrFail sql
            assertEqual "slice preserves result" [[Number 7]] =<< execSqliteOrFail sliceSql
        , testGroup
            "SQLite primary key nullability"
            [ testGroup "NULL is stored in the key" $
                map
                    (sqlitePrimaryKeyNullTest (Right [[Null], [Null]]))
                    [ ("inline TEXT", "(k TEXT PRIMARY KEY)", ["k"], [False])
                    , ("inline INT", "(k INT PRIMARY KEY)", ["k"], [False])
                    , ("sized INTEGER with COLLATE", "(k INTEGER(8) COLLATE BINARY PRIMARY KEY)", ["k"], [False])
                    , ("type modifier with COLLATE", "(k INTEGER UNSIGNED COLLATE BINARY PRIMARY KEY)", ["k"], [False])
                    , ("inline DESC with COLLATE", "(k INTEGER COLLATE BINARY PRIMARY KEY DESC)", ["k"], [False])
                    , ("sized INTEGER", "(k INTEGER(8) PRIMARY KEY)", ["k"], [False])
                    ,
                        ( "inline INTEGER DESC"
                        , "(k INTEGER CONSTRAINT pk PRIMARY KEY DESC ON CONFLICT IGNORE)"
                        , ["k"]
                        , [False]
                        )
                    , ("table TEXT key", "(k TEXT, PRIMARY KEY(k))", ["k"], [False])
                    , ("table composite key", "(k INTEGER, j TEXT, PRIMARY KEY(k,j))", ["k", "j"], [False, False])
                    ]
            , testGroup "NULL becomes a generated non-null rowid" $
                map
                    (sqlitePrimaryKeyNullTest (Right [[Number 1], [Number 2]]))
                    [ ("inline INTEGER ASC", "(k INTEGER PRIMARY KEY ASC)", ["k"], [True])
                    , ("COLLATE before PRIMARY KEY", "(k INTEGER COLLATE BINARY PRIMARY KEY)", ["k"], [True])
                    , ("COLLATE after PRIMARY KEY", "(k INTEGER PRIMARY KEY COLLATE BINARY)", ["k"], [True])
                    , ("repeated COLLATE", "(k INTEGER COLLATE BINARY COLLATE \"NOCASE\" PRIMARY KEY)", ["k"], [True])
                    , ("quoted declared type", "(k \"integer\" PRIMARY KEY)", ["k"], [True])
                    , ("table INTEGER DESC", "(k INTEGER, PRIMARY KEY(k DESC))", ["k"], [True])
                    ]
            , testGroup "NULL is rejected" $
                map
                    (sqlitePrimaryKeyNullTest (Left "NOT NULL constraint failed"))
                    [ ("explicit NOT NULL", "(k TEXT NOT NULL PRIMARY KEY)", ["k"], [True])
                    , ("STRICT inline TEXT", "(k TEXT PRIMARY KEY, j TEXT) STRICT", ["k"], [True, False])
                    , ("STRICT INTEGER DESC", "(k INTEGER PRIMARY KEY DESC) STRICT", ["k"], [True])
                    ,
                        ( "WITHOUT ROWID composite"
                        , "(k INTEGER, j TEXT, n INT, PRIMARY KEY(k,j)) WITHOUT ROWID"
                        , ["k", "j"]
                        , [True, True, False]
                        )
                    , ("STRICT and WITHOUT ROWID", "(k INTEGER PRIMARY KEY) STRICT, WITHOUT ROWID", ["k"], [True])
                    ]
            ]
        , testCase "SQLite declared IGNORE probes the live key without reading spare columns" $
            forM_ ["k INT CONSTRAINT uq UNIQUE", "k INT, g INT AS (k+1) UNIQUE"] \key -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(" <> key <> " ON CONFLICT IGNORE,p INT,spare INT);"
                            , "INSERT INTO t(k,p) VALUES(1,2);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=9;"
                            , "INSERT INTO t(k,p) VALUES(42,7);"
                            , "SELECT p FROM t;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 6
                assertBool "no fence" (not (graphHasGlobalBarrier graph))
                assertEqual "only the key input matters" (IntSet.fromList [1, 2, 3, 5, 6]) deps
                forM_ [sql, cut] (assertEqual "duplicate skipped" [[Number 2]] <=< execSqliteOrFail)
        , testCase "SQLite declared IGNORE can skip an unfiltered overwrite" $
            forM_ [("UNIQUE", "1"), ("NOT NULL", "NULL")] \(constraint, value) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT " <> constraint <> " ON CONFLICT IGNORE,p INT);"
                            , "INSERT INTO t VALUES(1,2),(3,4);"
                            , "UPDATE t SET p=8;"
                            , "UPDATE t SET k=" <> value <> ",p=9;"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice SQLite sql 5
                assertBool "no fence" (not (graphHasGlobalBarrier graph))
                assertBool "possible skipped assignment" (IntSet.member 3 deps)
                let expected = [[Number 8], [Number (if constraint == "UNIQUE" then 9 else 8)]]
                forM_ [sql, cut] (assertEqual "old value survives" expected <=< execSqliteOrFail)
        , testCase "SQLite declared REPLACE can delete a conflicting row on INSERT or UPDATE" $
            forM_
                [ ("INSERT INTO t VALUES(1,7);", True)
                , ("UPDATE t SET k=1 WHERE k=2;", True)
                , ("INSERT OR IGNORE INTO t VALUES(1,7);", False)
                , ("INSERT INTO t VALUES(1,7) ON CONFLICT DO NOTHING;", False)
                , ("INSERT INTO t VALUES(1,7) ON CONFLICT DO UPDATE SET p=7;", False)
                , ("UPDATE OR IGNORE t SET k=1 WHERE k=2;", False)
                ]
                \(stmt, replaces) -> do
                    let sql =
                            BSC.unlines
                                [ "PRAGMA foreign_keys=ON;"
                                , "CREATE TABLE t(old INT PRIMARY KEY ON CONFLICT REPLACE,p INT);"
                                , "ALTER TABLE t RENAME COLUMN old TO k;"
                                , "CREATE TABLE c(v REFERENCES t(k) ON DELETE CASCADE);"
                                , "INSERT INTO t VALUES(1,2),(2,3);"
                                , "INSERT INTO c VALUES(1);"
                                , stmt
                                , "SELECT v FROM c;"
                                ]
                    (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 8
                    let cascades = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                    assertBool "no fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "possible FK action" replaces (Map.member (StatementId 7) cascades)
                    assertEqual "only a possible replacement affects c" replaces (IntSet.member 7 deps)
                    forM_ [sql, cut] (assertEqual "child rows" [[Number 1] | not replaces] <=< execSqliteOrFail)
        , testCase "SQLite REPLACE and INSERT OR REPLACE keep their implicit cascade" $ do
            forM_ ["REPLACE", "INSERT OR REPLACE"] \command -> do
                let sql =
                        BSC.unlines
                            [ "PRAGMA foreign_keys = ON;"
                            , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                            , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                            , "INSERT INTO p VALUES(1);"
                            , "INSERT INTO c VALUES(1),(NULL);"
                            , "CREATE TABLE noise(v INT);"
                            , command <> " INTO p VALUES(1);"
                            , "SELECT v FROM c ORDER BY v;"
                            ]
                (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 8
                let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                assertEqual "census shows filtered child delete" [DeleteWrite DeleteFilteredRows] $
                    map dataWriteKind (Map.findWithDefault [] (StatementId 7) effects)
                assertBool "REPLACE stays in the slice" (IntSet.member 7 deps)
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertBool "unrelated table remains removable" (not (IntSet.member 6 deps))
                assertEqual "nullable child row survives" [[Null]] =<< execSqliteOrFail sql
                assertEqual "slice preserves the cascade" [[Null]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite inherited INSERT OR REPLACE can cascade through a trigger" $ do
            forM_ ["INSERT OR REPLACE", "REPLACE"] $ \outer ->
                forM_ ["INSERT", "INSERT OR IGNORE"] $ \inner -> do
                    let sql =
                            BSC.unlines
                                [ "PRAGMA foreign_keys=ON;"
                                , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                                , "CREATE TABLE c(k INT REFERENCES p(k) ON DELETE CASCADE);"
                                , "INSERT INTO p VALUES(1);"
                                , "INSERT INTO c VALUES(1);"
                                , "CREATE TABLE src(k INT);"
                                , "CREATE TRIGGER tr AFTER INSERT ON src BEGIN " <> inner <> " INTO p VALUES(1); END;"
                                , outer <> " INTO src VALUES(1);"
                                , "SELECT count(*) FROM c;"
                                ]
                    (parsed, graph, deps, cut) <- parseAndSlice SQLite sql 9
                    assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "implicit delete without global fallback" (not (graphHasGlobalBarrier graph))
                    assertBool "keep trigger invocation" (IntSet.member 8 deps)
                    assertEqual "original cascade" [[Number 0]] =<< execSqliteOrFail sql
                    assertEqual "slice cascade" [[Number 0]] =<< execSqliteOrFail cut
        , testCase "SQLite INSERT OR policy distinguishes two paths to one trigger" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys=ON;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(k INT REFERENCES p(k) ON DELETE CASCADE);"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "CREATE TABLE src(k INT);"
                        , "CREATE TABLE bridge(k INT);"
                        , "CREATE TRIGGER tr AFTER INSERT ON bridge BEGIN INSERT INTO p VALUES(NEW.k); END;"
                        , "CREATE TRIGGER step AFTER INSERT ON src BEGIN "
                            <> "INSERT INTO bridge VALUES(2); INSERT OR REPLACE INTO bridge VALUES(1); END;"
                        , "INSERT INTO src VALUES(1);"
                        , "SELECT count(*) FROM c;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice SQLite sql 11
            assertBool "nested REPLACE needs no global fallback" (not (graphHasGlobalBarrier graph))
            assertBool "keep outer invocation" (IntSet.member 10 deps)
            assertEqual "original cascade" [[Number 0]] =<< execSqliteOrFail sql
            assertEqual "slice cascade" [[Number 0]] =<< execSqliteOrFail cut
        , testCase "SQLite INSERT conflict inheritance is not UPSERT or an unmatched trigger" $ do
            let check event body invocation fenced expected = do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE src(k INT UNIQUE);"
                                , "CREATE TABLE log(k INT UNIQUE,v INT);"
                                , "INSERT INTO log VALUES(1,10);"
                                , "CREATE TRIGGER tr AFTER " <> event <> " ON src BEGIN " <> body <> "; END;"
                                , invocation
                                , "SELECT v FROM log;"
                                ]
                    (parsed, graph, _, cut) <- parseAndSlice SQLite sql 6
                    assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertEqual "only an inherited policy fences" fenced (graphHasGlobalBarrier graph)
                    assertEqual "native original" [[Number expected]] =<< execSqliteOrFail sql
                    assertEqual "slice" [[Number expected]] =<< execSqliteOrFail cut
                replace = "INSERT OR REPLACE INTO log VALUES(1,20)"
                ignore = "INSERT OR IGNORE INTO src VALUES(1);"
            check "INSERT" replace ignore True 10
            check "INSERT" replace "INSERT INTO src VALUES(1) ON CONFLICT DO NOTHING;" False 20
            check "INSERT" replace "INSERT INTO src VALUES(1) ON CONFLICT(k) DO NOTHING;" False 20
            check "UPDATE" replace ignore False 10
            check "INSERT" "SELECT 1" ignore False 10
        , testCase "SQLite INSERT UPSERT forces ABORT in an UPDATE trigger" $ do
            let upsert = "INSERT INTO src VALUES(1,0) ON CONFLICT(k) DO UPDATE SET v=2;"
                nested =
                    [ "CREATE TABLE other(v INT);"
                    , "CREATE TRIGGER step AFTER INSERT ON other BEGIN " <> upsert <> " END;"
                    , "INSERT INTO other VALUES(1);"
                    ]
            forM_ [[upsert], nested] $ \invocation -> do
                let statements =
                        [ "CREATE TABLE box(k INTEGER PRIMARY KEY);"
                        , "INSERT INTO box VALUES(1);"
                        , "CREATE TABLE src(k INT UNIQUE,v INT);"
                        , "INSERT INTO src VALUES(1,0);"
                        , "CREATE TRIGGER tr AFTER UPDATE ON src BEGIN INSERT OR IGNORE INTO box VALUES(1); END;"
                        ]
                            ++ invocation
                            ++ ["SELECT 42;"]
                    sql = BSC.unlines statements
                (parsed, graph, _, cut) <- parseAndSlice SQLite sql (length statements)
                assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "DO UPDATE overrides the trigger's OR IGNORE" (graphHasGlobalBarrier graph)
                forM_ [sql, cut] $ \script -> do
                    result <- executeSqliteCandidate script
                    case result of
                        Left _ -> pure ()
                        Right rows -> assertFailure ("lost uniqueness error: " <> show rows)
        , testCase "SQLite REPLACE foreign keys and recursive triggers are independent" $ do
            forM_ [False, True] \recursive -> do
                let setup =
                        [ "PRAGMA foreign_keys = ON;"
                        , "PRAGMA recursive_triggers = " <> (if recursive then "ON;" else "OFF;")
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                        , "CREATE TABLE parent_log(v INT);"
                        , "CREATE TABLE child_log(v INT);"
                        , "CREATE TRIGGER pd AFTER DELETE ON p BEGIN INSERT INTO parent_log VALUES(OLD.k); END;"
                        , "CREATE TRIGGER cd AFTER DELETE ON c BEGIN INSERT INTO child_log VALUES(OLD.v); END;"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "REPLACE INTO p VALUES(1);"
                        ]
                    cases =
                        [ ("SELECT v FROM parent_log;", recursive)
                        , ("SELECT v FROM child_log;", True)
                        ]
                    -- Isolate modeled edges from the pre-existing recursion
                    -- fence so that the fence cannot make the test pass.
                    omitRecursiveFence unit =
                        unit {unitFacts = clearFence <$> unitFacts unit}
                    clearFence facts
                        | SetSqliteRecursiveTriggers (Just recursive) `elem` factSession sem =
                            facts {factSemantics = sem {factBarriers = []}}
                        | otherwise = facts
                        where
                            sem = factSemantics facts
                forM_ cases \(query, keepsReplace) -> do
                    let sql = BSC.unlines (setup ++ [query])
                    (parsed, graph, _, sliceSql) <- parseAndSlice SQLite sql 12
                    let modeled = analyzeStatements (parsedInitialSession parsed) (map omitRecursiveFence (parsedUnits parsed))
                        expected = [[Number 1] | keepsReplace]
                    assertBool "existing PRAGMA fence remains" (graphHasGlobalBarrier graph)
                    assertBool "only the existing PRAGMA fence was removed" (not (graphHasGlobalBarrier modeled))
                    assertEqual "the modeled graph keeps REPLACE only for an affected trigger" keepsReplace $
                        IntSet.member 11 (backwardSliceFast 12 modeled)
                    assertEqual "native trigger behavior" expected =<< execSqliteOrFail sql
                    assertEqual "slice preserves trigger behavior" expected =<< execSqliteOrFail sliceSql
        , testCase "SQLite REPLACE does not cascade with foreign_keys OFF" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = OFF;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "INSERT OR REPLACE INTO p VALUES(1);"
                        , "SELECT v FROM c;"
                        ]
            (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "REPLACE can be sliced away" (not (IntSet.member 6 deps))
            assertBool "no child write in census" $
                Map.notMember (StatementId 6) (cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed))
            assertEqual "child remains" [[Number 1]] =<< execSqliteOrFail sql
            assertEqual "slice preserves child" [[Number 1]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite REPLACE resolves a TEMP table before the main table" $ do
            let setup =
                    [ "PRAGMA foreign_keys = ON;"
                    , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                    , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                    , "CREATE TEMP TABLE p(k INTEGER PRIMARY KEY);"
                    , "CREATE TEMP TABLE tc(v REFERENCES p(k) ON DELETE SET NULL);"
                    , "INSERT INTO main.p VALUES(1);"
                    , "INSERT INTO temp.p VALUES(1);"
                    , "INSERT INTO c VALUES(1);"
                    , "INSERT INTO tc VALUES(1);"
                    , "REPLACE INTO p VALUES(1);"
                    ]
            forM_ [("SELECT v FROM c;", False), ("SELECT v FROM tc;", True)] \(query, targetTemp) -> do
                let sql = BSC.unlines (setup ++ [query])
                    expected = if targetTemp then [[Null]] else [[Number 1]]
                (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 11
                let effects = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                assertEqual "census shows only the TEMP child's update" [UpdateWrite UpdateFilteredRows] $
                    map dataWriteKind (Map.findWithDefault [] (StatementId 10) effects)
                assertEqual "temporary target is unambiguous in the dump" ["temp.tc"] $
                    map (nameText . nameRefName . dataWriteTarget) (Map.findWithDefault [] (StatementId 10) effects)
                assertEqual "only TEMP child sees REPLACE" targetTemp (IntSet.member 10 deps)
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "native child value" expected =<< execSqliteOrFail sql
                assertEqual "slice matches native child value" expected =<< execSqliteOrFail sliceSql
        , testCase "SQLite REPLACE through a view does not fire its INSTEAD OF DELETE" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE log(v INT);"
                        , "CREATE VIEW v AS SELECT k FROM p;"
                        , "CREATE TRIGGER vi INSTEAD OF INSERT ON v BEGIN INSERT INTO p VALUES(NEW.k); END;"
                        , "CREATE TRIGGER vd INSTEAD OF DELETE ON v BEGIN INSERT INTO log VALUES(OLD.k); END;"
                        , "REPLACE INTO v VALUES(1);"
                        , "SELECT v FROM log;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "view has no stored row to delete" (not (IntSet.member 6 deps))
            assertEqual "no INSTEAD OF DELETE" [] =<< execSqliteOrFail sql
            assertEqual "slice preserves empty log" [] =<< execSqliteOrFail sliceSql
        , testCase "SQLite DROP TABLE retains cascading deletes and only fires child triggers" $ do
            let setup =
                    [ "PRAGMA foreign_keys = ON;"
                    , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                    , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                    , "CREATE TABLE parent_log(v INT);"
                    , "CREATE TABLE child_log(v INT);"
                    , "CREATE TRIGGER pd AFTER DELETE ON p BEGIN INSERT INTO parent_log VALUES (OLD.k); END;"
                    , "CREATE TRIGGER cd AFTER DELETE ON c BEGIN INSERT INTO child_log VALUES (OLD.v); END;"
                    , "INSERT INTO p VALUES(1);"
                    , "INSERT INTO c VALUES(1), (NULL);"
                    , "CREATE TABLE noise(v INT);"
                    , "DROP TABLE p;"
                    ]
                cases =
                    [ ("SELECT v FROM c ORDER BY v;", [[Null]], True)
                    , ("SELECT v FROM child_log;", [[Number 1]], True)
                    , ("SELECT v FROM parent_log;", [], False)
                    ]
            forM_ cases \(query, expected, keepsDrop) -> do
                let sql = BSC.unlines (setup ++ [query])
                (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 12
                assertBool "known cascade needs no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "only the child and its trigger observe DROP" keepsDrop (IntSet.member 11 deps)
                assertBool "unrelated table excluded" (not (IntSet.member 10 deps))
                assertEqual "original SQLite result" expected =<< execSqliteOrFail sql
                assertEqual "slice preserves result" expected =<< execSqliteOrFail sliceSql
        , testCase "SQLite DROP TABLE SET NULL uses the child's schema despite TEMP shadowing" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = ON;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TEMP TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON DELETE SET NULL);"
                        , "INSERT INTO main.p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "DROP TABLE main.p;"
                        , "SELECT v FROM c;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 8
            assertBool "known SET NULL needs no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "DROP main.p retained despite TEMP.p shadow" (IntSet.member 7 deps)
            assertEqual "original SQLite result" [[Null]] =<< execSqliteOrFail sql
            assertEqual "slice preserves SET NULL" [[Null]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite DROP TABLE does not cascade with foreign_keys OFF" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = OFF;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON DELETE CASCADE);"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "DROP TABLE p;"
                        , "SELECT v FROM c;"
                        ]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
            assertBool "disabled enforcement needs no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "DROP is not a child write" (not (IntSet.member 6 deps))
            assertEqual "original SQLite result" [[Number 1]] =<< execSqliteOrFail sql
            assertEqual "slice preserves the surviving child" [[Number 1]] =<< execSqliteOrFail sliceSql
        , testCase "SQLite DROP TABLE keeps a row-dependent RESTRICT check fenced" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = ON;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(v REFERENCES p(k) ON DELETE RESTRICT);"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "DROP TABLE p;"
                        ]
            (_, graph, deps, _) <- parseAndSlice SQLite sql 6
            assertBool "cannot assume a successful DROP" (graphHasGlobalBarrier graph)
            assertBool "DROP retains the relevant child write" (IntSet.member 5 deps)
        , testCase "SQLite DROP TABLE keeps nested row-dependent checks fenced" $ do
            let sql =
                    BSC.unlines
                        [ "PRAGMA foreign_keys = ON;"
                        , "CREATE TABLE p(k INTEGER PRIMARY KEY);"
                        , "CREATE TABLE c(k INTEGER PRIMARY KEY REFERENCES p(k) ON DELETE CASCADE);"
                        , "CREATE TABLE g(v REFERENCES c(k) ON DELETE RESTRICT);"
                        , "INSERT INTO p VALUES(1);"
                        , "INSERT INTO c VALUES(1);"
                        , "INSERT INTO g VALUES(1);"
                        , "DROP TABLE p;"
                        ]
            (_, graph, deps, _) <- parseAndSlice SQLite sql 8
            assertBool "cannot assume the nested cascade succeeds" (graphHasGlobalBarrier graph)
            assertBool "DROP retains the grandchild write" (IntSet.member 7 deps)
            result <- executeSqliteCandidate sql
            case result of
                Left _ -> pure ()
                Right rows -> assertFailure ("expected native FK rejection, got " <> show rows)
        , testCase "SQLite table-valued PRAGMAs retain schema and index producers, not rows" $ do
            let setup =
                    [ "CREATE TABLE t(x);"
                    , "CREATE INDEX i ON t(x);"
                    , "INSERT INTO t VALUES(1);"
                    , "CREATE TABLE noise(n);"
                    ]
            forM_ ["pragma_table_info('t')", "pragma_table_xinfo('T','main')", "pragma_index_list('t')"] \source -> do
                let sql = BSC.unlines (setup ++ ["SELECT name FROM " <> source <> ";"])
                fullRows <- execSqliteOrFail sql
                (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 5
                facts <- singleUnitFacts parsed 5
                assertEqual
                    "records argument and callable name schema reads"
                    [ReadSchema, ReadSchema]
                    [readMode r | ReadOp r <- factOps facts]
                assertBool "does not add a global barrier" (not (graphHasGlobalBarrier graph))
                assertBool
                    "slice keeps definitions but not writes or noise"
                    ( IntSet.isSubsetOf (IntSet.fromList [1, 5]) deps
                        && IntSet.notMember 3 deps
                        && IntSet.notMember 4 deps
                    )
                assertEqual "the slice replays" fullRows =<< execSqliteOrFail sliceSql
        , testCase "SQLite table-valued PRAGMAs preserve builtin lookup and schema selection" $ do
            forM_ ["main", "temp"] \schema -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(x);"
                            , "CREATE TABLE " <> schema <> ".pragma_table_info(y);"
                            , "SELECT name FROM pragma_table_info('t');"
                            ]
                (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 3
                assertBool "keeps the relation hiding the builtin" (IntSet.member 2 deps)
                forM_ [sql, sliceSql] $
                    executeSqliteCandidate >=> \case
                        Left _ -> pure ()
                        Right rows -> assertFailure ("expected SQLite not-a-function error, got " <> show rows)
            let setup = ["CREATE TABLE main.t(main_col);", "CREATE TEMP TABLE t(temp_col);"]
            forM_
                [ ("'t'", 2)
                , ("'t','main'", 1)
                , ("'t','temp'", 2)
                ]
                \(args, definition) -> do
                    let sql = BSC.unlines (setup ++ ["SELECT name FROM pragma_table_info(" <> args <> ");"])
                    (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 3
                    assertEqual "keeps exactly the selected schema and query" (IntSet.fromList [definition, 3]) deps
                    fullRows <- execSqliteOrFail sql
                    assertEqual "the slice returns the same metadata" fullRows =<< execSqliteOrFail sliceSql
        , testCase "SQLite ignore_check_constraints remains active across rollback" $ do
            forM_ ["ignore_check_constraints", "main.ignore_check_constraints"] \setting -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TEMP TABLE t(v CHECK(v > 0));"
                            , "CREATE TABLE noise(n);"
                            , "BEGIN;"
                            , "PRAGMA " <> setting <> "=ON;"
                            , "ROLLBACK;"
                            , "INSERT INTO temp.t VALUES(-5);"
                            , "SELECT v FROM temp.t;"
                            ]
                native <- execSqliteOrFail sql
                (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 7
                assertBool "retains the enabling setting" (IntSet.member 4 deps)
                assertBool "does not retain unrelated metadata" (IntSet.notMember 2 deps)
                assertBool "scoped setting has no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "CHECK behavior survives replay" native =<< execSqliteOrFail sliceSql
        , testCase "SQLite table-valued PRAGMAs keep literal attached metadata producers" $ do
            let sql =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS aux;"
                        , "CREATE TABLE main.t(main_col);"
                        , "CREATE TABLE aux.t(aux_col);"
                        , "CREATE INDEX aux.i ON t(aux_col);"
                        , "SELECT name FROM pragma_index_list('t','aux');"
                        ]
            fullRows <- execSqliteOrFail sql
            (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 5
            facts <- singleUnitFacts parsed 5
            assertEqual
                "emits schema reads for the target and callable"
                [ReadSchema, ReadSchema]
                [readMode r | ReadOp r <- factOps facts]
            assertBool
                "keeps the attachment, table and index"
                (IntSet.isSubsetOf (IntSet.fromList [1, 3, 4, 5]) deps)
            assertBool "retains the existing external-schema fallback" (graphHasGlobalBarrier graph)
            assertEqual "attached index metadata replays" fullRows =<< execSqliteOrFail sliceSql
        , testCase "table metadata pragmas preserve SQLite schema and TEMP lookup in slices" $ do
            let tableSetup =
                    [ "CREATE TABLE Orders (id INT);"
                    , "ALTER TABLE Orders ADD COLUMN note TEXT;"
                    , "INSERT INTO Orders VALUES (1, 'ok');"
                    , "CREATE TABLE noise (z INT);"
                    ]
                tempSetup =
                    [ "CREATE TABLE orders (main_column INT);"
                    , "CREATE TEMP TABLE orders (id INT, doubled INT AS (id * 2));"
                    , "INSERT INTO orders(id) VALUES (1);"
                    , "CREATE TABLE noise (z INT);"
                    ]
                viewSetup =
                    [ "CREATE TABLE orders (id INT);"
                    , "ALTER TABLE orders ADD COLUMN note TEXT;"
                    , "CREATE VIEW report AS SELECT * FROM orders;"
                    , "CREATE TABLE noise (z INT);"
                    ]
                cases =
                    [ (tableSetup, "PRAGMA table_info = 'ORDERS';", [1, 2, 5], ["id", "note"])
                    , (tempSetup, "PRAGMA table_xinfo(Orders);", [2, 5], ["id", "doubled"])
                    , (tempSetup, "PRAGMA temp.table_xinfo(\"ORDERS\");", [2, 5], ["id", "doubled"])
                    , (tempSetup, "PRAGMA MAIN.table_info(orders);", [1, 5], ["main_column"])
                    , (viewSetup, "PRAGMA table_info(report);", [1, 2, 3, 5], ["id", "note"])
                    ]
            forM_ cases \(setup, pragma, retained, columns) -> do
                let sql = BSC.unlines (setup ++ [pragma])
                fullRows <- execSqliteOrFail sql
                (parsed, graph, deps, sliceSql) <- parseAndSlice SQLite sql 5
                facts <- singleUnitFacts parsed 5
                assertEqual "pragma records a schema read" [ReadSchema] [readMode r | ReadOp r <- factOps facts]
                assertBool "metadata read has no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "slice keeps the schema selected by the pragma" (IntSet.fromList retained) deps
                assertEqual
                    "live SQLite exposes the expected column names"
                    columns
                    [n | _ : String n : _ <- fullRows]
                assertEqual "slice preserves live metadata rows" fullRows =<< execSqliteOrFail sliceSql
        , testCase "table metadata pragmas conservatively handle other target forms" $ do
            forM_
                [ "PRAGMA attached.table_xinfo('t');"
                , "PRAGMA table_info(sqlite_schema);"
                , "PRAGMA table_info;"
                , "PRAGMA table_info(123);"
                ]
                \sql -> do
                    (parsed, _, _, _) <- parseAndSlice SQLite sql 1
                    facts <- singleUnitFacts parsed 1
                    assertEqual (BSC.unpack sql) [GlobalScope] (map barrierScope (factBarriers facts))
        , testCase "explicit SQLite main and unqualified references share one catalog relation" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE orders (id INT);"
                        , "INSERT INTO main.orders VALUES (7);"
                        , "CREATE TABLE IF NOT EXISTS main.orders (different_column INT);"
                        , "ALTER TABLE main.orders RENAME TO current_orders;"
                        , "CREATE TABLE noise (z INT);"
                        , "SELECT id FROM current_orders;"
                        ]
            fullRows <- execSqliteOrFail sql
            assertEqual "live SQLite keeps the original table through both spellings" [[Number 7]] fullRows
            (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 6
            assertBool
                "slice retains the definition, write, and rename"
                (IntSet.fromList [1, 2, 4] `IntSet.isSubsetOf` deps)
            assertBool "slice excludes the unrelated definition" (IntSet.notMember 5 deps)
            assertEqual "slice preserves the original row" fullRows =<< execSqliteOrFail sliceSql
        , testCase "SQLite resolves main before an attached table and keeps the attached fallback" $ do
            let setup = "ATTACH ':memory:' AS aux;\n"
                body =
                    BSC.unlines
                        [ "CREATE TABLE aux.orders (id INT);"
                        , "INSERT INTO aux.orders VALUES (20);"
                        , "CREATE TABLE main.orders (id INT);"
                        , "INSERT INTO main.orders VALUES (10);"
                        , "SELECT id FROM orders;"
                        ]
            fullRows <- execSqliteOrFail (setup <> body)
            assertEqual "main precedes the attached table" [[Number 10]] fullRows
            -- Provision the attachment separately to isolate catalog lookup from the ATTACH fence.
            (_, _, deps, sliceSql) <- parseAndSlice SQLite body 5
            assertBool "slice keeps the main write" (IntSet.member 4 deps)
            assertBool "slice excludes the attached write" (IntSet.notMember 2 deps)
            assertEqual "slice matches the live main read" fullRows =<< execSqliteOrFail (setup <> sliceSql)
            let withoutMain = body <> "DROP TABLE main.orders;\nSELECT id FROM orders;\n"
            fallbackRows <- execSqliteOrFail (setup <> withoutMain)
            assertEqual "attached table is visible after dropping main" [[Number 20]] fallbackRows
            (_, _, fallbackDeps, fallbackSlice) <- parseAndSlice SQLite withoutMain 7
            assertBool "fallback retains the attached write" (IntSet.member 2 fallbackDeps)
            assertEqual "slice matches the live attached read" fallbackRows
                =<< execSqliteOrFail (setup <> fallbackSlice)
        , testCase "SQLite ATTACH order and DETACH unshadowing isolate unrelated tables without GlobalScope" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE main.noise (z INT);"
                        , "ATTACH ':memory:' AS a;"
                        , "ATTACH ':memory:' AS b;"
                        , "CREATE TABLE b.t (x INT);"
                        , "INSERT INTO b.t VALUES (2);"
                        , "CREATE TABLE a.t (x INT);"
                        , "INSERT INTO a.t VALUES (1);"
                        , "SELECT x FROM t;"
                        ]
            rows <- execSqliteOrFail sql
            assertEqual "first attached database precedes later attached database" [[Number 1]] rows
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite sql 8
            assertBool "no GlobalScope fence on in-memory ATTACH" (not (graphHasGlobalBarrier graph))
            assertBool "slice keeps ATTACH a and a.t write" (IntSet.fromList [2, 6, 7] `IntSet.isSubsetOf` deps)
            assertBool "slice drops unrelated noise and b" (IntSet.disjoint (IntSet.fromList [1, 3, 4, 5]) deps)
            assertEqual "slice reproduces attached lookup" rows =<< execSqliteOrFail sliceSql

            let detachedSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS a;"
                        , "ATTACH ':memory:' AS b;"
                        , "CREATE TABLE a.t (x INT);"
                        , "INSERT INTO a.t VALUES (1);"
                        , "CREATE TABLE b.t (x INT);"
                        , "INSERT INTO b.t VALUES (2);"
                        , "DETACH a;"
                        , "SELECT x FROM t;"
                        ]
            detachedRows <- execSqliteOrFail detachedSQL
            assertEqual "detaching a reveals b.t" [[Number 2]] detachedRows
            (_, dGraph, dDeps, dSliceSql) <- parseAndSlice SQLite detachedSQL 8
            assertBool "no GlobalScope fence on modeled DETACH" (not (graphHasGlobalBarrier dGraph))
            assertBool
                "slice retains ATTACH a, DETACH a, ATTACH b, and b.t write"
                (IntSet.fromList [1, 2, 5, 6, 7] `IntSet.isSubsetOf` dDeps)
            assertEqual "slice preserves unshadowed b.t read" detachedRows =<< execSqliteOrFail dSliceSql

            let externalAttach =
                    BSC.unlines
                        [ "ATTACH 'external.db' AS aux;"
                        , "SELECT 1;"
                        ]
            (_, extGraph, _, _) <- parseAndSlice SQLite externalAttach 2
            assertBool "file-path ATTACH stays conservatively fenced" (graphHasGlobalBarrier extGraph)

            let extDetach =
                    BSC.unlines
                        [ "DETACH aux;"
                        , "SELECT 1;"
                        ]
            (_, edGraph, _, _) <- parseAndSlice SQLite extDetach 2
            assertBool "unattached external DETACH stays conservatively fenced" (graphHasGlobalBarrier edGraph)

            let txAttach =
                    BSC.unlines
                        [ "CREATE TABLE noise (z INT);"
                        , "BEGIN;"
                        , "ATTACH ':memory:' AS aux;"
                        ]
            (_, _, txDeps, _) <- parseAndSlice SQLite txAttach 3
            assertBool "ATTACH inside transaction retains BEGIN" (IntSet.member 2 txDeps)
            assertBool "ATTACH inside transaction drops unrelated noise" (IntSet.notMember 1 txDeps)
        , testCase "SQLite metadata pragmas resolve attached schemas and respect DETACH without GlobalScope" $ do
            let attachedSQL =
                    BSC.unlines
                        [ "CREATE TABLE main.noise (z INT);"
                        , "ATTACH ':memory:' AS a;"
                        , "ATTACH ':memory:' AS b;"
                        , "CREATE TABLE a.orders (id INT);"
                        , "CREATE TABLE b.orders (id INT);"
                        , "ALTER TABLE b.orders ADD COLUMN note TEXT;"
                        , "PRAGMA \"B\".table_xinfo('orders');"
                        ]
            rows <- execSqliteOrFail attachedSQL
            assertEqual "live SQLite returns b.orders columns" ["id", "note"] [n | _ : String n : _ <- rows]
            (_, graph, deps, sliceSql) <- parseAndSlice SQLite attachedSQL 7
            assertBool "no GlobalScope fence on attached PRAGMA table_xinfo" (not (graphHasGlobalBarrier graph))
            assertEqual
                "slice keeps ATTACH b, b.orders, ALTER b.orders, and PRAGMA"
                (IntSet.fromList [3, 5, 6, 7])
                deps
            assertEqual "slice reproduces live attached metadata rows" rows =<< execSqliteOrFail sliceSql

            let unqualSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS a;"
                        , "ATTACH ':memory:' AS b;"
                        , "CREATE TABLE b.t (from_b INT);"
                        , "CREATE TABLE a.t (from_a INT);"
                        , "PRAGMA table_info('t');"
                        , "DETACH a;"
                        , "PRAGMA table_info('t');"
                        ]
            beforeRows <- execSqliteOrFail (BSC.unlines (take 5 (BSC.lines unqualSQL)))
            assertEqual
                "unqualified PRAGMA prefers first attached schema"
                ["from_a"]
                [n | _ : String n : _ <- beforeRows]
            (_, bGraph, bDeps, bSlice) <- parseAndSlice SQLite unqualSQL 5
            assertBool
                "no GlobalScope fence on unqualified attached PRAGMA"
                (not (graphHasGlobalBarrier bGraph))
            assertEqual "slice before DETACH drops b.t" (IntSet.fromList [1, 4, 5]) bDeps
            assertEqual "slice before DETACH matches live SQLite" beforeRows =<< execSqliteOrFail bSlice

            afterRows <- execSqliteOrFail unqualSQL
            assertEqual
                "unqualified PRAGMA after DETACH sees b.t"
                ["from_b"]
                [n | _ : String n : _ <- afterRows]
            (_, aGraph, aDeps, aSlice) <- parseAndSlice SQLite unqualSQL 7
            assertBool "no GlobalScope fence after DETACH" (not (graphHasGlobalBarrier aGraph))
            assertBool
                "slice after DETACH retains ATTACH a, DETACH a, ATTACH b, b.t"
                (IntSet.fromList [1, 2, 3, 6, 7] `IntSet.isSubsetOf` aDeps)
            assertEqual "slice after DETACH matches live SQLite" afterRows =<< execSqliteOrFail aSlice

            let detachedMetaSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS aux;"
                        , "CREATE TABLE aux.t (x INT);"
                        , "DETACH aux;"
                        , "PRAGMA aux.table_info('t');"
                        ]
            (_, dGraph, dDeps, dSlice) <- parseAndSlice SQLite detachedMetaSQL 4
            assertBool "no GlobalScope fence on detached tracked PRAGMA" (not (graphHasGlobalBarrier dGraph))
            assertEqual
                "slice keeps ATTACH, DETACH, and PRAGMA while dropping table DDL"
                (IntSet.fromList [1, 3, 4])
                dDeps
            detachedFullErr <- executeSqliteCandidate detachedMetaSQL
            detachedSliceErr <- executeSqliteCandidate dSlice
            assertEqual "detached PRAGMA preserves unknown database error" detachedFullErr detachedSliceErr

            let externalMetaSQL =
                    BSC.unlines
                        [ "ATTACH 'external.db' AS ext;"
                        , "PRAGMA ext.table_info('t');"
                        ]
            (_, eGraph, _, _) <- parseAndSlice SQLite externalMetaSQL 2
            assertBool "unmodeled external ATTACH keeps PRAGMA globally fenced" (graphHasGlobalBarrier eGraph)

            let detachedReadSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS aux;"
                        , "CREATE TABLE aux.t (x INT);"
                        , "DETACH aux;"
                        , "SELECT x FROM aux.t;"
                        ]
            (_, drGraph, drDeps, drSlice) <- parseAndSlice SQLite detachedReadSQL 4
            assertBool "no GlobalScope fence on detached qualified SELECT" (not (graphHasGlobalBarrier drGraph))
            assertEqual
                "detached qualified SELECT keeps ATTACH, DETACH, and SELECT"
                (IntSet.fromList [1, 3, 4])
                drDeps
            drFullErr <- executeSqliteCandidate detachedReadSQL
            drSliceErr <- executeSqliteCandidate drSlice
            assertEqual "detached qualified SELECT preserves error" drFullErr drSliceErr

            let attachedViewSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS a;"
                        , "CREATE TABLE main.t (from_main INT);"
                        , "INSERT INTO main.t VALUES (1);"
                        , "CREATE TABLE a.t (from_a INT);"
                        , "INSERT INTO a.t VALUES (2);"
                        , "CREATE VIEW a.v AS SELECT * FROM t;"
                        , "SELECT * FROM a.v;"
                        ]
            avRows <- execSqliteOrFail attachedViewSQL
            assertEqual "permanent view in attached schema reads its own table" [[Number 2]] avRows
            (_, avGraph, avDeps, avSlice) <- parseAndSlice SQLite attachedViewSQL 7
            assertBool "no GlobalScope fence on attached view" (not (graphHasGlobalBarrier avGraph))
            assertEqual
                "attached view slice keeps a.t and drops main.t"
                (IntSet.fromList [1, 4, 5, 6, 7])
                avDeps
            assertEqual "attached view slice matches live SQLite" avRows =<< execSqliteOrFail avSlice

            let mainViewAfterDropSQL =
                    BSC.unlines
                        [ "ATTACH ':memory:' AS aux;"
                        , "CREATE TABLE aux.t (x INT);"
                        , "INSERT INTO aux.t VALUES (9);"
                        , "CREATE TABLE main.t (x INT);"
                        , "CREATE VIEW main.v AS SELECT * FROM t;"
                        , "DROP TABLE main.t;"
                        , "SELECT * FROM main.v;"
                        ]
            (_, mvGraph, mvDeps, mvSlice) <- parseAndSlice SQLite mainViewAfterDropSQL 7
            assertBool "no GlobalScope fence on main view after DROP" (not (graphHasGlobalBarrier mvGraph))
            assertBool "main view slice ignores aux.t after main.t drop" (IntSet.notMember 3 mvDeps)
            mvFullErr <- executeSqliteCandidate mainViewAfterDropSQL
            mvSliceErr <- executeSqliteCandidate mvSlice
            assertEqual "main view after drop preserves missing table error" mvFullErr mvSliceErr
        , testCase "PRAGMA foreign_keys = ON inside transaction is a no-op" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p (id INT PRIMARY KEY);"
                        , "INSERT INTO p VALUES (1);"
                        , "CREATE TABLE ch (id INT, pid INT REFERENCES p(id));"
                        , "INSERT INTO ch VALUES (1, 1);"
                        , "CREATE TABLE noise (z INT);"
                        , "BEGIN;"
                        , "PRAGMA foreign_keys = ON;"
                        , "DELETE FROM p WHERE id = 1;"
                        , "COMMIT;"
                        , "SELECT COUNT(*) FROM p;"
                        ]
            fullRows <- execSqliteOrFail sql
            assertEqual
                "live SQLite deletes parent because tx PRAGMA foreign_keys is ignored"
                [[Number 0]]
                fullRows
            (_, _, deps, sliceSql) <- parseAndSlice SQLite sql 10
            assertBool "excludes noise" (not (IntSet.member 5 deps))
            sliceRows <- execSqliteOrFail sliceSql
            assertEqual "slice matches live SQLite result" fullRows sliceRows
        , testCase "semSequenceTransactional is False and semBeginPolicy is BeginError" $ do
            let sem = dialectSemantics (dialectProfile SQLite)
            assertEqual "SQLite sequence transactional" False (semSequenceTransactional sem)
            assertEqual "SQLite BeginPolicy" BeginError (semBeginPolicy sem)
        ]

-- ---------------------------------------------------------------------------
-- 2. DuckDB 2.0.1 in-process live semantic alignment
-- ---------------------------------------------------------------------------

duckdbSemanticTests :: TestTree
duckdbSemanticTests =
    testGroup
        "DuckDB 2.0.1 live semantic alignment"
        [ updateReturningTests DuckDB (Just execDuckOrFail)
        , conflictReturningTests DuckDB (Just execDuckOrFail)
        , testCase "DuckDB a temporary index with the same name cannot steal the conflict key" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(k INT); CREATE UNIQUE INDEX ix ON t(k);"
                        , "CREATE TEMP TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                        , "DROP INDEX main.ix;"
                        , "INSERT INTO t VALUES(1),(1) ON CONFLICT DO NOTHING; SELECT k FROM t;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice DuckDB sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "drop targets the temporary index" (IntSet.fromList [1, 2, 6, 7]) deps
            forM_ [sql, cut] (assertEqual "one row" [[Number 1]] <=< execDuckOrFail)
        , testCase
            "DuckDB temporary sequence literals share lookup with DDL and respect catalog qualification"
            $ do
                forM_ ["q", "main.q", "temp.q", "temp.main.q"] $ \written ->
                    forM_ ["q", "main.q", "temp.q", "temp.main.q", "memory.q", "memory.main.q"] $ \observed -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE SEQUENCE q START 10;"
                                    , "CREATE TEMP SEQUENCE q START 3;"
                                    , "SELECT nextval('" <> written <> "');"
                                    , "SELECT nextval('" <> observed <> "');"
                                    ]
                            expected = if "memory." `BSC.isPrefixOf` observed then [1, 4] else [2, 3, 4]
                        (_, graph, deps, _) <- parseAndSlice DuckDB sql 4
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                        assertEqual (show sql) expected (IntSet.toList deps)
        , testCase "DuckDB search_path retains each listed schema and falls back to main" $ do
            forM_ ["'a,b'", "'memory.a,b'", "'a,memory.b'"] $ \path -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SCHEMA a;"
                            , "CREATE SCHEMA b;"
                            , "CREATE TABLE main.t AS SELECT 7 AS k;"
                            , "CREATE TABLE b.extra(x INT);"
                            , "SET search_path=" <> path <> ";"
                            , "SELECT k FROM t;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice DuckDB sql 6
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "retain path owners, not unrelated table" [1, 2, 3, 5, 6] (IntSet.toList deps)
                forM_ [sql, cut] (assertEqual "main row" [[Number 7]] <=< execDuckOrFail)
        , testCase "DuckDB memory.t follows the catalog default rather than the first bare path entry" $ do
            let start =
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE TABLE main.t AS SELECT 0 AS k;"
                    , "CREATE TABLE a.t AS SELECT 1 AS k;"
                    , "CREATE TABLE b.t AS SELECT 2 AS k;"
                    ]
            forM_
                [ (["SET search_path='a,b';"], 0)
                , (["SET search_path='a,memory.b';"], 2)
                , (["SET search_path='memory.a,b';"], 1)
                , (["USE memory.b;", "SET search_path='a,memory.b';"], 1)
                , (["SET search_path='memory.b';", "SET search_path='a';"], 1)
                , (["USE memory.b;", "RESET search_path;", "SET search_path='a';"], 0)
                ]
                $ \(settings, expected) -> do
                    let sql = BSC.unlines (start ++ settings ++ ["SELECT x.k,y.k FROM t x,memory.t y;"])
                    (_, graph, _, cut) <- parseAndSlice DuckDB sql (6 + length settings)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    forM_ [sql, cut] (assertEqual (show settings) [[Number 1, Number expected]] <=< execDuckOrFail)
        , testCase "DuckDB literal paths protect quoted commas, dots and a literal $user" $ do
            forM_ ["a,b", "memory.a", "$user"] $ \name -> do
                let ident = "\"" <> name <> "\""
                    sql =
                        BSC.unlines
                            [ "CREATE SCHEMA " <> ident <> ";"
                            , "CREATE TABLE " <> ident <> ".t AS SELECT 7 AS k;"
                            , "SET search_path='" <> ident <> "';"
                            , "SELECT k FROM t;"
                            ]
                (_, graph, deps, cut) <- parseAndSlice DuckDB sql 4
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual "literal schema" [1 .. 4] (IntSet.toList deps)
                forM_ [sql, cut] (assertEqual "literal path" [[Number 7]] <=< execDuckOrFail)
        , testCase "DuckDB memory.ix follows the catalog default, not the search path" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA s; CREATE TABLE s.p(k INT); CREATE UNIQUE INDEX ix ON s.p(k);"
                        , "CREATE TEMP TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                        , "INSERT INTO u VALUES(3),(3) ON CONFLICT DO NOTHING;"
                        , "USE memory.s; DROP INDEX memory.ix;"
                        , "INSERT INTO s.p VALUES(1),(1); SELECT p.k,u.k FROM s.p p,u;"
                        ]
            (_, selectedGraph, selectedDeps, selectedCut) <- parseAndSlice DuckDB sql 10
            assertBool "no global fence" (not (graphHasGlobalBarrier selectedGraph))
            assertBool "keep the DROP in s" (IntSet.member 8 selectedDeps)
            forM_
                [sql, selectedCut]
                (assertEqual "only the selected key is gone" (replicate 2 [Number 1, Number 3]) <=< execDuckOrFail)
            let missing =
                    BSC.unlines
                        [ "CREATE SCHEMA s; CREATE TABLE main.q(k INT); CREATE UNIQUE INDEX ix ON main.q(k);"
                        , "CREATE TEMP TABLE u(k INT); CREATE UNIQUE INDEX ix ON u(k);"
                        , "USE memory.s; DROP INDEX IF EXISTS memory.ix;"
                        , "INSERT INTO main.q VALUES(1),(1) ON CONFLICT DO NOTHING;"
                        , "INSERT INTO u VALUES(3),(3) ON CONFLICT DO NOTHING;"
                        , "SELECT q.k,u.k FROM main.q q,u;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice DuckDB missing 10
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "no fallback" (IntSet.notMember 7 deps)
            forM_ [missing, cut] (assertEqual "both keys survive" [[Number 1, Number 3]] <=< execDuckOrFail)
        , testCase "DuckDB can still consult a dropped unique key on a temporary table" $ do
            let prefix =
                    BSC.unlines
                        [ "CREATE TEMP TABLE u(k INT,p INT); CREATE UNIQUE INDEX ix ON u(k);"
                        , "INSERT INTO u VALUES(1,2); DROP INDEX temp.ix; UPDATE u SET k=42;"
                        ]
                sql = prefix <> "INSERT INTO u VALUES(42,3) ON CONFLICT DO NOTHING; SELECT p FROM u;"
            (_, graph, deps, cut) <- parseAndSlice DuckDB sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "keep the post-DROP key update" (IntSet.member 5 deps)
            forM_ [sql, cut] (assertEqual "duplicate skipped" [[Number 2]] <=< execDuckOrFail)
            let plain = prefix <> "INSERT INTO u VALUES(42,3); SELECT p FROM u;"
            (_, _, _, plainCut) <- parseAndSlice DuckDB plain 7
            forM_ [plain, plainCut] $
                executeDuckDBFixture >=> \case
                    Left err -> assertBool (show err) ("Duplicate key" `T.isInfixOf` err)
                    Right rows -> assertFailure ("duplicate unexpectedly accepted: " <> show rows)
        , testCase "DuckDB INSERT OR keeps the key update and omitted stored values" $
            forM_ [("IGNORE", 9), ("REPLACE", 7)] $ \(action, expected) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE noise(x INT);"
                            , "CREATE TABLE t(k INT PRIMARY KEY DEFAULT 42,p INT,spare INT DEFAULT 0);"
                            , "INSERT INTO t VALUES(1,9,2);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=777;"
                            , "INSERT OR " <> action <> " INTO t(p) VALUES(7);"
                            , "SELECT p,spare FROM t ORDER BY p;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice DuckDB sql 7
                assertBool "not a syntax fence" (not (graphHasGlobalBarrier graph))
                assertEqual "only unrelated setup drops" (IntSet.fromList [2 .. 7]) deps
                forM_ [sql, sliced] (assertEqual "stored values" [[Number expected, Number 777]] <=< execDuckOrFail)
        , testCase "DuckDB targetless conflict arms consult existing keys" $
            forM_ [("DO NOTHING", 9), ("DO UPDATE SET p=excluded.p", 7)] $ \(action, expected) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,p INT,spare INT);"
                            , "INSERT INTO t VALUES(1,9,2);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=777;"
                            , "INSERT INTO t VALUES(42,7,3) ON CONFLICT " <> action <> ";"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, sliced) <- parseAndSlice DuckDB sql 6
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "retain the key change only" (IntSet.fromList [1, 2, 3, 5, 6]) deps
                forM_ [sql, sliced] (assertEqual "stored payload" [[Number expected]] <=< execDuckOrFail)
        , testCase "DuckDB native SELECT INTO is rejected, not mistaken for a table definition" $ do
            forM_
                [ "SELECT 1 INTO dst;"
                , "SELECT * FROM (SELECT 1 INTO dst) q;"
                , "SELECT * FROM range(1) INTO dst;"
                , "FROM range(1) SELECT 1 INTO dst;"
                ]
                ( executeDuckDBFixture >=> \case
                    Left err ->
                        assertBool (show err) ("Parser Error" `T.isInfixOf` err && "INTO" `T.isInfixOf` err)
                    Right rows -> assertFailure ("unexpected native SELECT INTO result: " <> show rows)
                )
            forM_
                [ "SELECT 1 AS \"into\";"
                , "SELECT 1 \"into\";"
                , "SELECT 1 AS into;"
                , "CREATE TABLE dst AS SELECT 1 AS into; SELECT \"into\" FROM dst;"
                ]
                (assertEqual "native alias or CTAS" [[Number 1]] <=< execDuckOrFail)
        , testCase
            "DuckDB 2.0 expression semantics use partial regex matching and tighter factorial precedence"
            $ do
                let sql = "SELECT 'abc' ~ 'b', 2 * 3!, -3!, (2 * 3)!;"
                assertEqual "regex and factorial" [[Bool True, Number 12, Number (-6), Number 720]]
                    =<< execDuckOrFail sql
        , testCase "DuckDB lambda keyword form binds while legacy arrow form is disabled by default" $ do
            let sql = "SELECT list_transform([1, 2], lambda x, i: x + i) = [2, 4];"
            assertEqual "lambda binds list item and index" [[Bool True]] =<< execDuckOrFail sql
            executeDuckDBFixture "SELECT list_transform([1, 2], x -> x + 1);" >>= \case
                Left err -> assertBool (show err) ("lambda arrow" `T.isInfixOf` err)
                Right rows -> assertFailure ("unexpected legacy lambda result: " <> show rows)
        , testCase "DuckDB temporary schemas parse but are rejected before catalog mutation" $ do
            executeDuckDBFixture "CREATE TEMP SCHEMA s_new;" >>= \case
                Left err ->
                    assertBool (show err) ("Binder Error" `T.isInfixOf` err && "Temporary schemas" `T.isInfixOf` err)
                Right rows -> assertFailure ("unexpected temporary schema: " <> show rows)
        , testCase "DuckDB OR REPLACE INDEX accepts a fresh name but does not replace an existing index" $ do
            let prefix = "CREATE TABLE t(a INT, b INT); "
                definition = "CREATE OR REPLACE INDEX ix ON t(b); "
            assertEqual "fresh index exists" [[String "ix"]]
                =<< execDuckOrFail (prefix <> definition <> "SELECT index_name FROM duckdb_indexes();")
            executeDuckDBFixture (prefix <> "CREATE INDEX ix ON t(a); " <> definition) >>= \case
                Left err -> assertBool (show err) ("Catalog Error" `T.isInfixOf` err && "already exists" `T.isInfixOf` err)
                Right rows -> assertFailure ("unexpected successful replacement: " <> show rows)
        , testCase "DuckDB OVERLAY positional and keyword arguments return the same value" $ do
            let sql = "SELECT OVERLAY('abc', 'z', 2), OVERLAY('abc' PLACING 'z' FROM 2);"
            assertEqual "both forms" [[String "azc", String "azc"]] =<< execDuckOrFail sql
        , testCase "DuckDB qualified star exclusion keeps the other table's same-named column" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE a(x INT, y INT);"
                        , "INSERT INTO a VALUES (1, 2);"
                        , "CREATE TABLE b(x INT, z INT);"
                        , "INSERT INTO b VALUES (3, 4);"
                        , "CREATE TABLE noise(n INT);"
                        , "SELECT * EXCEPT (a.x) FROM a CROSS JOIN b;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 6
            assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "irrelevant table excluded" (not (IntSet.member 5 deps))
            let expected = [[Number 2, Number 3, Number 4]]
            assertEqual "original" expected =<< execDuckOrFail sql
            assertEqual "dependency slice" expected =<< execDuckOrFail sliceSql
        , testCase "DuckDB star RENAME keeps source writes for a view or CTAS without fencing the script" $ do
            let prefix =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT, b INT);"
                        , "INSERT INTO t VALUES (1, 2);"
                        , "UPDATE t SET a=42;"
                        , "CREATE TABLE unrelated(z INT);"
                        , "INSERT INTO unrelated VALUES (999);"
                        ]
                selectSql = " AS SELECT t.* RENAME (t.a AS renamed) FROM t; SELECT renamed FROM dst;"
            forM_ ["CREATE VIEW dst", "CREATE TABLE dst"] $ \definition -> do
                let sql = prefix <> definition <> selectSql
                (parsed, graph, deps, sliceSql) <- parseAndSlice DuckDB sql 7
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertBool "source UPDATE retained" (IntSet.member 3 deps)
                assertBool "unrelated schema and insert removed" (all (`IntSet.notMember` deps) [4, 5])
                assertEqual "original" [[Number 42]] =<< execDuckOrFail sql
                assertEqual "dependency slice" [[Number 42]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB COLUMNS expansion preserves a writer not read by the adjacent explicit projection" $ do
            let prefix =
                    "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (1,2); UPDATE t SET b=42; CREATE TABLE noise(n INT); "
            forM_
                [ "CREATE VIEW dst AS SELECT a, COLUMNS(* EXCLUDE a RENAME (b AS z)) FROM t; SELECT z FROM dst;"
                , "CREATE TABLE dst AS SELECT a, COLUMNS(*)+1 AS x FROM t; SELECT x_1-1 FROM dst;"
                , "CREATE VIEW dst(x,y) AS SELECT COLUMNS(*), a FROM t; SELECT y FROM dst;"
                , "CREATE VIEW dst AS SELECT a, COLUMNS('^b$') AS z FROM t; SELECT z FROM dst;"
                ]
                $ \query -> do
                    let sql = prefix <> query
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 6
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "writer kept, noise removed" (IntSet.member 3 deps && IntSet.notMember 4 deps)
                    assertEqual "original" [[Number 42]] =<< execDuckOrFail sql
                    assertEqual "dependency slice" [[Number 42]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB filtered stars preserve projection, predicate and sort dependencies" $ do
            let prefix =
                    "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (1,0),(2,1); UPDATE t SET b=42 WHERE a=1; CREATE TABLE noise(n INT); "
            forM_
                [ ("CREATE VIEW v(x,y) AS SELECT (t.*),a FROM t; SELECT y FROM v WHERE x=1;", 6, [[Number 42]])
                ,
                    ( "CREATE TABLE v AS SELECT a, * SIMILAR TO 'b' FROM t; SELECT b FROM v WHERE a=1;"
                    , 6
                    , [[Number 42]]
                    )
                , ("SELECT a FROM t WHERE * LIKE 'b' ORDER BY a;", 5, [[Number 1], [Number 2]])
                , ("SELECT a FROM t WHERE (* GLOB 'b') AND true ORDER BY a;", 5, [[Number 1], [Number 2]])
                , ("SELECT a FROM t ORDER BY t.* GLOB 'b' LIMIT 1;", 5, [[Number 2]])
                ]
                $ \(query, root, expected) -> do
                    let sql = prefix <> query
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "writer kept, noise removed" (IntSet.member 3 deps && IntSet.notMember 4 deps)
                    assertEqual "original" expected =<< execDuckOrFail sql
                    assertEqual "dependency slice" expected =<< execDuckOrFail sliceSql
        , testCase "DuckDB virtual generated reads retain the input mutation" $ do
            (sql, sliceSql) <- generatedInputSlice DuckDB "VIRTUAL"
            assertEqual "original" [[Number 43]] =<< execDuckOrFail sql
            assertEqual "dependency slice" [[Number 43]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB snapshot and replacement must not share the old rows" $ do
            forM_
                [ ("CREATE TABLE snap AS SELECT k FROM t;", 7)
                , ("CREATE VIEW v AS SELECT k FROM t; CREATE TABLE snap AS SELECT k FROM v; DROP VIEW v;", 9)
                , ("CREATE TABLE snap(k INT); INSERT INTO snap SELECT k FROM t;", 8)
                , ("CREATE TABLE snap(k INT); INSERT INTO snap VALUES(8); UPDATE snap SET k=(SELECT k FROM t);", 9)
                ]
                $ \(copy, root) -> do
                    let sql =
                            "CREATE TABLE t(k INT); INSERT INTO t VALUES(1); "
                                <> copy
                                <> " DROP TABLE t; CREATE TABLE IF NOT EXISTS t(k INT); INSERT INTO t VALUES(2); "
                                <> "SELECT snap.k,t.k FROM snap,t;"
                    (_, _, _, cut) <- parseAndSlice DuckDB sql root
                    assertEqual "original" [[Number 1, Number 2]] =<< execDuckOrFail sql
                    assertEqual "slice" [[Number 1, Number 2]] =<< execDuckOrFail cut
        , testCase "DuckDB reads a snapshot and the table revealed by renaming its shadow" $ do
            let prefix =
                    "CREATE TABLE t(k INT); INSERT INTO t VALUES(1); CREATE TEMP TABLE t(k INT); INSERT INTO t VALUES(2); "
                        <> "CREATE TABLE snap AS SELECT k FROM t; ALTER TABLE temp.t RENAME TO u; "
            forM_
                [ ("SELECT snap.k,t.k FROM snap,t;", 7, 1)
                , ("UPDATE t SET k=k+10; SELECT snap.k,t.k FROM snap,memory.main.t;", 8, 11)
                , ("ALTER TABLE t ADD COLUMN j INT DEFAULT 8; SELECT snap.k,t.j FROM snap,memory.main.t;", 8, 8)
                , ("ALTER TABLE t RENAME COLUMN k TO j; SELECT snap.k,t.j FROM snap,memory.main.t;", 8, 1)
                , ("CREATE VIEW v AS SELECT k FROM memory.main.t; SELECT snap.k,v.k FROM snap,v;", 8, 1)
                ,
                    ( "CREATE UNIQUE INDEX idx ON t(k); INSERT OR IGNORE INTO memory.main.t VALUES(1); SELECT snap.k,t.k FROM snap,memory.main.t;"
                    , 9
                    , 1
                    )
                , ("DROP TABLE u; CREATE TEMP TABLE u AS SELECT 3 k; SELECT snap.k,t.k+u.k FROM snap,t,u;", 9, 4)
                ,
                    ( "ALTER TABLE u RENAME TO v; CREATE TEMP TABLE u AS SELECT 3 k; SELECT snap.k,t.k+u.k FROM snap,t,u;"
                    , 9
                    , 4
                    )
                ,
                    ( "CREATE SCHEMA sch; CREATE TABLE sch.t AS SELECT 9 k; USE memory.sch; SELECT snap.k,t.k FROM main.snap,t;"
                    , 10
                    , 9
                    )
                ]
                $ \(suffix, root, expected) -> do
                    let sql = prefix <> suffix
                    (_, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    assertBool "keep rename" (IntSet.member 6 deps)
                    assertEqual "original" [[Number 2, Number expected]] =<< execDuckOrFail sql
                    assertEqual "dependency slice" [[Number 2, Number expected]] =<< execDuckOrFail sliceSql
            let occupied =
                    "CREATE TEMP TABLE u(k INT); INSERT INTO u VALUES(5); CREATE TABLE before_move AS SELECT k FROM u; "
                        <> "DROP TABLE u; "
                        <> prefix
                        <> "SELECT before_move.k,t.k FROM before_move,t;"
            (_, _, _, moved) <- parseAndSlice DuckDB occupied 11
            assertEqual "occupied destination" [[Number 5, Number 1]] =<< execDuckOrFail occupied
            assertEqual "destination released" [[Number 5, Number 1]] =<< execDuckOrFail moved
            let later =
                    "CREATE TEMP TABLE t(k INT); INSERT INTO t VALUES(2); CREATE TABLE snap AS SELECT k FROM t; "
                        <> "ALTER TABLE t RENAME TO u; CREATE TABLE t(k INT); INSERT INTO t VALUES(1); SELECT snap.k,t.k FROM snap,t;"
            (_, _, _, cut) <- parseAndSlice DuckDB later 7
            assertEqual "later replacement" [[Number 2, Number 1]] =<< execDuckOrFail later
            assertEqual "later replacement slice" [[Number 2, Number 1]] =<< execDuckOrFail cut
        , testCase "DuckDB binds main.t and t through writes, temp shadows and renames" $ do
            let prefix = "CREATE TABLE t(a INT); INSERT INTO main.t VALUES (1); CREATE TABLE noise(z INT); "
                shadow = "CREATE TEMP TABLE main.t(a INT); INSERT INTO temp.t VALUES(2); "
            forM_
                [ ("SELECT a FROM t;", 4, 1)
                , ("CREATE VIEW v AS SELECT a FROM main.t; SELECT a FROM main.v;", 5, 1)
                , (shadow <> "SELECT a FROM main.t;", 6, 2)
                , (shadow <> "SELECT a FROM memory.main.t;", 6, 1)
                , (shadow <> "CREATE VIEW v AS SELECT a FROM memory.main.t; SELECT a FROM v;", 7, 2)
                , (shadow <> "CREATE TEMP VIEW v AS SELECT a FROM memory.main.t; SELECT a FROM v;", 7, 1)
                ,
                    ( "CREATE SCHEMA s; CREATE TABLE s.t(a INT); INSERT INTO s.t VALUES(7); CREATE VIEW s.v AS SELECT a FROM memory.t; SELECT a FROM s.v;"
                    , 8
                    , 7
                    )
                ,
                    ( "CREATE SCHEMA s; CREATE SCHEMA u; CREATE TABLE u.t(a INT); INSERT INTO u.t VALUES(8); CREATE VIEW s.v AS SELECT a FROM t; USE memory.u; SELECT a FROM s.v;"
                    , 10
                    , 8
                    )
                , (shadow <> "UPDATE memory.t SET a=9; SELECT a FROM t;", 7, 2)
                ,
                    ( "CREATE SCHEMA s; CREATE TABLE memory.s.t(a INT); INSERT INTO s.t VALUES(42); USE memory.s; SELECT a FROM t;"
                    , 8
                    , 42
                    )
                , ("CREATE SCHEMA memory.s; USE memory.s; SELECT a FROM t;", 6, 1)
                , ("CREATE SCHEMA memory.s; CREATE SEQUENCE memory.s.q; SELECT nextval('memory.s.q');", 6, 1)
                ,
                    ( "CREATE SCHEMA memory.s; CREATE TYPE memory.s.e AS ENUM ('a','b'); SELECT ('a'::memory.s.e='a')::INT;"
                    , 6
                    , 1
                    )
                , (shadow <> "CREATE TEMP VIEW v AS SELECT a FROM temp.t; DROP TABLE temp.t; SELECT a FROM v;", 8, 1)
                ,
                    ( shadow
                        <> "CREATE TEMP VIEW v AS SELECT a FROM temp.main.t; ALTER TABLE temp.t RENAME TO u; SELECT a FROM v;"
                    , 8
                    , 1
                    )
                ,
                    ( "CREATE SCHEMA s; CREATE TABLE s.t(a INT); INSERT INTO s.t VALUES(7); CREATE TEMP VIEW v AS SELECT a FROM temp.t; USE memory.s; SELECT a FROM v;"
                    , 9
                    , 7
                    )
                ,
                    ( "CREATE SCHEMA s; CREATE TABLE s.t(a INT); INSERT INTO s.t VALUES(7); CREATE TEMP VIEW v AS SELECT a FROM temp.main.t; USE memory.s; SELECT a FROM v;"
                    , 9
                    , 1
                    )
                , (shadow <> "UPDATE main.t SET a=42; SELECT a FROM temp.main.t;", 7, 42)
                , (shadow <> "ALTER TABLE main.t RENAME TO u; SELECT a FROM u;", 7, 2)
                , (shadow <> "ALTER TABLE memory.main.t RENAME TO u; SELECT a FROM memory.main.u;", 7, 1)
                , (shadow <> "DROP TABLE main.t; SELECT a FROM t;", 7, 1)
                ]
                $ \(suffix, root, expected) -> do
                    let sql = prefix <> suffix
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "no global fence" (IntSet.notMember 3 deps)
                    assertEqual "original" [[Number expected]] =<< execDuckOrFail sql
                    assertEqual "dependency slice" [[Number expected]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB views retain the source spelling across renames and replacement" $ do
            let prefix = "CREATE TABLE t(k INT); INSERT INTO t VALUES(1); CREATE VIEW v AS SELECT k AS y FROM t; "
            forM_
                [ ("ALTER TABLE t RENAME TO u; CREATE TABLE t(k INT); INSERT INTO t VALUES(2);", 2)
                , ("DROP TABLE t; CREATE TABLE t(k INT); INSERT INTO t VALUES(2);", 2)
                , ("ALTER TABLE t RENAME COLUMN k TO j; ALTER TABLE t ADD COLUMN k INT; UPDATE t SET k=9;", 9)
                ]
                $ \(changes, expected) -> do
                    let sql = prefix <> changes <> " CREATE TABLE noise(z INT); SELECT y FROM v;"
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 8
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool
                        "keep the replacement, not unrelated DDL"
                        (IntSet.member 6 deps && IntSet.notMember 7 deps)
                    assertEqual "original" [[Number expected]] =<< execDuckOrFail sql
                    assertEqual "dependency slice" [[Number expected]] =<< execDuckOrFail sliceSql
            let shadow =
                    prefix
                        <> "CREATE TEMP TABLE t(k INT); INSERT INTO temp.t VALUES(2); CREATE VIEW w AS SELECT y FROM v; "
                        <> "ALTER TABLE temp.t RENAME TO u; CREATE TABLE noise(z INT); SELECT y FROM w;"
            (_, _, deps, sliceSql) <- parseAndSlice DuckDB shadow 9
            assertBool "release a later temp shadow" (IntSet.member 7 deps && IntSet.notMember 8 deps)
            assertEqual "original" [[Number 1]] =<< execDuckOrFail shadow
            assertEqual "dependency slice" [[Number 1]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB dotted STRUCT fields retain source writes in queries, views and CTAS" $ do
            let prefix =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT,s STRUCT(n STRUCT(b INT)),spare INT);"
                        , "INSERT INTO t VALUES (1,{'n':{'b':2}},3);"
                        , "UPDATE t SET s={'n':{'b':42}};"
                        , "UPDATE t SET spare=4;"
                        ]
            forM_
                [ ("SELECT a,s.n.b FROM t;", 5, [[Number 1, Number 42]])
                , ("SELECT a FROM t AS s WHERE s.n.b=42;", 5, [[Number 1]])
                , ("CREATE VIEW v AS SELECT a FROM t AS q WHERE q.s.n.b=42; SELECT a FROM v;", 6, [[Number 1]])
                , ("CREATE TABLE v AS SELECT a,main.t.s.n.b AS p FROM t; SELECT p FROM v;", 6, [[Number 42]])
                ]
                $ \(query, root, expected) -> do
                    let sql = prefix <> query
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "only the relevant writer" (IntSet.member 3 deps && IntSet.notMember 4 deps)
                    assertEqual "original" expected =<< execDuckOrFail sql
                    assertEqual "dependency slice" expected =<< execDuckOrFail sliceSql
        , testCase "DuckDB can bind a STRUCT column even when its name is a relation alias" $ do
            let prefix =
                    "CREATE TABLE t(a INT,s STRUCT(b INT),spare INT); INSERT INTO t VALUES (1,{'b':2},3); UPDATE t SET s={'b':42}; UPDATE t SET spare=4;"
            forM_
                [ ("SELECT s.b FROM t AS s;", 5, 42)
                , ("CREATE VIEW w AS SELECT DISTINCT s.b AS x FROM t AS s; SELECT x FROM w;", 6, 42)
                , ("CREATE VIEW v AS SELECT a,s.b AS p FROM t AS s;SELECT p FROM v;", 6, 42)
                ,
                    ( "CREATE TABLE u(k INT);INSERT INTO u VALUES(1);CREATE VIEW v AS SELECT t.a FROM u AS s CROSS JOIN t WHERE s.b=42;SELECT a FROM v;"
                    , 8
                    , 1
                    )
                ]
                \(suffix, root, expected) -> do
                    let sql = prefix <> suffix
                    (_, _, deps, sliced) <- parseAndSlice DuckDB sql root
                    assertBool "only the relevant writer" (IntSet.member 3 deps && IntSet.notMember 4 deps)
                    forM_ [sql, sliced] (assertEqual "STRUCT field" [[Number expected]] <=< execDuckOrFail)
        , testCase "DuckDB FILTER without WHERE retains predicate-only writes in aggregates and windows" $ do
            let prefix =
                    BSC.unlines
                        [ "CREATE TABLE t(i INT, p BOOL);"
                        , "INSERT INTO t VALUES (1,false), (2,false), (3,true);"
                        , "UPDATE t SET p=true WHERE i=2;"
                        , "CREATE TABLE noise(z INT);"
                        ]
            forM_
                [ ("SELECT sum(i) FILTER(p) FROM t;", [[Number 5]])
                ,
                    ( "SELECT i, sum(i) FILTER(p) OVER(ORDER BY i) FROM t ORDER BY i;"
                    , [[Number 1, Null], [Number 2, Number 2], [Number 3, Number 5]]
                    )
                ]
                $ \(query, expected) -> do
                    let sql = prefix <> query
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 5
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "predicate-only update retained" (IntSet.member 3 deps)
                    assertBool "unrelated table excluded" (not (IntSet.member 4 deps))
                    fullRows <- execDuckOrFail sql
                    assertEqual "native result" expected fullRows
                    assertEqual "native slice agrees" fullRows =<< execDuckOrFail sliceSql
        , testCase "DuckDB FETCH ONLY preserves its count dependency in the native slice" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE cap(n INT);"
                        , "INSERT INTO cap VALUES (1);"
                        , "UPDATE cap SET n=2;"
                        , "CREATE TABLE noise(z INT);"
                        , "SELECT range FROM range(4) ORDER BY range OFFSET 1 ROW FETCH NEXT (SELECT n FROM cap) ROWS ONLY;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 5
            _ <- singleUnitFacts parsed 5
            assertBool "retain FETCH count update" (IntSet.member 3 deps)
            assertBool "drop unrelated table" (not (IntSet.member 4 deps))
            let expected = [[Number 1], [Number 2]]
            assertEqual "native original" expected =<< execDuckOrFail sql
            assertEqual "native slice" expected =<< execDuckOrFail sliceSql
            executeDuckDBFixture "SELECT 1 ORDER BY 1 FETCH NEXT ROW WITH TIES;" >>= \case
                Left err -> assertBool (show err) ("at or near \"WITH\"" `T.isInfixOf` err)
                Right rows -> assertFailure ("unexpected native WITH TIES result: " <> show rows)
        , testCase "DuckDB percentage LIMIT preserves reads in its operand and the live slice" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE pct(v INT);"
                        , "INSERT INTO pct VALUES (5);"
                        , "UPDATE pct SET v=20;"
                        , "CREATE TABLE noise(z INT);"
                        , "SELECT range FROM range(10) ORDER BY range OFFSET 1 LIMIT (SELECT v FROM pct)%;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 5
            assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "percentage expression reads the update" (IntSet.member 3 deps)
            assertBool "unrelated table is excluded" (not (IntSet.member 4 deps))
            fullRows <- execDuckOrFail sql
            assertEqual "percentage applies to the source cardinality" [[Number 1], [Number 2]] fullRows
            sliceRows <- execDuckOrFail sliceSql
            assertEqual "native slice equals original" fullRows sliceRows
        , testCase "DuckDB percentage LIMIT can round down to no rows" $ do
            let sql = "SELECT 1 FROM range(10) LIMIT 5 PERCENT;"
            (parsed, _, _, _) <- parseAndSlice DuckDB sql 1
            assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertEqual "a positive percentage need not produce a row" [] =<< execDuckOrFail sql
        , testCase "DuckDB prefix aliases resolve view outputs and qualified reads" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE base(i INT, v INT);"
                        , "INSERT INTO base VALUES (1,2);"
                        , "UPDATE base SET v=7 WHERE i=1;"
                        , "CREATE TABLE noise(z INT);"
                        , "CREATE VIEW view2 AS SELECT projected: t.v FROM t: base;"
                        , "SELECT projected FROM view2;"
                        ]
            (parsed, _, deps, _) <- parseAndSlice DuckDB sql 6
            assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "read through both aliases" (IntSet.member 3 deps)
            assertBool "unrelated table is excluded" (not (IntSet.member 4 deps))
        , testCase "DuckDB bare relation alias reads a row, not a same-named phantom column" $ do
            let prefix = "CREATE TABLE base(i INT,v INT); INSERT INTO base VALUES (1,2); UPDATE base SET v=7; "
            forM_
                [ (prefix <> "SELECT p: t FROM t: base;", 4)
                , (prefix <> "SELECT p: main.base FROM base;", 4)
                , (prefix <> "SELECT base.i, q.p FROM base, q: (SELECT p: base);", 4)
                , (prefix <> "CREATE VIEW vr AS SELECT p: t FROM t: base; SELECT p FROM vr;", 5)
                ]
                $ \(sql, root) -> do
                    (parsed, _, deps, _) <- parseAndSlice DuckDB sql root
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "the projected row includes the updated field" (IntSet.member 3 deps)
        , testCase "DuckDB prefix aliases don't close expanding or duplicate catalog outputs" $
            forM_ ["p: COLUMNS(*) + 1", "p: unnest(s)", "p: 1, p: 2"] $ \projection -> do
                let sql = "CREATE TABLE out AS SELECT " <> projection <> " FROM (SELECT 1 a, 2 b) s;"
                (parsed, _, _, _) <- parseAndSlice DuckDB sql 1
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                facts <- singleUnitFacts parsed 1
                case [tableColumns t | DefineTableOp t <- factOps facts] of
                    [[]] -> pure ()
                    other -> assertFailure ("expected unknown output schema, got " <> show other)
        , testCase "USING SAMPLE keeps FROM and predicate dependencies in a sampled view" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(i INTEGER, ok BOOL);"
                        , "INSERT INTO t VALUES (1,false),(2,false);"
                        , "UPDATE t SET ok=true WHERE i=2;"
                        , "CREATE TABLE noise(z INT);"
                        , "CREATE VIEW sampled AS SELECT i FROM t WHERE ok USING SAMPLE 100% (bernoulli,42);"
                        , "SELECT i FROM sampled ORDER BY i;"
                        ]
            (parsed, _, deps, _) <- parseAndSlice DuckDB sql 6
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "predicate-only write retained" (IntSet.member 3 deps)
            assertBool "unrelated relation is excluded" (not (IntSet.member 4 deps))
        , testCase "JOIN contract: USING reads the right key, not the right output row" $
            forM_ ["SEMI", "ANTI"] \kind -> do
                let setup = Join.filteringWithUnrelatedWrite
                    sql = Join.script setup (Join.filteringQuery kind)
                    root = length setup + 1
                (parsed, _, deps, _) <- parseAndSlice DuckDB sql root
                facts <- singleUnitFacts parsed root
                let rhs = [readColumns r | ReadOp r <- factOps facts, nameText (nameRefName (readSource r)) == "b"]
                assertEqual "right contributes match key, not whole-row output" [[Ident "id"]] rhs
                assertBool "retain right key-changing update" (IntSet.member 5 deps)
                assertBool "non-key RHS update is irrelevant" (not (IntSet.member 6 deps))
        , testCase "JOIN contract: native left-only rows, duplicate matches and NULLs survive slicing" $
            forM_
                [ ("SEMI", [[Number 1, Number 10], [Number 1, Number 11]])
                , ("ANTI", [[Null, Number 9], [Number 2, Number 20]])
                ]
                \(kind, rows) -> do
                    let sql = Join.script Join.filteringWithUnrelatedWrite (Join.filteringQuery kind)
                    (_, _, _, sliceSql) <- parseAndSlice DuckDB sql (length Join.filteringWithUnrelatedWrite + 1)
                    assertEqual "native original" rows =<< execDuckOrFail sql
                    assertEqual "native slice" rows =<< execDuckOrFail sliceSql
        , testCase "DuckDB filter join supports correlated ON and view consumers" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE a(id INT, payload INT);"
                        , "INSERT INTO a VALUES (1,10),(2,20);"
                        , "CREATE TABLE b(id INT, enabled BOOL);"
                        , "INSERT INTO b VALUES (1,false),(2,false);"
                        , "UPDATE b SET enabled=true WHERE id=2;"
                        , "CREATE TABLE c(i INT);"
                        , "INSERT INTO c VALUES (2);"
                        , "CREATE VIEW matched AS SELECT l.payload FROM a l SEMI JOIN b r ON l.id=r.id AND r.enabled AND EXISTS (SELECT 1 FROM c WHERE c.i=r.id);"
                        , "SELECT payload FROM matched;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 9
            _ <- singleUnitFacts parsed 8
            assertBool "right predicate and subquery writes retained" (all (`IntSet.member` deps) [5, 7])
            assertEqual "native result" [[Number 20]] =<< execDuckOrFail sql
            assertEqual "slice preserves result" [[Number 20]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB NATURAL filtering joins retain implicit matching-column writes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE a(i INT, keep INT);"
                        , "INSERT INTO a VALUES (1,10),(2,20);"
                        , "CREATE TABLE b(i INT);"
                        , "INSERT INTO b VALUES (3);"
                        , "UPDATE b SET i=2;"
                        , "CREATE VIEW unmatched AS SELECT keep FROM a NATURAL ANTI JOIN b;"
                        , "SELECT keep FROM unmatched ORDER BY keep;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 7
            _ <- singleUnitFacts parsed 6
            assertBool "implicit key write retained" (IntSet.member 5 deps)
            assertEqual "native result" [[Number 10]] =<< execDuckOrFail sql
            assertEqual "slice preserves result" [[Number 10]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB MERGE USING keeps both matching inputs in native slices" $ do
            let setup =
                    [ "CREATE TABLE dst(id INT, k INT, val INT);"
                    , "INSERT INTO dst VALUES (1,7,100),(1,8,200);"
                    , "CREATE TABLE src(raw_id INT, raw_key INT, payload INT);"
                    , "INSERT INTO src VALUES (2,5,9);"
                    , "UPDATE src SET raw_id=1;"
                    , "UPDATE src SET raw_key=7;"
                    , "CREATE TABLE unrelated(z INT);"
                    , "INSERT INTO unrelated VALUES (666);"
                    ]
                sourceVariants =
                    [ "src AS s(id,k,payload)"
                    , "(SELECT raw_id AS id, raw_key AS k, payload FROM src) AS s"
                    ]
                query = "SELECT val FROM dst ORDER BY id,k;"
            forM_ sourceVariants $ \source -> do
                let merge =
                        "MERGE INTO dst AS d USING "
                            <> source
                            <> " USING (id,k) WHEN MATCHED THEN UPDATE SET val=s.payload;"
                    sql = BSC.unlines (setup ++ [merge, query])
                    expected = [[Number 9], [Number 200]]
                (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 10
                _ <- singleUnitFacts parsed 9
                assertBool "retain both match-changing updates" (all (`IntSet.member` deps) [5, 6, 9])
                assertBool "drop the unrelated history" (all (`IntSet.notMember` deps) [7, 8])
                assertEqual "native result" expected =<< execDuckOrFail sql
                assertEqual "native slice" expected =<< execDuckOrFail sliceSql
        , testCase "DuckDB filtering joins retain other USING keys and conservatively read renamed columns" $ do
            let setup =
                    [ "CREATE TABLE a(id INT, bridge INT, payload INT);"
                    , "INSERT INTO a VALUES (1,9,10);"
                    , "CREATE TABLE c(bridge INT, tag INT);"
                    , "INSERT INTO c VALUES (3,7);"
                    , "UPDATE c SET bridge=9 WHERE tag=7;"
                    , "CREATE TABLE b(id INT);"
                    , "INSERT INTO b VALUES (2);"
                    , "UPDATE b SET id=1;"
                    ]
            forM_
                [ "SELECT a.payload FROM a INNER JOIN c USING (bridge) SEMI JOIN b r(renamed) ON a.id=r.renamed;"
                , "SELECT a.payload FROM (a INNER JOIN c USING (bridge)) SEMI JOIN b r(renamed) ON a.id=r.renamed;"
                ]
                \query -> do
                    let sql = BSC.unlines (setup ++ [query])
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 9
                    _ <- singleUnitFacts parsed 9
                    assertBool "retain both match-changing updates" (all (`IntSet.member` deps) [5, 8])
                    assertEqual "native result" [[Number 10]] =<< execDuckOrFail sql
                    assertEqual "slice retains both joins" [[Number 10]] =<< execDuckOrFail sliceSql
        , testCase "DuckDB filtering joins retain match reads inside a CTE and a separate view" $ do
            let inputs =
                    [ "CREATE TABLE a(id INT, p INT);"
                    , "INSERT INTO a VALUES (1,10);"
                    , "CREATE TABLE b(id INT, bridge INT);"
                    , "INSERT INTO b VALUES (1,9);"
                    , "CREATE TABLE c(bridge INT, tag INT);"
                    , "INSERT INTO c VALUES (3,7);"
                    , "UPDATE c SET bridge=9 WHERE tag=7;"
                    ]
                rhs = "SELECT b.id FROM b JOIN c USING (bridge) WHERE c.tag=7"
                selectMatched = "SELECT a.p FROM a SEMI JOIN rhs USING (id);"
            forM_
                [ (inputs ++ ["WITH rhs AS (" <> rhs <> ") " <> selectMatched], 8)
                , (inputs ++ ["CREATE VIEW rhs AS " <> rhs <> ";", selectMatched], 9)
                ]
                \(stmts, root) -> do
                    let sql = BSC.unlines stmts
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    _ <- singleUnitFacts parsed root
                    assertBool "retain unprojected CTE/view join key" (IntSet.member 7 deps)
                    assertEqual "native result" [[Number 10]] =<< execDuckOrFail sql
                    assertEqual "slice retains match" [[Number 10]] =<< execDuckOrFail sliceSql
        , testCase "JOIN contract: grouped input alias uses conservative column reads" $ do
            let root = length Join.groupedSetup + 1
            (parsed, _, deps, _) <- parseAndSlice DuckDB (Join.script Join.groupedSetup Join.groupedQuery) root
            facts <- singleUnitFacts parsed root
            let rhs = [readColumns r | ReadOp r <- factOps facts, nameText (nameRefName (readSource r)) == "b"]
            assertEqual "group alias cannot narrow reads to a particular column" [[]] rhs
            assertBool "retain group output match-changing update" (IntSet.member 7 deps)
        , testCase "JOIN contract: grouped input matches survive native slicing" $ do
            let sql = Join.script Join.groupedSetup Join.groupedQuery
            (_, _, _, sliceSql) <- parseAndSlice DuckDB sql (length Join.groupedSetup + 1)
            assertEqual "native original" [[Number 2]] =<< execDuckOrFail sql
            assertEqual "native slice" [[Number 2]] =<< execDuckOrFail sliceSql
        , testCase "JOIN contract: native conditionless joins expose their combined left row" $
            forM_
                [ ("CROSS JOIN", [Number 1, Number 8, Number 1, Number 10])
                , ("NATURAL JOIN", [Number 1, Number 8, Number 10])
                , ("POSITIONAL JOIN", [Number 1, Number 8, Number 1, Number 10])
                ]
                \(joinPrefix, row) -> do
                    let sql = Join.script Join.chainSetup (Join.chainQuery joinPrefix)
                        root = length Join.chainSetup + 1
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    _ <- singleUnitFacts parsed root
                    assertBool "retain right matching write" (IntSet.member 7 deps)
                    assertEqual "native combined left row" [row] =<< execDuckOrFail sql
                    assertEqual "native slice" [row] =<< execDuckOrFail sliceSql
        , testCase "DuckDB ASOF JOIN directions preserve the right match and unmatched rows in native slices" $ do
            let leftKeyWrite = "UPDATE a SET ts=4 WHERE ts=7;"
                rightKeyWrite = "UPDATE b SET ts=3 WHERE v=33;"
                setup =
                    [ "CREATE TABLE a(ts INT);"
                    , "CREATE TABLE b(ts INT, v INT);"
                    , "INSERT INTO a VALUES (0),(2),(7);"
                    , "INSERT INTO b VALUES (1,11),(5,33),(6,66);"
                    , leftKeyWrite
                    , rightKeyWrite
                    , "CREATE TABLE noise(z INT);"
                    ]
                -- The original and slice assertions check unmatched rows, too.
                matchedPairs = filter (notElem Null)
                matched = [[Number 2, Number 11], [Number 4, Number 33]]
            forM_
                [ ("ASOF", " ON a.ts>=b.ts", matched)
                , ("ASOF INNER", " USING (ts)", matched)
                , ("ASOF LEFT OUTER", " ON a.ts>=b.ts", [Number 0, Null] : matched)
                , ("ASOF RIGHT", " USING (ts)", matched ++ [[Null, Number 66]])
                ]
                \(op, constraint, expected) -> do
                    let query = "SELECT a.ts,b.v FROM a " <> op <> " JOIN b" <> constraint <> " ORDER BY a.ts NULLS LAST,b.v;"
                        sql = Join.script setup query
                        root = length setup + 1
                    (parsed, graph, deps, sliceSql) <- parseAndSlice DuckDB sql root
                    _ <- singleUnitFacts parsed root
                    assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                    assertEqual "both key writes, not noise" ([1 .. root - 2] ++ [root]) (IntSet.toList deps)
                    assertEqual "native original" expected =<< execDuckOrFail sql
                    assertEqual "native graph slice" expected =<< execDuckOrFail sliceSql
                    assertEqual
                        "without the left key write, ts=7 matches v=66"
                        [[Number 2, Number 11], [Number 7, Number 66]]
                        . matchedPairs
                        =<< execDuckOrFail (Join.script (List.delete leftKeyWrite setup) query)
                    assertEqual
                        "without the right key write, ts=4 matches v=11"
                        [[Number 2, Number 11], [Number 4, Number 11]]
                        . matchedPairs
                        =<< execDuckOrFail (Join.script (List.delete rightKeyWrite setup) query)
        , testCase "DuckDB ASOF JOIN views retain recorded reads and avoid generic join removal" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE a(ts INT,p INT);"
                        , "CREATE TABLE b(ts INT);"
                        , "INSERT INTO a VALUES (0,10),(4,40);"
                        , "INSERT INTO b VALUES (5);"
                        , "CREATE VIEW matched AS SELECT a.p FROM a ASOF INNER JOIN b USING (ts);"
                        , "UPDATE b SET ts=3;"
                        , "SELECT p FROM matched ORDER BY p;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 7
            facts <- singleUnitFacts parsed 5
            case [viewColumnLineage v | DefineViewOp v <- factOps facts] of
                [[]] -> pure ()
                other -> assertFailure ("expected recorded view reads rather than narrow lineage, got " <> show other)
            assertBool "unprojected right-side key update survives" (IntSet.member 6 deps)
            assertEqual "view result" [[Number 40]] =<< execDuckOrFail sql
            assertEqual "native view slice" [[Number 40]] =<< execDuckOrFail sliceSql
            let options = (defaultParseOptions DuckDB) {parseSyntaxEdits = True}
            forM_ [("ASOF LEFT JOIN", False), ("LEFT JOIN", True)] \(op, removable) -> do
                let query = "SELECT a.ts FROM a " <> op <> " b ON a.ts>=b.ts LEFT JOIN c ON a.ts=c.ts;"
                edited <- either (assertFailure . show) pure (parseFrontend options query)
                sf <- singleUnitFacts edited 1
                assertBool "fixture has a SELECT rather than a parse error" (not (null (factOps sf)))
                let removed =
                        [ BSC.take (parserEditStart e) query <> parserEditReplacement e <> BSC.drop (parserEditEnd e) query
                        | u <- parsedUnits edited
                        , Just unit <- [unitFacts u]
                        , e <- factEdits unit
                        , parserEditLabel e == "remove-join"
                        ]
                assertEqual
                    "only the ordinary sibling join may be removed from the ASOF query"
                    (if removable then 2 else 1)
                    (length removed)
                assertBool "ASOF stays intact" (removable || all (BSC.isInfixOf op) removed)
        , testCase "DuckDB TABLESAMPLE keeps physical-order writes through tables, CTEs, and views" $ do
            let sample = " TABLESAMPLE reservoir(2 ROWS) REPEATABLE(42)"
                setup =
                    [ "CREATE TABLE t(i INT, j INT PRIMARY KEY);"
                    , "INSERT INTO t SELECT range, range FROM range(10);"
                    , "CREATE VIEW v AS SELECT i FROM t;"
                    , "CREATE VIEW sampled AS SELECT i FROM v" <> sample <> ";"
                    ]
                moved = "UPDATE t SET j=j+100 WHERE i BETWEEN 4 AND 5;"
                overwritten = "UPDATE t SET j=i+200;"
                noise = "CREATE TABLE noise(z INT);"
            forM_
                [ "SELECT i FROM t" <> sample
                , "SELECT i FROM v" <> sample
                , "SELECT i FROM (SELECT i FROM t) q" <> sample
                , "WITH c AS (SELECT i FROM t) SELECT i FROM c" <> sample
                , "SELECT i FROM sampled"
                ]
                \query -> do
                    let result = query <> " ORDER BY i;"
                        sql = BSC.unlines (setup ++ [moved, overwritten, noise, result])
                    (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 8
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "retain unprojected primary-key update" (IntSet.member 5 deps)
                    assertBool "sample-order fence conservatively retains earlier input" (IntSet.member 7 deps)
                    assertEqual "before row movement" [[Number 4], [Number 5]]
                        =<< execDuckOrFail (BSC.unlines (setup ++ [overwritten, result]))
                    rows <- execDuckOrFail sql
                    assertEqual "after row movement" [[Number 6], [Number 7]] rows
                    assertEqual "sampled slice" rows =<< execDuckOrFail sliceSql
        , testCase "DuckDB TABLESAMPLE size units survive native execution and read classification" $ do
            forM_ [("100 PERCENT", [[Number 1]]), ("0 ROWS", [])] \(size, expected) -> do
                let sql =
                        "CREATE TABLE t(i INT); INSERT INTO t VALUES (1); SELECT 1 FROM t TABLESAMPLE ("
                            <> size
                            <> ") LIMIT 1;"
                (parsed, _, _, sliceSql) <- parseAndSlice DuckDB sql 3
                facts <- singleUnitFacts parsed 3
                assertBool
                    "named evaluation fence"
                    (DuckDBSampleOrderBarrier `elem` map barrierReason (factBarriers facts))
                assertEqual
                    "not a plain row-existence read"
                    [ReadData]
                    [readMode r | ReadOp r <- factOps facts]
                assertEqual "native full result" expected =<< execDuckOrFail sql
                assertEqual "native slice" expected =<< execDuckOrFail sliceSql
        , testCase "DuckDB defers view TABLESAMPLE and evaluates CTAS only WITH DATA" $
            forM_ [("WITH NO DATA", False), ("WITH DATA", True)] \(population, evaluates) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(i INT);"
                            , "INSERT INTO t VALUES (1);"
                            , "CREATE VIEW v AS SELECT i FROM t TABLESAMPLE (2 ROWS);"
                            , "CREATE TABLE copy AS SELECT i FROM v TABLESAMPLE (2 ROWS) " <> population <> ";"
                            , "SELECT count(*) FROM copy;"
                            ]
                (parsed, _, _, sliceSql) <- parseAndSlice DuckDB sql 5
                let hasOrderFence = elem DuckDBSampleOrderBarrier . map barrierReason . factBarriers
                viewFacts <- singleUnitFacts parsed 3
                copyFacts <- singleUnitFacts parsed 4
                assertBool "ordinary view defers sampling" (not (hasOrderFence viewFacts))
                assertEqual "CTAS fences only when populated" evaluates (hasOrderFence copyFacts)
                let rows = [[Number (if evaluates then 1 else 0)]]
                assertEqual "native CTAS" rows =<< execDuckOrFail sql
                assertEqual "native CTAS slice" rows =<< execDuckOrFail sliceSql
        , windowFrameExclusionNativeTest DuckDB execDuckOrFail
        , testCase "GROUP BY ALL inside a view preserves unprojected grouping-key updates" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT, x INT, y INT);"
                        , "INSERT INTO t VALUES (1, 1, 1), (2, 1, 1);"
                        , "UPDATE t SET y=2 WHERE id=2;"
                        , "CREATE VIEW v AS SELECT x, y FROM t GROUP BY ALL;"
                        , "SELECT x FROM v ORDER BY x;"
                        ]
            (parsed, _, deps, sliceSql) <- parseAndSlice DuckDB sql 5
            assertBool "the grouped view parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "a nonselected grouping key can change row count" (IntSet.member 3 deps)
            assertEqual "two groups, same projected value" [[Number 1], [Number 1]] =<< execDuckOrFail sql
            assertEqual "slice preserves both groups" [[Number 1], [Number 1]] =<< execDuckOrFail sliceSql
        , testCase "ORDER BY ALL sorts projected values and does not read a physical all column" $ do
            let prefix =
                    [ "CREATE TABLE t(x int, y int, \"all\" int);"
                    , "INSERT INTO t VALUES (2,1,3), (2,9,2), (1,6,1), (NULL,4,0);"
                    ]
                sql = BSC.unlines (prefix ++ ["SELECT x, y FROM t ORDER BY ALL DESC NULLS LAST;"])
            (parsed, graph, _, sliceSql) <- parseAndSlice DuckDB sql 3
            facts <- singleUnitFacts parsed 3
            assertEqual
                "no phantom read of all"
                [[Ident "x", Ident "y"]]
                [readColumns r | ReadOp r <- factOps facts]
            assertEqual "no fallback or fence" 0 (graphBarrierActions graph)
            full <- execDuckOrFail sql
            assertEqual
                "all output columns sort in projection order"
                [[Number 2, Number 9], [Number 2, Number 1], [Number 1, Number 6], [Null, Number 4]]
                full
            assertEqual "slice preserves row order" full =<< execDuckOrFail sliceSql
            forM_ ["\"all\"", "t.all"] $ \name -> do
                let ordinarySql = BSC.unlines (prefix ++ ["SELECT x FROM t ORDER BY " <> name <> ";"])
                (ordinaryParsed, _, _, _) <- parseAndSlice DuckDB ordinarySql 3
                ordinary <- singleUnitFacts ordinaryParsed 3
                assertEqual "actual sort column is retained" (Set.fromList [Ident "x", Ident "all"]) $
                    Set.fromList [c | ReadOp r <- factOps ordinary, c <- readColumns r]
                assertEqual
                    "actual sort column is different from the projection"
                    [[Null], [Number 1], [Number 2], [Number 2]]
                    =<< execDuckOrFail ordinarySql
        , testCase "ORDER BY ALL in a view retains a sort column that the outer query does not project" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(sort_key int, val int);"
                        , "INSERT INTO t VALUES(1,10),(2,20);"
                        , "UPDATE t SET sort_key=3 WHERE val=10;"
                        , "CREATE VIEW v AS SELECT sort_key, val FROM t ORDER BY ALL LIMIT 1;"
                        , "SELECT val FROM v;"
                        ]
            (_, _, deps, sliceSql) <- parseAndSlice DuckDB sql 5
            assertBool "sort-key write determines the row LIMIT returns" (IntSet.member 3 deps)
            full <- execDuckOrFail sql
            assertEqual "live sort-key mutation changes the chosen row" [[Number 20]] full
            assertEqual "slice preserves the chosen row" full =<< execDuckOrFail sliceSql
        , testCase "nextval is non-transactional across ROLLBACK without GlobalScope fence" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z INT);"
                        , "CREATE SEQUENCE seq_d;"
                        , "BEGIN;"
                        , "SELECT nextval('seq_d');"
                        , "ROLLBACK;"
                        , "SELECT nextval('seq_d');"
                        ]
            fullRows <- execDuckOrFail sql
            assertEqual "live DuckDB advances sequence across ROLLBACK" [[Number 2]] fullRows
            (parsed, graph, deps, sliceSql) <- parseAndSlice DuckDB sql 6
            assertBool "no GlobalScope fence on DuckDB nextval" (not (graphHasGlobalBarrier graph))
            seqFacts <- singleUnitFacts parsed 4
            assertEqual
                "nextval recorded as non-transactional SequenceWrite"
                [ False
                ]
                [sequenceWriteTransactional sw | WriteSequenceOp sw <- factOps seqFacts]
            assertBool "retains CREATE SEQUENCE seq_d" (IntSet.member 2 deps)
            assertBool "retains first nextval" (IntSet.member 4 deps)
            assertBool "excludes unrelated noise" (not (IntSet.member 1 deps))
            sliceRows <- execDuckOrFail sliceSql
            assertEqual "slice reproduces exact DuckDB sequence state" fullRows sliceRows
        , testCase "PIVOT isolates unrelated tables with zero barriers and identical slice result" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z INT);"
                        , "INSERT INTO noise VALUES (99);"
                        , "CREATE TABLE sales (yr INT, amt INT);"
                        , "INSERT INTO sales VALUES (2025, 42);"
                        , "PIVOT sales ON yr USING count(*);"
                        ]
            fullRows <- execDuckOrFail sql
            (_, graph, deps, sliceSql) <- parseAndSlice DuckDB sql 5
            assertBool "no GlobalScope fence on PIVOT" (not (graphHasGlobalBarrier graph))
            assertEqual "zero barrier statements" 0 (graphBarrierStatements graph)
            assertBool "retains sales DDL" (IntSet.member 3 deps)
            assertBool "retains sales INSERT" (IntSet.member 4 deps)
            assertBool "excludes noise DDL" (not (IntSet.member 1 deps))
            assertBool "excludes noise INSERT" (not (IntSet.member 2 deps))
            sliceRows <- execDuckOrFail sliceSql
            assertEqual "slice produces identical PIVOT result" fullRows sliceRows
        , testCase "CREATE VIEW resolves shadowing TEMP table dynamically and falls back after DROP" $ do
            let sqlTemp =
                    BSC.unlines
                        [ "CREATE TABLE s (a INT);"
                        , "INSERT INTO s VALUES (10);"
                        , "CREATE TEMP TABLE s (a INT);"
                        , "INSERT INTO s VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "CREATE VIEW v AS SELECT a FROM s;"
                        , "SELECT a FROM v;"
                        ]
                sqlDrop =
                    BSC.unlines
                        [ "CREATE TABLE s (a INT);"
                        , "INSERT INTO s VALUES (10);"
                        , "CREATE TEMP TABLE s (a INT);"
                        , "INSERT INTO s VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "CREATE VIEW v AS SELECT a FROM s;"
                        , "DROP TABLE s;"
                        , "SELECT a FROM v;"
                        ]
            rTemp <- execDuckOrFail sqlTemp
            assertEqual "DuckDB view sees TEMP shadow first" [[Number 20]] rTemp
            (_, _, depsT, sliceTemp) <- parseAndSlice DuckDB sqlTemp 7
            assertBool "view slice keeps TEMP table when shadowing" (IntSet.member 3 depsT)
            assertBool "view slice excludes noise" (not (IntSet.member 5 depsT))
            sliceTempRows <- execDuckOrFail sliceTemp
            assertEqual "view slice reproduces TEMP shadow value" rTemp sliceTempRows

            rDrop <- execDuckOrFail sqlDrop
            assertEqual "DuckDB view falls back to permanent s after DROP TABLE s" [[Number 10]] rDrop
            (_, _, depsD, sliceDrop) <- parseAndSlice DuckDB sqlDrop 8
            assertBool "post-drop view slice excludes noise" (not (IntSet.member 5 depsD))
            sliceDropRows <- execDuckOrFail sliceDrop
            assertEqual "post-drop slice reproduces permanent value" rDrop sliceDropRows
        , testCase "DuckDB semBeginPolicy matches nested BEGIN error behavior" $ do
            let sem = dialectSemantics (dialectProfile DuckDB)
            assertEqual "DuckDB BeginPolicy" BeginError (semBeginPolicy sem)
            assertEqual "DuckDB sequence transactional" False (semSequenceTransactional sem)
        ]

-- ---------------------------------------------------------------------------
-- 3. PostgreSQL 18 semantic policy & slice alignment
-- ---------------------------------------------------------------------------

postgresSemanticTests :: TestTree
postgresSemanticTests =
    testGroup
        "PostgreSQL 18 semantic alignment"
        [ updateReturningTests PostgreSQL Nothing
        , conflictReturningTests PostgreSQL Nothing
        , testCase "PostgreSQL ON COMMIT cannot disappear when creation lacks a temporary owner" $ do
            let check (prefix, declaration) = do
                    let sql = prefix ++ [declaration, "SELECT 42;"]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool (BSC.unpack declaration <> ": possible creation error") (graphHasGlobalBarrier graph)
                    assertBool
                        (BSC.unpack declaration <> ": preserve rejected DDL")
                        (IntSet.member (length sql - 1) deps)
            forM_ ["DROP", "DELETE ROWS", "PRESERVE ROWS"] $ \action ->
                forM_
                    [ ([], "CREATE TABLE t(k INT) ON COMMIT " <> action <> ";")
                    , ([], "CREATE UNLOGGED TABLE t(k INT) ON COMMIT " <> action <> ";")
                    , ([], "CREATE TABLE IF NOT EXISTS t(k INT) ON COMMIT " <> action <> ";")
                    , ([], "CREATE TABLE pg_temp.t ON COMMIT " <> action <> " AS SELECT 1 AS k;")
                    , ([], "CREATE TABLE pg_temp.t(k) ON COMMIT " <> action <> " AS SELECT 1 WITH NO DATA;")
                    ,
                        ( ["CREATE TEMP TABLE t(k INT);"]
                        , "CREATE UNLOGGED TABLE IF NOT EXISTS pg_temp.t(k INT) ON COMMIT " <> action <> ";"
                        )
                    ,
                        ( ["CREATE TABLE t(k INT);"]
                        , "CREATE TEMP TABLE IF NOT EXISTS public.t(k INT) ON COMMIT " <> action <> ";"
                        )
                    , (["SET search_path=pg_temp,public;"], "CREATE TABLE t ON COMMIT " <> action <> " AS SELECT 1 AS k;")
                    ,
                        ( ["CREATE TABLE public.t(k INT);", "CREATE TABLE public.src(k INT);"]
                        , "CREATE TEMP TABLE IF NOT EXISTS public.t ON COMMIT " <> action <> " AS SELECT missing FROM src;"
                        )
                    ]
                    check
        , testCase "PostgreSQL ON COMMIT keeps valid temporary bindings and known IF NOT EXISTS skips precise" $ do
            let check (setup, declaration, observations, expectedCreate) = do
                    let sql = "CREATE TABLE noise(k INT);" : setup ++ [declaration] ++ observations
                        dd = length setup + 2
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines sql) (length sql)
                    assertBool (BSC.unpack declaration <> ": no global fence") (not (graphHasGlobalBarrier graph))
                    assertBool "independent noise can disappear" (IntSet.notMember 1 deps)
                    assertEqual (BSC.unpack declaration) expectedCreate (IntSet.member dd deps)
            forM_ ["DROP", "DELETE ROWS", "PRESERVE ROWS"] $ \action ->
                forM_
                    [
                        ( ["CREATE TABLE t(k INT);"]
                        , "CREATE TABLE IF NOT EXISTS t(k INT) ON COMMIT " <> action <> ";"
                        , ["SELECT * FROM t;"]
                        , False
                        )
                    ,
                        ( ["CREATE VIEW t AS SELECT 1 AS k;"]
                        , "CREATE TABLE IF NOT EXISTS t ON COMMIT " <> action <> " AS SELECT 7 AS k;"
                        , ["SELECT k FROM t;"]
                        , False
                        )
                    ,
                        ( ["CREATE TEMP TABLE t(k INT);"]
                        , "CREATE TABLE IF NOT EXISTS pg_temp.t ON COMMIT " <> action <> " AS SELECT 7 AS k;"
                        , ["SELECT k FROM pg_temp.t;"]
                        , False
                        )
                    ,
                        ( ["CREATE TEMP TABLE t(k INT);"]
                        , "CREATE UNLOGGED TABLE IF NOT EXISTS pg_temp.t ON COMMIT " <> action <> " AS SELECT 7 AS k;"
                        , ["SELECT k FROM pg_temp.t;"]
                        , False
                        )
                    ,
                        ( ["BEGIN;"]
                        , "CREATE TABLE pg_temp.t(k INT) ON COMMIT " <> action <> ";"
                        , ["SELECT * FROM pg_temp.t;"]
                        , True
                        )
                    ,
                        ( ["BEGIN;", "SET LOCAL search_path=pg_temp,public;"]
                        , "CREATE TABLE t(k INT) ON COMMIT " <> action <> ";"
                        , ["SELECT * FROM pg_temp.t;"]
                        , True
                        )
                    ,
                        ( ["BEGIN;"]
                        , "CREATE TEMP TABLE t ON COMMIT " <> action <> " AS SELECT 1 AS k;"
                        , ["SELECT * FROM pg_temp.t;"]
                        , True
                        )
                    ]
                    check
        , testCase "PostgreSQL row values and RETURNING aliases retain the right stored fields"
            $ forM_
                [ ("SELECT t FROM t WHERE k=1;", True, False)
                , ("SELECT (r).q FROM t AS r WHERE k=1;", True, False)
                , ("UPDATE t SET p=7 RETURNING OLD.q,NEW.q;", True, False)
                , ("UPDATE t SET p=7 RETURNING WITH (OLD AS before) before, NEW;", True, False)
                , ("UPDATE t SET p=7 RETURNING WITH (NEW AS n) n.p, OLD.p;", False, False)
                , ("UPDATE t SET p=7 FROM s AS old WHERE k=j RETURNING old.q;", False, True)
                , ("UPDATE t SET p=7 FROM s WHERE k=j RETURNING WITH (OLD AS o) o.q;", True, False)
                , ("UPDATE t SET p=7 RETURNING (SELECT old.q FROM s AS old WHERE j=1);", False, True)
                ]
            $ \(stmt, keepsTarget, keepsSource) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE noise(x INT);"
                            , "CREATE TABLE t(k INT,p INT,q INT);"
                            , "INSERT INTO t VALUES(1,9,5);"
                            , "UPDATE t SET q=88;"
                            , "CREATE TABLE s(j INT,q INT);"
                            , "INSERT INTO s VALUES(1,0);"
                            , "UPDATE s SET q=66;"
                            , stmt
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
                assertBool "no global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
                assertEqual
                    (BSC.unpack stmt)
                    (keepsTarget, keepsSource)
                    (IntSet.member 4 deps, IntSet.member 7 deps)
        , testCase "PostgreSQL views keep composite fields beyond a scalar predicate" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(k INT, q INT);"
                        , "INSERT INTO t VALUES(1,5);"
                        , "UPDATE t SET q=88;"
                        , "CREATE VIEW v AS SELECT r AS rec FROM t AS r WHERE k=1;"
                        , "SELECT (rec).q FROM v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            assertBool
                "retain stored q without a global fence"
                (not (graphHasGlobalBarrier graph) && IntSet.member 3 deps)
        , testCase "PostgreSQL targetless, named and expression arbiters retain key writes"
            $ forM_
                [ ("", "CREATE TABLE noise(x INT);")
                , (" ON CONSTRAINT pk", "CREATE TABLE noise(x INT);")
                , ("((k+1))", "CREATE UNIQUE INDEX t_u ON t((k+1));")
                ]
            $ \(target, setup) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT CONSTRAINT pk PRIMARY KEY,p INT,spare INT);"
                            , setup
                            , "INSERT INTO t VALUES(1,9,2);"
                            , "UPDATE t SET k=42;"
                            , "UPDATE t SET spare=777;"
                            , "INSERT INTO t VALUES(42,7,3) ON CONFLICT" <> target <> " DO NOTHING;"
                            , "SELECT p FROM t ORDER BY p;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertBool "retain the key change" (IntSet.member 4 deps)
                assertBool "unrelated column stays removable" (IntSet.notMember 5 deps)
        , testCase "PostgreSQL conflict UPDATE cascades only from assigned keys" $
            forM_ [("DO UPDATE SET k=2", True), ("DO UPDATE SET p=7", False), ("DO NOTHING", False)] $ \(action, cascades) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(k INT PRIMARY KEY,p INT);"
                            , "CREATE TABLE ch(id INT REFERENCES t(k) ON UPDATE CASCADE);"
                            , "INSERT INTO t VALUES(1,9);"
                            , "INSERT INTO ch VALUES(1);"
                            , "INSERT INTO t VALUES(1,7) ON CONFLICT(k) " <> action <> ";"
                            , "SELECT id FROM ch;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual "child observes only the key mutation" cascades (IntSet.member 5 deps)
        , testCase "PostgreSQL JSONB existence operator reads both operands" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE documents(j jsonb);"
                        , "INSERT INTO documents VALUES ('{\"old\":true}');"
                        , "CREATE TABLE needles(lookup text);"
                        , "INSERT INTO needles VALUES ('old');"
                        , "UPDATE documents SET j = '{\"wanted\":true}'::jsonb;"
                        , "UPDATE needles SET lookup = 'wanted';"
                        , "CREATE TABLE noise(z integer);"
                        , "SELECT d.j ? k.lookup AS matched FROM documents d CROSS JOIN needles k;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "retain both operand updates" (all (`IntSet.member` deps) [5, 6])
            assertBool "leave out unrelated table" (not (IntSet.member 7 deps))
            facts <- singleUnitFacts parsed 8
            assertEqual
                "column reads, not placeholder reads"
                (Map.fromList [("documents", [Ident "j"]), ("needles", [Ident "lookup"])])
                (Map.fromList [(nameText (nameRefName (readSource r)), readColumns r) | ReadOp r <- factOps facts])
        , testCase "PostgreSQL JSONB existence operator preserves composite operand reads" $
            forM_
                [ "SELECT t.n, t.* ? 'x' AS matched FROM t JOIN helper h ON t.n=h.k;"
                , "SELECT t.n, public.t.* ? 'x' AS matched FROM t JOIN helper h ON t.n=h.k;"
                , "SELECT q.n, q.* ? 'x' AS matched FROM t AS q JOIN helper h ON q.n=h.k;"
                , "SELECT q.n, (SELECT q.* ? 'x' FROM helper h WHERE q.n=h.k) AS matched FROM t AS q;"
                ]
                \query -> do
                    let sql =
                            "CREATE TABLE t(n int,m int); INSERT INTO t VALUES (1,1); "
                                <> "UPDATE t SET m=2; CREATE TABLE helper(k int, spare int); "
                                <> query
                    (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                    facts <- singleUnitFacts parsed 5
                    assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                    assertEqual
                        "scope the whole row to the matching relation, alongside explicit column reads"
                        (Map.fromList [("t", (ReadData, [])), ("helper", (ReadData, [Ident "k"]))])
                        ( Map.fromList
                            [(nameText (nameRefName (readSource r)), (readMode r, readColumns r)) | ReadOp r <- factOps facts]
                        )
                    assertBool "the overload could read any column" (IntSet.member 3 deps)
        , testCase "TABLESAMPLE arguments and repeatable seed retain their reads" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE rows_to_sample(a INT);"
                        , "INSERT INTO rows_to_sample VALUES (1),(2);"
                        , "CREATE TABLE parameters(p INT,s INT);"
                        , "INSERT INTO parameters VALUES (0,0);"
                        , "UPDATE parameters SET p=100;"
                        , "UPDATE parameters SET s=42;"
                        , "SELECT a FROM rows_to_sample TABLESAMPLE BERNOULLI ((SELECT p FROM parameters)) REPEATABLE ((SELECT s FROM parameters));"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
            assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "no parse fence needed" (not (graphHasGlobalBarrier graph))
            assertBool "sample reads the rowset, argument and seed" (all (`IntSet.member` deps) [2, 5, 6])
        , testCase "zero-column SELECT still depends on source rows and predicate writes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT, enabled BOOL);"
                        , "INSERT INTO t VALUES (1, false), (2, false);"
                        , "UPDATE t SET enabled=true WHERE id=1;"
                        , "SELECT FROM t WHERE enabled ORDER BY id LIMIT 1;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertBool
                "source and zero-column SELECT parse"
                (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "no global barrier needed" (not (graphHasGlobalBarrier graph))
            assertBool
                "both the insert and predicate update affect row existence"
                (all (`IntSet.member` deps) [1, 2, 3])
            facts <- singleUnitFacts parsed 4
            assertEqual
                "only predicate and ordering columns are read"
                (Set.fromList [Ident "enabled", Ident "id"])
                $ Set.fromList [c | ReadOp r <- factOps facts, c <- readColumns r]
        , testCase "PostgreSQL public and bare relation names refer to one default permanent owner" $ do
            forM_ ["t", "public.t"] $ \created ->
                forM_ ["t", "public.t"] $ \written ->
                    forM_ ["t", "public.t"] $ \observed -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE " <> created <> "(k int, x int);"
                                    , "INSERT INTO " <> created <> " VALUES(1,2);"
                                    , "CREATE TABLE spare(k int);"
                                    , "UPDATE " <> written <> " SET x=42;"
                                    , "SELECT x FROM " <> observed <> ";"
                                    ]
                        (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                        assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                        assertEqual (show sql) [1, 2, 4, 5] (IntSet.toList deps)
        , testCase "PostgreSQL public owns bare sequence, enum and domain definitions" $ do
            forM_ ["q", "public.q"] $ \created ->
                forM_ ["q", "public.q"] $ \modified ->
                    forM_ ["q", "public.q"] $ \observed ->
                        forM_
                            [
                                [ "CREATE SEQUENCE " <> created <> ";"
                                , "SELECT pg_catalog.nextval('" <> modified <> "');"
                                , "SELECT pg_catalog.nextval('" <> observed <> "');"
                                ]
                            ,
                                [ "CREATE TYPE " <> created <> " AS ENUM ('a');"
                                , "ALTER TYPE " <> modified <> " RENAME VALUE 'a' TO 'b';"
                                , "SELECT 'b'::" <> observed <> ";"
                                ]
                            ,
                                [ "CREATE DOMAIN " <> created <> " AS INT;"
                                , "ALTER DOMAIN " <> modified <> " SET DEFAULT 42;"
                                , "CREATE TABLE t(x " <> observed <> ");"
                                , "INSERT INTO t DEFAULT VALUES;"
                                , "SELECT x FROM t;"
                                ]
                            ]
                            $ \script -> do
                                let root = length script + 1
                                (_, graph, deps, _) <-
                                    parseAndSlice PostgreSQL (BSC.unlines ("CREATE SEQUENCE spare;" : script)) root
                                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                                assertEqual (show script) [2 .. root] (IntSet.toList deps)
        , testCase "PostgreSQL pg_temp sequence literals select the temporary owner" $ do
            forM_ ["'q'", "'pg_temp.q'", "'pg_temp.q'::regclass"] $ \written ->
                forM_ ["'q'", "'pg_temp.q'", "'pg_temp.q'::regclass"] $ \observed -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE SEQUENCE q START 10;"
                                , "CREATE TEMP SEQUENCE q START 3;"
                                , "SELECT pg_catalog.nextval(" <> written <> ");"
                                , "SELECT pg_catalog.nextval(" <> observed <> ");"
                                ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual (show sql) [2, 3, 4] (IntSet.toList deps)
        , testCase "PostgreSQL pg_temp sequence literals follow the explicit path position" $ do
            forM_ [("public,pg_temp", 1), ("pg_temp,public", 2), ("public", 2)] $ \(path, owner) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SEQUENCE public.q START 10;"
                            , "CREATE TEMP SEQUENCE q START 3;"
                            , "SET search_path=" <> path <> ";"
                            , "SELECT pg_catalog.nextval('q');"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual (show sql) [owner, 3, 4] (IntSet.toList deps)
        , testCase "PostgreSQL pg_temp sequence literals see bare definitions on a temporary path" $ do
            forM_
                [
                    [ "CREATE SEQUENCE q START 3;"
                    , "SELECT pg_catalog.nextval('q');"
                    , "SELECT pg_catalog.nextval('pg_temp.q');"
                    ]
                , ["CREATE TABLE q(x INT);", "INSERT INTO q VALUES(3);", "SELECT x FROM pg_temp.q;"]
                ]
                $ \body -> do
                    let sql = BSC.unlines ("SET search_path=pg_temp,public;" : body)
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual (show sql) [1, 2, 3, 4] (IntSet.toList deps)
        , testCase "PostgreSQL public sequence and the temporary counter remain independent" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SEQUENCE q;"
                        , "CREATE TEMP SEQUENCE q;"
                        , "SELECT pg_catalog.nextval('q');"
                        , "SELECT pg_catalog.nextval('public.q');"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "only the permanent sequence" [1, 4] (IntSet.toList deps)
        , testCase "PostgreSQL public implicit sequence is not resolved by a suffix outside the path" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA s;"
                        , "CREATE TABLE t(id SERIAL);"
                        , "INSERT INTO t DEFAULT VALUES;"
                        , "CREATE SEQUENCE s.t_id_seq;"
                        , "SELECT pg_catalog.nextval('t_id_seq');"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            assertBool
                "do not guess an unrelated sequence"
                (graphHasGlobalBarrier graph && IntSet.member 3 deps)
        , testCase "PostgreSQL unresolved $user may need a schema created before or after SET" $ do
            let schema = "CREATE SCHEMA postgres;"
                path = "SET search_path=\"$user\",public;"
            forM_ [[schema, path], [path, schema]] $ \prefix -> do
                let sql =
                        BSC.unlines
                            ( prefix
                                ++ [ "CREATE DOMAIN q AS INT DEFAULT 7;"
                                   , "CREATE DOMAIN public.q AS INT DEFAULT 21;"
                                   , "CREATE TABLE public.t(x q);"
                                   , "INSERT INTO public.t DEFAULT VALUES;"
                                   , "SELECT x FROM public.t;"
                                   ]
                            )
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
                assertBool
                    "retain possible schema without a global fence"
                    (not (graphHasGlobalBarrier graph) && all (`IntSet.member` deps) [1, 2, 3])
        , testCase "PostgreSQL public bypasses temporary shadowing and an explicit path" $ do
            forM_
                [ ["CREATE TEMP TABLE t(k int);"]
                , ["CREATE SCHEMA s;", "SET search_path=s,public;", "CREATE TABLE t(k int);"]
                ]
                $ \shadow -> do
                    let script =
                            ["CREATE TABLE t(k int);", "INSERT INTO t VALUES(1);"]
                                ++ shadow
                                ++ ["INSERT INTO t VALUES(2);", "UPDATE public.t SET k=42;", "SELECT k FROM public.t;"]
                        root = length script
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines script) root
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertBool "permanent owner and update" (all (`IntSet.member` deps) [1, 2, root - 1])
                    assertBool "shadow row stays out" (IntSet.notMember (root - 2) deps)
        , testCase "PostgreSQL public does not absorb an unresolved user schema" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA postgres;"
                        , "SET search_path=\"$user\",public;"
                        , "CREATE TABLE t(k int);"
                        , "CREATE TABLE public.t(k int);"
                        , "INSERT INTO t VALUES(1);"
                        , "INSERT INTO public.t VALUES(2);"
                        , "UPDATE t SET k=42;"
                        , "SELECT k FROM public.t;"
                        ]
            (_, _, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "retain the explicit owner" (all (`IntSet.member` deps) [4, 6])
            assertBool "do not conflate the unknown user table" (all (`IntSet.notMember` deps) [3, 5, 7])
        , testCase "PostgreSQL owned defaults survive row replacement without retaining unrelated owners" $ do
            forM_
                [ "serial"
                , "smallserial"
                , "bigserial"
                , "serial2"
                , "serial4"
                , "serial8"
                , "int GENERATED BY DEFAULT AS IDENTITY"
                , "int GENERATED ALWAYS AS IDENTITY"
                , "int DEFAULT 7"
                ]
                $ \decl -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(k int, id " <> decl <> ");"
                                , "INSERT INTO t(k) VALUES (1);"
                                , "CREATE TABLE spare(id serial);"
                                , "UPDATE t SET id = DEFAULT;"
                                , "UPDATE t SET id = DEFAULT;"
                                , "SELECT id FROM t;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
                    assertBool (show decl) (not (graphHasGlobalBarrier graph))
                    assertEqual
                        (show decl)
                        (if decl == "int DEFAULT 7" then [1, 2, 5, 6] else [1, 2, 4, 5, 6])
                        (IntSet.toList deps)
        , testCase "PostgreSQL owned defaults follow column renames and outlive truncated rows" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(k int, id int NOT NULL);"
                        , "ALTER TABLE t ALTER COLUMN id ADD GENERATED BY DEFAULT AS IDENTITY;"
                        , "INSERT INTO t(k) VALUES (1);"
                        , "CREATE TABLE spare(id serial);"
                        , "UPDATE t SET id=DEFAULT;"
                        , "ALTER TABLE t RENAME COLUMN id TO renamed;"
                        , "TRUNCATE t;"
                        , "INSERT INTO t(k) VALUES (2);"
                        , "SELECT renamed FROM t;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 9
            assertBool "no ownership fence" (not (graphHasGlobalBarrier graph))
            assertEqual "keep allocations, not spare" [1, 2, 3, 5, 6, 7, 8, 9] (IntSet.toList deps)
        , testCase "PostgreSQL owned defaults observe physical update order only on the owner" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(k int, id serial, z int);"
                        , "INSERT INTO t(k) VALUES(1),(2);"
                        , "CREATE TABLE spare(id serial);"
                        , "UPDATE t SET z=1 WHERE k=1;"
                        , "UPDATE t SET z=2;"
                        , "UPDATE t SET id=DEFAULT;"
                        , "SELECT k,id FROM t ORDER BY k;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
            assertBool "only a table-local ordering constraint" (not (graphHasGlobalBarrier graph))
            assertEqual "prior version moves also affect order" [1, 2, 4, 5, 6, 7] (IntSet.toList deps)
        , testCase "PostgreSQL owned defaults observe INSERT SELECT source order through views" $ do
            forM_ ["serial", "int DEFAULT 7"] $ \decl -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE s(k int, z int);"
                            , "INSERT INTO s(k) VALUES (1),(2);"
                            , "UPDATE s SET z=1 WHERE k=1;"
                            , "CREATE VIEW v AS SELECT k FROM s;"
                            , "CREATE TABLE t(k int, id " <> decl <> ");"
                            , "INSERT INTO t(k) SELECT k FROM v;"
                            , "SELECT k,id FROM t ORDER BY k;"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
                assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                assertEqual (show decl) (decl == "serial") (IntSet.member 3 deps)
        , testCase "PostgreSQL copied owners release generated pg_class names" $ do
            let check decl release name = do
                    let prefix =
                            [ "CREATE TABLE t(k " <> decl <> ",v INT);"
                            , "INSERT INTO t(v) VALUES(7);"
                            , "CREATE TABLE snapshot AS SELECT v FROM t;"
                            ]
                        suffix =
                            [ "CREATE TABLE spare(v INT);"
                            , "CREATE TABLE " <> name <> "(x INT);"
                            , "SELECT v,x FROM snapshot," <> name <> ";"
                            ]
                        statements = prefix ++ release ++ suffix
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines statements) (length statements)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual
                        "keep the release but not the spare"
                        [n | n <- [1 .. length statements], n /= length prefix + length release + 1]
                        (IntSet.toList deps)
            forM_ ["serial", "int GENERATED ALWAYS AS IDENTITY"] $ \decl -> do
                check decl ["DROP TABLE t;"] "t_k_seq"
                check decl ["ALTER TABLE t DROP COLUMN k;"] "t_k_seq"
                check decl ["ALTER TABLE t RENAME TO z;", "DROP TABLE z;"] "t_k_seq"
            check "serial" ["ALTER TABLE t ALTER COLUMN k DROP DEFAULT;", "DROP TABLE t;"] "t_k_seq"
            check "int UNIQUE" ["DROP TABLE t;"] "t_k_key"
            check "int CONSTRAINT named_key UNIQUE" ["ALTER TABLE t DROP CONSTRAINT named_key;"] "named_key"
        , testCase "PostgreSQL generated releases do not guess disambiguated key names" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t_pkey(v int);"
                        , "CREATE TABLE t(k int PRIMARY KEY);"
                        , "ALTER TABLE t DROP CONSTRAINT t_pkey1;"
                        , "INSERT INTO t VALUES(1),(1);"
                        , "SELECT k FROM t;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            assertBool "the actual constraint name needs the original namespace" (graphHasGlobalBarrier graph)
            assertEqual "keep the original collision" [1 .. 5] (IntSet.toList deps)
        , testCase "PostgreSQL generated releases retain original name reservations on reuse" $ do
            let check decl name expected = do
                    let statements =
                            [ "CREATE VIEW " <> name <> " AS SELECT 11 AS v;"
                            , "CREATE TABLE t(k " <> decl <> ");"
                            , "DROP VIEW " <> name <> ";"
                            , "CREATE TABLE " <> name <> "(x int);"
                            , "SELECT k,x FROM t," <> name <> ";"
                            ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines statements) 5
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only a generated name can need the reservation" expected (IntSet.member 3 deps)
            check "serial" "t_k_seq" True
            check "int PRIMARY KEY" "t_pkey" True
            check "int CONSTRAINT named_key UNIQUE" "t_k_key" False
        , testCase "PostgreSQL generated release history is scoped to the owner and namespace" $ do
            let check decl target expected = do
                    let statements =
                            [ "CREATE SCHEMA s;"
                            , "CREATE TABLE t(k " <> decl <> ");"
                            , "CREATE TABLE snapshot AS SELECT k FROM t;"
                            , "DROP TABLE t;"
                            , "CREATE TABLE " <> target <> "(v INT);"
                            , "SELECT k,v FROM snapshot," <> target <> ";"
                            ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines statements) 6
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual "only a possible collision" expected (IntSet.member 4 deps)
            check "int PRIMARY KEY" "t_pkey" True
            check "int PRIMARY KEY" "s.t_pkey" False
            check "serial" "s.t_k_seq" False
            check "int CONSTRAINT named_key UNIQUE" "other" False
            check "int" "t_k_seq" False
        , testCase "PostgreSQL generated release chains retain earlier possible collisions" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(k serial);"
                        , "CREATE TABLE u(k int UNIQUE);"
                        , "CREATE TABLE snapshot AS SELECT t.k FROM t,u;"
                        , "DROP TABLE t;"
                        , "DROP TABLE u;"
                        , "CREATE SEQUENCE t_k_seq START 11;"
                        , "SELECT k,pg_catalog.nextval('t_k_seq') FROM snapshot;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual "the last release carries its predecessor" [1 .. 7] (IntSet.toList deps)
        , testCase "PostgreSQL copied owners can release an index to another named key" $ do
            let check define = do
                    let statements =
                            [ "CREATE TABLE t(k int CONSTRAINT used_name UNIQUE);"
                            , "CREATE TABLE snapshot AS SELECT k FROM t;"
                            , "DROP TABLE t;"
                            ]
                                ++ define
                                ++ ["SELECT snapshot.k,u.k FROM snapshot,u;"]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines statements) (length statements)
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertBool "release the old backing index" (IntSet.member 3 deps)
            check ["CREATE TABLE u(k int CONSTRAINT used_name PRIMARY KEY);"]
            check ["CREATE TABLE u(k int);", "ALTER TABLE u ADD CONSTRAINT used_name UNIQUE(k);"]
        , testCase "PostgreSQL owned defaults never depend on guessed sequence names" $ do
            forM_ ["SELECT pg_catalog.currval('t_id_seq');", "SELECT last_value FROM t_id_seq;"] $ \consumer -> do
                let sql = BSC.unlines ["CREATE TABLE t(id serial);", "INSERT INTO t DEFAULT VALUES;", consumer]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 3
                assertBool "an unresolved physical name may observe the allocation" (graphHasGlobalBarrier graph)
                assertEqual "retain the owner and allocation" [1, 2, 3] (IntSet.toList deps)
            let sql =
                    BSC.unlines ["CREATE TABLE t(id serial);", "CREATE SEQUENCE s;", "SELECT pg_catalog.nextval('s');"]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 3
            assertBool "known standalone sequence remains precise" (not (graphHasGlobalBarrier graph))
            assertEqual "unrelated owner not read" [2, 3] (IntSet.toList deps)
        , testCase "PostgreSQL owned defaults retain nontransactional allocations across rollback" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id serial);"
                        , "BEGIN;"
                        , "SAVEPOINT s;"
                        , "INSERT INTO t DEFAULT VALUES;"
                        , "ROLLBACK TO s;"
                        , "COMMIT;"
                        , "INSERT INTO t DEFAULT VALUES;"
                        , "SELECT id FROM t;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            assertBool "no ownership fence" (not (graphHasGlobalBarrier graph))
            assertBool "keep allocation and rollback" (all (`IntSet.member` deps) [4, 5])
        , testCase "PostgreSQL RESTART IDENTITY retains identity creation, generation, and restart" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id int GENERATED ALWAYS AS IDENTITY);"
                        , "INSERT INTO t DEFAULT VALUES;"
                        , "TRUNCATE t RESTART IDENTITY;"
                        , "SELECT pg_catalog.nextval('t_id_seq');"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            facts <- singleUnitFacts parsed 3
            assertEqual
                "one explicit reason for the unmodeled sequence ownership"
                [(GlobalScope, UnmodeledSequenceOwnershipBarrier)]
                [(barrierScope b, barrierReason b) | b <- factBarriers facts]
            assertBool
                "a sequence-only consumer keeps the restart"
                (graphHasGlobalBarrier graph && all (`IntSet.member` deps) [1, 2, 3])
        , testCase "PostgreSQL multi-target CASCADE retains writes and fences RESTART IDENTITY once" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE p(id int PRIMARY KEY);"
                        , "CREATE TABLE c(id int GENERATED ALWAYS AS IDENTITY, p int REFERENCES p(id));"
                        , "CREATE TABLE unrelated(id int);"
                        , "TRUNCATE p, unrelated RESTART IDENTITY CASCADE;"
                        , "SELECT pg_catalog.nextval('c_id_seq');"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            facts <- singleUnitFacts parsed 4
            assertEqual
                "both row effects are still modeled"
                [TruncateWrite TruncateCascade RestartIdentity, TruncateWrite TruncateCascade RestartIdentity]
                [dataWriteKind w | WriteDataOp w <- factOps facts]
            assertEqual
                "one fence for the command, not one per target"
                [UnmodeledSequenceOwnershipBarrier]
                (map barrierReason (factBarriers facts))
            assertEqual "truncate plus the unresolved physical sequence access" 2 (graphBarrierActions graph)
            assertBool "retains parent, child, and truncate" (all (`IntSet.member` deps) [1, 2, 4])
        , testCase "PostgreSQL rollback of RESTART IDENTITY survives sequence-only slicing" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id int GENERATED ALWAYS AS IDENTITY);"
                        , "INSERT INTO t DEFAULT VALUES;"
                        , "BEGIN;"
                        , "TRUNCATE t RESTART IDENTITY;"
                        , "ROLLBACK;"
                        , "SELECT pg_catalog.nextval('t_id_seq');"
                        ]
            (_, _, deps, _) <- parseAndSlice PostgreSQL sql 6
            assertBool
                "retain all transaction and sequence-affecting statements"
                (all (`IntSet.member` deps) [1 .. 5])
        , testCase "PostgreSQL explicit and default CONTINUE IDENTITY do not fence sequence consumers" $
            forM_ ["", " CONTINUE IDENTITY"] $ \clause -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(id int);"
                            , "CREATE SEQUENCE s;"
                            , "SELECT pg_catalog.nextval('s');"
                            , "TRUNCATE t" <> clause <> ";"
                            , "SELECT pg_catalog.nextval('s');"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                assertBool "leaves the prior sequence value dependency intact" (IntSet.member 3 deps)
                assertBool
                    "does not keep an unrelated truncate or add a global fence"
                    (not (IntSet.member 4 deps || graphHasGlobalBarrier graph))
        , testCase "PostgreSQL materialized view refresh reads the bound source after path changes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int);"
                        , "CREATE TABLE b.t(x int);"
                        , "INSERT INTO a.t VALUES(1);"
                        , "INSERT INTO b.t VALUES(9);"
                        , "SET search_path=a,b;"
                        , "CREATE MATERIALIZED VIEW a.mv AS SELECT x FROM t;"
                        , "UPDATE a.t SET x=2;"
                        , "SET search_path=b,a;"
                        , "REFRESH MATERIALIZED VIEW a.mv;"
                        , "SELECT x FROM a.mv;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 12
            let refreshDeps = Map.findWithDefault Set.empty (StatementId 11) (graphEdges graph)
            assertBool "refresh does not need a global fence" (not (graphHasGlobalBarrier graph))
            assertBool "refresh depends directly on the source update" (Set.member (StatementId 9) refreshDeps)
            assertBool "the same-named table's insert stays out" (not (IntSet.member 6 deps))
        , testCase "PostgreSQL materialized view refresh follows source table and column renames" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int);"
                        , "CREATE TABLE b.t(x int);"
                        , "INSERT INTO a.t VALUES(1);"
                        , "INSERT INTO b.t VALUES(9);"
                        , "SET search_path=a,b;"
                        , "CREATE MATERIALIZED VIEW a.mv AS SELECT x FROM t WITH NO DATA;"
                        , "SET search_path=b,a;"
                        , "ALTER TABLE a.t RENAME TO renamed;"
                        , "ALTER TABLE a.renamed RENAME COLUMN x TO renamed_x;"
                        , "UPDATE a.renamed SET renamed_x=2;"
                        , "REFRESH MATERIALIZED VIEW a.mv;"
                        , "SELECT x FROM a.mv;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 14
            let refreshDeps = Map.findWithDefault Set.empty (StatementId 13) (graphEdges graph)
            assertBool "renamed source still needs no global fence" (not (graphHasGlobalBarrier graph))
            assertBool
                "refresh depends on the renamed column's update"
                (Set.member (StatementId 12) refreshDeps)
            assertBool "the decoy stays out" (not (IntSet.member 6 deps))
        , testCase "PostgreSQL materialized view refresh WITH NO DATA reads bound schema only" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int);"
                        , "CREATE TABLE b.t(x int);"
                        , "SET search_path=a,b;"
                        , "CREATE MATERIALIZED VIEW a.mv AS SELECT x FROM t WITH NO DATA;"
                        , "INSERT INTO a.t VALUES(1);"
                        , "INSERT INTO b.t VALUES(9);"
                        , "UPDATE a.t SET x=2;"
                        , "SET search_path=b,a;"
                        , "REFRESH MATERIALIZED VIEW a.mv WITH NO DATA;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 11
            let refreshDeps = Map.findWithDefault Set.empty (StatementId 11) (graphEdges graph)
            assertBool "refresh still needs the original source schema" (Set.member (StatementId 3) refreshDeps)
            assertBool "refresh does not read from the decoy schema or either table's data" $
                IntSet.null (IntSet.intersection deps (IntSet.fromList [4, 7, 8, 9]))
        , testCase "PostgreSQL WITH NO DATA binds transitive view schema without scanning" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(x int);"
                        , "INSERT INTO t VALUES(7);"
                        , "CREATE VIEW v AS SELECT x FROM t;"
                        , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM v WITH NO DATA;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertBool "source schemas are kept" (all (`IntSet.member` deps) [1, 3])
            assertBool "earlier rows are unused" (not (IntSet.member 2 deps))
            assertEqual "schema binding does not fence" 0 (graphBarrierStatements graph)
        , testCase "PostgreSQL WITH NO DATA keeps the bound sequence, not its last value" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SEQUENCE s;"
                        , "SELECT pg_catalog.nextval('s');"
                        , "CREATE MATERIALIZED VIEW mv AS SELECT pg_catalog.nextval('s') AS x WITH NO DATA;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 3
            assertEqual "binding the sequence does not fence" 0 (graphBarrierStatements graph)
            assertBool
                "keep the sequence definition but not the earlier nextval"
                (IntSet.member 1 deps && not (IntSet.member 2 deps))
        , testCase "PostgreSQL only a data refresh fences deferred sequence calls" $
            forM_ [("WITH DATA", True), ("WITH NO DATA", False)] $ \(clause, evaluatesSequence) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE SEQUENCE s;"
                            , "CREATE MATERIALIZED VIEW mv AS SELECT pg_catalog.nextval('s') AS x WITH NO DATA;"
                            , "REFRESH MATERIALIZED VIEW mv " <> clause <> ";"
                            , "SELECT pg_catalog.nextval('s');"
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
                assertEqual "only data refresh needs a fence" evaluatesSequence (graphHasGlobalBarrier graph)
                assertEqual
                    "nextval keeps only the refresh that advances the sequence"
                    evaluatesSequence
                    (IntSet.member 3 deps)
        , testCase "PostgreSQL unpopulated views fence scans, including live views and cardinality reads" $
            forM_ ["SELECT x FROM mv;", "SELECT count(*) FROM live;", "SELECT EXISTS (SELECT 1 FROM live);"] $ \query -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(x int);"
                            , "INSERT INTO t VALUES(7);"
                            , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM t WITH NO DATA;"
                            , "CREATE VIEW live AS SELECT x FROM mv;"
                            , query
                            ]
                (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                assertEqual "only the failing scan is fenced" 1 (graphBarrierStatements graph)
                assertBool
                    "scan keeps the definition, not its unused rows"
                    (IntSet.member 3 deps && not (IntSet.member 2 deps))
                assertBool "not a global fence" (not (graphHasGlobalBarrier graph))
        , testCase "PostgreSQL REFRESH WITH DATA repopulates even when the result has zero rows" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(x int);"
                        , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM t;"
                        , "CREATE VIEW live AS SELECT x FROM mv;"
                        , "REFRESH MATERIALIZED VIEW mv WITH NO DATA;"
                        , "REFRESH MATERIALIZED VIEW mv WITH DATA;"
                        , "SELECT count(*) FROM live;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
            assertEqual "a populated empty view is scannable" 0 (graphBarrierStatements graph)
            assertBool "count retains the populated refresh" (IntSet.member 5 deps)
            assertBool "replacement does not need the prior unpopulated state" (not (IntSet.member 4 deps))
        , testCase "PostgreSQL REFRESH WITH NO DATA makes the view unscannable until rollback or refresh" $ do
            let statements =
                    [ "CREATE TABLE t(x int);"
                    , "INSERT INTO t VALUES(7);"
                    , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM t;"
                    , "BEGIN;"
                    , "REFRESH MATERIALIZED VIEW mv WITH NO DATA;"
                    ]
            (_, failed, failedDeps, _) <-
                parseAndSlice PostgreSQL (BSC.unlines (statements ++ ["SELECT x FROM mv;"])) 6
            assertEqual "scan after the NO DATA refresh fences" 1 (graphBarrierStatements failed)
            assertBool "failed scan needs the population change" (IntSet.member 5 failedDeps)
            (_, restored, deps, _) <-
                parseAndSlice PostgreSQL (BSC.unlines (statements ++ ["ROLLBACK;", "SELECT x FROM mv;"])) 7
            assertEqual "the rollback restores the populated view" 0 (graphBarrierStatements restored)
            assertBool
                "the scan depends on rollback and the original rows"
                (all (`IntSet.member` deps) [2, 3, 6])
        , testCase "PostgreSQL CONCURRENTLY cannot turn an unpopulated view into a populated one" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE MATERIALIZED VIEW mv AS SELECT 1 AS x WITH NO DATA;"
                        , "CREATE UNIQUE INDEX mv_unique ON mv(x);"
                        , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                        , "SELECT x FROM mv;"
                        ]
            (_, graph, _, _) <- parseAndSlice PostgreSQL sql 4
            assertEqual
                "both the invalid refresh and the still-unpopulated scan fence"
                2
                (graphBarrierStatements graph)
        , testCase "PostgreSQL CONCURRENTLY retains the refresh that first populated the view" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE MATERIALIZED VIEW mv AS SELECT 1 AS x WITH NO DATA;"
                        , "CREATE UNIQUE INDEX mv_unique ON mv(x);"
                        , "REFRESH MATERIALIZED VIEW mv;"
                        , "REFRESH MATERIALIZED VIEW CONCURRENTLY mv;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertEqual
                "a concurrent refresh of a populated view does not fence"
                0
                (graphBarrierStatements graph)
            assertBool "cannot drop the initial nonconcurrent refresh" (IntSet.member 3 deps)
        , testCase "PostgreSQL refresh against an unpopulated source does not populate the target" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE MATERIALIZED VIEW src AS SELECT 1 AS x WITH NO DATA;"
                        , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM src WITH NO DATA;"
                        , "REFRESH MATERIALIZED VIEW mv;"
                        , "SELECT x FROM mv;"
                        ]
            (_, graph, _, _) <- parseAndSlice PostgreSQL sql 4
            assertEqual
                "the refresh and scan both fail, but the schema-only create does not"
                2
                (graphBarrierStatements graph)
        , testCase "PostgreSQL reads of populated snapshots do not traverse an unpopulated source" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE MATERIALIZED VIEW src AS SELECT 1 AS x;"
                        , "CREATE MATERIALIZED VIEW mv AS SELECT x FROM src;"
                        , "REFRESH MATERIALIZED VIEW src WITH NO DATA;"
                        , "SELECT x FROM mv;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 4
            assertEqual "both materialized views were scannable when read" 0 (graphBarrierStatements graph)
            assertBool "no dependency through the saved snapshot" (not (IntSet.member 3 deps))
        , testCase "PostgreSQL view projection stays bound after search_path changes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int);"
                        , "CREATE TABLE b.t(x int);"
                        , "INSERT INTO a.t VALUES(1);"
                        , "INSERT INTO b.t VALUES(9);"
                        , "SET search_path=a,b;"
                        , "CREATE VIEW a.v AS SELECT x FROM t;"
                        , "UPDATE a.t SET x=2;"
                        , "SET search_path=b,a;"
                        , "SELECT x FROM a.v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 11
            assertBool "bound view does not need a global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "the bound source update stays" (IntSet.member 9 deps)
            assertBool "the same-named decoy insert stays out" (not (IntSet.member 6 deps))
        , testCase "PostgreSQL view condition columns also stay bound to the declaration source" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int, visible int, spare int);"
                        , "CREATE TABLE b.t(x int, visible int, spare int);"
                        , "INSERT INTO a.t VALUES(1,0,0);"
                        , "INSERT INTO b.t VALUES(9,1,0);"
                        , "SET search_path=a,b;"
                        , "CREATE VIEW a.v AS SELECT x FROM t WHERE visible=1;"
                        , "SET search_path=b,a;"
                        , "UPDATE a.t SET x=2;"
                        , "UPDATE a.t SET visible=1;"
                        , "UPDATE a.t SET spare=10;"
                        , "SELECT x FROM a.v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 13
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool
                "both projection and condition updates stay"
                (IntSet.fromList [10, 11] `IntSet.isSubsetOf` deps)
            assertBool
                "neither irrelevant data write stays"
                (IntSet.null (IntSet.intersection deps (IntSet.fromList [6, 12])))
        , testCase "PostgreSQL nested view follows bound table and column renames" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.t(x int);"
                        , "CREATE TABLE b.t(x int);"
                        , "INSERT INTO a.t VALUES(1);"
                        , "INSERT INTO b.t VALUES(9);"
                        , "SET search_path=a,b;"
                        , "CREATE VIEW a.v AS SELECT x FROM t;"
                        , "CREATE VIEW a.outer_v AS SELECT x FROM v;"
                        , "SET search_path=b,a;"
                        , "ALTER TABLE a.t RENAME TO renamed;"
                        , "ALTER TABLE a.renamed RENAME COLUMN x TO renamed_x;"
                        , "UPDATE a.renamed SET renamed_x=2;"
                        , "SELECT x FROM a.outer_v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 14
            assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "nested view retains the renamed source's update" (IntSet.member 13 deps)
            assertBool "same-named decoy still stays out" (not (IntSet.member 6 deps))
        , testCase "PostgreSQL wildcard view does not bind to a newly shadowing table" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE b.t(x int);"
                        , "INSERT INTO b.t VALUES(1);"
                        , "SET search_path=a,b;"
                        , "CREATE VIEW b.v AS SELECT * FROM t;"
                        , "CREATE TABLE a.t(x int);"
                        , "INSERT INTO a.t VALUES(9);"
                        , "UPDATE b.t SET x=2;"
                        , "SELECT x FROM b.v;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 10
            assertBool "wildcard dependency is known" (not (graphHasGlobalBarrier graph))
            assertBool "the original source update stays" (IntSet.member 9 deps)
            assertBool
                "new shadowing table and data stay out"
                (IntSet.null (IntSet.intersection deps (IntSet.fromList [7, 8])))
        , testCase "PostgreSQL foreign-key cascade follows the parent bound before search_path changes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.p(k int PRIMARY KEY);"
                        , "CREATE TABLE b.p(k int PRIMARY KEY);"
                        , "SET search_path=a,b;"
                        , "CREATE TABLE a.c(v int REFERENCES p(k) ON UPDATE CASCADE);"
                        , "INSERT INTO a.p VALUES(1);"
                        , "INSERT INTO b.p VALUES(1);"
                        , "INSERT INTO a.c VALUES(1);"
                        , "SET search_path=b,a;"
                        , "UPDATE b.p SET k=9;"
                        , "UPDATE a.p SET k=2;"
                        , "SELECT v FROM a.c;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 13
            let cascades = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "updating the bound parent changes the child" (IntSet.member 12 deps)
            assertBool "same-named table update is independent" (not (IntSet.member 11 deps))
            assertBool "no cascade from the decoy" (Map.notMember (StatementId 11) cascades)
            assertEqual
                "dump-facts includes the bound child's cascade"
                [("a.c", UpdateWrite UpdateFilteredRows)]
                [ (nameText (nameRefName (dataWriteTarget w)), dataWriteKind w)
                | w <- Map.findWithDefault [] (StatementId 12) cascades
                ]
        , testCase "PostgreSQL ALTER-added foreign key follows relation and column renames" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA a;"
                        , "CREATE SCHEMA b;"
                        , "CREATE TABLE a.p(k int PRIMARY KEY);"
                        , "CREATE TABLE b.p(k int PRIMARY KEY);"
                        , "CREATE TABLE a.c(v int);"
                        , "SET search_path=a,b;"
                        , "ALTER TABLE a.c ADD CONSTRAINT link FOREIGN KEY(v) REFERENCES p(k) ON UPDATE CASCADE;"
                        , "INSERT INTO a.p VALUES(1);"
                        , "SET search_path=b,a;"
                        , "ALTER TABLE a.p RENAME TO renamed;"
                        , "ALTER TABLE a.renamed RENAME COLUMN k TO new_k;"
                        , "INSERT INTO a.c VALUES(1);"
                        , "UPDATE a.renamed SET new_k=2;"
                        , "SELECT v FROM a.c;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 14
            let cascades = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
                childCheck = Map.findWithDefault Set.empty (StatementId 12) (graphEdges graph)
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "child INSERT checks the bound parent's rows" (Set.member (StatementId 8) childCheck)
            assertBool "renamed parent column triggers cascade" (IntSet.member 13 deps)
            assertEqual "one bound child cascade" [UpdateWrite UpdateFilteredRows] $
                map dataWriteKind (Map.findWithDefault [] (StatementId 13) cascades)
        , testCase "PostgreSQL unresolved foreign-key parent never rebinds to a later table" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE SCHEMA off_path;"
                        , "CREATE TABLE off_path.missing(k int PRIMARY KEY);"
                        , "CREATE TABLE c(v int REFERENCES missing(k) ON UPDATE CASCADE);"
                        , "CREATE TABLE missing(k int PRIMARY KEY);"
                        , "UPDATE off_path.missing SET k=9;"
                        , "UPDATE missing SET k=2;"
                        , "SELECT v FROM c;"
                        ]
            (parsed, graph, _, _) <- parseAndSlice PostgreSQL sql 7
            assertBool "unbound parent is fenced" (graphHasGlobalBarrier graph)
            assertEqual "neither the off-path table nor the later relation binds" Map.empty $
                cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)
        , testCase "multiple LIKE clauses snapshot columns and keep schema-only inputs" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE a(x int);"
                        , "CREATE TABLE b(y int);"
                        , "INSERT INTO b VALUES (88);"
                        , "CREATE TABLE c(LIKE a, z int, LIKE b);"
                        , "ALTER TABLE b RENAME COLUMN y TO renamed;"
                        , "INSERT INTO c(x,z,y) VALUES(1,0,2);"
                        , "UPDATE c SET y=3;"
                        , "SELECT x,y FROM c;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 8
            facts <- singleUnitFacts parsed 4
            case [t | DefineTableOp t <- factOps facts] of
                [table] -> assertEqual "both schema reads" [ReadSchema, ReadSchema] (map readMode (tableLikeReads table))
                _ -> assertFailure "expected one table definition"
            let createDeps = Map.findWithDefault Set.empty (StatementId 4) (graphEdges graph)
            assertBool
                "both source definitions are needed"
                (Set.fromList [StatementId 1, StatementId 2] `Set.isSubsetOf` createDeps)
            assertBool "source data is not copied" (not (IntSet.member 3 deps))
            assertBool "source rename after LIKE is independent" (not (IntSet.member 5 deps))
            assertBool "a copied column participates in unqualified UPDATE" (IntSet.member 7 deps)
            assertBool "plain LIKE needs no global fence" (not (graphHasGlobalBarrier graph))
        , testCase "LIKE retains writes to inherited columns through chained copies" $ do
            forM_ [[], ["CREATE TABLE chained(LIKE dst);"]] \chain -> do
                let target = if null chain then "dst" else "chained"
                    setup =
                        [ "CREATE TABLE parent(x int);"
                        , "CREATE TABLE src(y int) INHERITS(parent);"
                        , "CREATE TABLE dst(LIKE src);"
                        ]
                    writes =
                        [ "INSERT INTO " <> target <> "(x,y) VALUES(1,2);"
                        , "UPDATE " <> target <> " SET x=3;"
                        , "SELECT x FROM " <> target <> ";"
                        ]
                    statements = setup ++ chain ++ writes
                    root = length statements
                (_, graph, deps, _) <- parseAndSlice PostgreSQL (BSC.unlines statements) root
                assertBool "UPDATE of inherited x stays in the slice" (IntSet.member (root - 1) deps)
                assertBool "incomplete source metadata triggers a fence" (graphHasGlobalBarrier graph)
        , testCase "LIKE retains copied column type dependencies after source drop" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TYPE mood AS ENUM ('old');"
                        , "CREATE TABLE src(v mood);"
                        , "CREATE TABLE dst(LIKE src);"
                        , "DROP TABLE src;"
                        , "ALTER TYPE mood ADD VALUE 'new';"
                        , "INSERT INTO dst VALUES ('new');"
                        , "SELECT v FROM dst;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 7
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertBool "retains the copied type's later alteration" (IntSet.member 5 deps)
            assertBool "source drop is not a dependency" (not (IntSet.member 4 deps))
        , testCase "LIKE copied defaults fence writes, but a later exclusion cancels the copy" $ do
            forM_
                [ ("INCLUDING DEFAULTS", True)
                , ("INCLUDING ALL EXCLUDING ALL", False)
                , ("INCLUDING DEFAULTS EXCLUDING DEFAULTS", False)
                , ("EXCLUDING DEFAULTS INCLUDING DEFAULTS", True)
                ]
                \(options, fenced) -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE src(k int DEFAULT 1);"
                                , "CREATE TABLE dst(LIKE src " <> options <> ");"
                                , "CREATE TABLE later_noise(v int);"
                                , "INSERT INTO dst DEFAULT VALUES;"
                                , "SELECT k FROM dst;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                    assertEqual "only copied unsupported options fence" fenced (graphHasGlobalBarrier graph)
                    assertEqual "a fence is also present at the write, not just the DDL" fenced (IntSet.member 3 deps)
        , testCase "PostgreSQL object alias casts read names unless a sequence call already binds them" $ do
            forM_
                [ ("CREATE TABLE t(a INT);", "SELECT 't'::regclass;")
                , ("CREATE TABLE t(a INT);", "CREATE VIEW v AS SELECT CAST('t' AS pg_catalog.regclass) AS id;")
                , ("CREATE TABLE t(a INT);", "EXPLAIN SELECT 't'::regclass;")
                , ("CREATE SCHEMA s;", "SELECT 's'::regnamespace;")
                , ("CREATE TYPE mood AS ENUM ('ok');", "SELECT 'mood'::regtype;")
                ]
                \(setup, query) -> do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (setup <> query) 2
                    assertBool (BSC.unpack query) (graphHasGlobalBarrier graph && IntSet.member 1 deps)
            let prefix = "CREATE TABLE t(a INT); CREATE SEQUENCE seq; "
            forM_
                [ ("SELECT pg_catalog.nextval('seq'::regclass);", False)
                , ("SELECT pg_catalog.setval('seq'::regclass,42);", False)
                , ("SELECT pg_catalog.setval('seq'::regclass,'t'::regclass::oid::bigint);", True)
                ]
                \(query, readsTable) -> do
                    (_, graph, deps, _) <- parseAndSlice PostgreSQL (prefix <> query) 3
                    assertBool "retains sequence" (IntSet.member 2 deps)
                    assertEqual "only the additional lookup fences" readsTable (graphHasGlobalBarrier graph)
                    assertEqual "retains only a referenced table" readsTable (IntSet.member 1 deps)
        , testCase "pg_catalog.nextval is non-transactional across ROLLBACK without GlobalScope" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z INT);"
                        , "CREATE SEQUENCE seq_pg;"
                        , "BEGIN;"
                        , "SELECT pg_catalog.nextval('seq_pg');"
                        , "ROLLBACK;"
                        , "SELECT pg_catalog.nextval('seq_pg');"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
            assertBool "no GlobalScope fence" (not (graphHasGlobalBarrier graph))
            assertBool "retains CREATE SEQUENCE" (IntSet.member 2 deps)
            assertBool "retains rolled-back nextval" (IntSet.member 4 deps)
            assertBool "excludes noise" (not (IntSet.member 1 deps))
        , testCase "pg_temp persists across SET search_path changes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TEMP TABLE t_pg (a INT);"
                        , "INSERT INTO t_pg VALUES (42);"
                        , "CREATE SCHEMA s2;"
                        , "SET search_path TO s2;"
                        , "SELECT a FROM t_pg;"
                        ]
            (_, _, deps, _) <- parseAndSlice PostgreSQL sql 5
            assertBool "retains CREATE TEMP TABLE t_pg across search_path change" (IntSet.member 1 deps)
            assertBool "retains INSERT INTO t_pg across search_path change" (IntSet.member 2 deps)
        , testCase "ALTER TABLE RLS and SET UNLOGGED scope barriers to target relation" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z INT);"
                        , "CREATE TABLE t_rls (a INT);"
                        , "ALTER TABLE t_rls NO FORCE ROW LEVEL SECURITY;"
                        , "ALTER TABLE t_rls SET UNLOGGED;"
                        , "SELECT a FROM t_rls;"
                        ]
            (_, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            assertBool "no GlobalScope fence on table-scoped ALTER" (not (graphHasGlobalBarrier graph))
            assertBool "retains t_rls" (IntSet.member 2 deps)
            assertBool "retains RLS" (IntSet.member 3 deps)
            assertBool "retains SET UNLOGGED" (IntSet.member 4 deps)
            assertBool "excludes noise" (not (IntSet.member 1 deps))
        ]

-- ---------------------------------------------------------------------------
-- 4. MySQL 8.4 vs live mysqld semantic alignment
-- ---------------------------------------------------------------------------

mysqlFamilyTemporaryRollbackTests :: TestTree
mysqlFamilyTemporaryRollbackTests =
    testGroup
        "MySQL-family temporary InnoDB rollback"
        [ testGroup
            (show dialect)
            [ testCase "restore prior rows while preserving the temporary definition" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TEMPORARY TABLE t(a int) ENGINE=innodb;"
                            , "INSERT INTO t VALUES (4);"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES (9);"
                            , "UPDATE t SET a=7;"
                            , "ROLLBACK;"
                            , "SELECT a FROM t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 7
                assertBool "definition, committed rows and rollback remain" (all (`IntSet.member` deps) [1, 2, 6])
                assertBool "rolled-back inserts and updates are gone" (not (any (`IntSet.member` deps) [4, 5]))
                assertEqual "known semantics need no fence" 0 (graphBarrierActions graph)
            , testCase "a temporary table created in the transaction survives empty" $ do
                let sql =
                        BSC.unlines
                            [ "START TRANSACTION;"
                            , "CREATE TEMPORARY TABLE t(a int) ENGINE=InnoDB;"
                            , "INSERT INTO t VALUES (9);"
                            , "ROLLBACK;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 5
                assertBool "preserve transaction boundaries and creation" (all (`IntSet.member` deps) [1, 2, 4])
                assertBool "do not retain the undone insert" (not (IntSet.member 3 deps))
            , testCase "keep rollback for temporary CTAS rows even without a later INSERT" $ do
                let sql =
                        BSC.unlines
                            [ "START TRANSACTION;"
                            , "CREATE TEMPORARY TABLE t ENGINE=InnoDB AS SELECT 1 AS a;"
                            , "ROLLBACK;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 4
                assertBool "CTAS row undo needs the begin and rollback" (all (`IntSet.member` deps) [1 .. 3])
            , testCase "a later rollback cannot replace the rollback of the initial CTAS rows" $ do
                let sql =
                        BSC.unlines
                            [ "START TRANSACTION;"
                            , "CREATE TEMPORARY TABLE t ENGINE=InnoDB AS SELECT 1 AS a;"
                            , "ROLLBACK;"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES(9);"
                            , "ROLLBACK;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 7
                assertBool "both rollback boundaries stay" (all (`IntSet.member` deps) [1, 3, 4, 6])
                assertBool "the second transaction's INSERT is gone" (not (IntSet.member 5 deps))
            , testCase "savepoint restores prior writes without undoing the table definition" $ do
                let sql =
                        BSC.unlines
                            [ "START TRANSACTION;"
                            , "CREATE TEMPORARY TABLE t(a int) ENGINE=InnoDB;"
                            , "INSERT INTO t VALUES(4);"
                            , "SAVEPOINT s;"
                            , "INSERT INTO t VALUES(9);"
                            , "ROLLBACK TO SAVEPOINT s;"
                            , "SELECT a FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 7
                assertBool
                    "preserve the earlier insert, savepoint and rollback"
                    (all (`IntSet.member` deps) [2, 3, 4, 6])
                assertBool "undo only the insert after the savepoint" (not (IntSet.member 5 deps))
            , testCase "a replacement temporary table does not regain the dropped table's rows" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TEMPORARY TABLE t(a int) ENGINE=InnoDB;"
                            , "INSERT INTO t VALUES(4);"
                            , "START TRANSACTION;"
                            , "DROP TEMPORARY TABLE t;"
                            , "CREATE TEMPORARY TABLE t(a int) ENGINE=InnoDB;"
                            , "INSERT INTO t VALUES(9);"
                            , "ROLLBACK;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 8
                assertBool "the new definition and rollback stay" (all (`IntSet.member` deps) [5, 7])
                assertBool "neither the old nor the new writes survive" (not (any (`IntSet.member` deps) [2, 6]))
            , testCase "temporary MEMORY keeps its rows on rollback" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TEMPORARY TABLE t(a int) ENGINE=MEMORY;"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES(9);"
                            , "ROLLBACK;"
                            , "SELECT a FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 5
                assertBool "keep the nontransactional INSERT" (IntSet.member 3 deps)
                assertBool "no rollback needed for this table" (not (IntSet.member 4 deps))
            ]
        | dialect <- [MySQL, MariaDB]
        ]

mysqlFamilyEngineRollbackTests :: TestTree
mysqlFamilyEngineRollbackTests =
    testGroup
        "MySQL-family permanent engine rollback"
        [ testGroup
            (show dialect)
            [ testCase "MyISAM and MEMORY writes survive full rollback without a fence" $
                forM_ ["MyISAM", "mEmOrY"] $ \engine -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE t(a int) ENGINE=" <> engine <> ";"
                                , "START TRANSACTION;"
                                , "INSERT INTO t VALUES (7);"
                                , "ROLLBACK;"
                                , "SELECT a FROM t;"
                                ]
                    (_, graph, deps, _) <- parseAndSlice dialect sql 5
                    assertEqual "known engine needs no fence" 0 (graphBarrierActions graph)
                    assertBool "retain the surviving row write" (IntSet.member 3 deps)
                    assertBool "the read does not need rollback" (not (IntSet.member 4 deps))
            , testCase "one rollback undoes InnoDB rows but retains MyISAM rows" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE a(x int) ENGINE=MyISAM;"
                            , "CREATE TABLE b(x int) ENGINE=InnoDB;"
                            , "START TRANSACTION;"
                            , "INSERT INTO a VALUES (7);"
                            , "INSERT INTO b VALUES (9);"
                            , "ROLLBACK;"
                            , "SELECT (SELECT count(*) FROM a) * 10 + (SELECT count(*) FROM b);"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 7
                assertBool
                    "preserve the nontransactional write and the rollback"
                    (all (`IntSet.member` deps) [4, 6])
                assertBool "exclude the transactional write" (not (IntSet.member 5 deps))
            , testCase "MyISAM rows written after a savepoint survive rollback to it" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(a int) ENGINE=MyISAM;"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES(1);"
                            , "SAVEPOINT s;"
                            , "INSERT INTO t VALUES(2);"
                            , "ROLLBACK TO SAVEPOINT s;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, _, deps, _) <- parseAndSlice dialect sql 7
                assertBool "both writes required" (all (`IntSet.member` deps) [3, 5])
                assertBool "savepoint rollback does not affect these rows" (not (IntSet.member 6 deps))
            , testCase "unmodeled explicit engine is fenced, omitted engine is not assigned a name" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE plain(a int);"
                            , "CREATE TABLE t(a int NOT NULL) ENGINE=CSV;"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES (7);"
                            , "ROLLBACK;"
                            , "SELECT a FROM t;"
                            ]
                (parsed, _, deps, _) <- parseAndSlice dialect sql 6
                plain <- singleUnitFacts parsed 1
                unknown <- singleUnitFacts parsed 2
                assertEqual "omitted engine policy unchanged" [] (factBarriers plain)
                assertEqual
                    "unknown engine row behavior is visibly fenced"
                    [(GlobalScope, UnmodeledStorageEngineRollbackBarrier)]
                    [(barrierScope b, barrierReason b) | b <- factBarriers unknown]
                assertBool "do not prune either the write or rollback" (all (`IntSet.member` deps) [4, 5])
            , testCase "unmodeled ALTER ENGINE preserves later transaction effects" $ do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(a int) ENGINE=MyISAM;"
                            , "ALTER TABLE t ENGINE=InnoDB;"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES (7);"
                            , "ROLLBACK;"
                            , "SELECT count(*) FROM t;"
                            ]
                (_, graph, deps, _) <- parseAndSlice dialect sql 6
                assertBool
                    "keep conversion and later transaction intact"
                    (graphHasGlobalBarrier graph && all (`IntSet.member` deps) [2 .. 5])
            ]
        | dialect <- [MySQL, MariaDB]
        ]

mysqlFamilyExecutableCommentTests :: TestTree
mysqlFamilyExecutableCommentTests =
    testGroup
        "MySQL-family executable comment boundaries"
        [ testCase (show dialect) $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a int);"
                        , "/*! INSERT INTO t VALUES (7) */;"
                        , "SELECT a FROM t;"
                        , "SELECT 1 /*! + 1 */;"
                        , "SELECT 1 /* + 1 */;"
                        ]
            (parsed, graph, deps, sliceSql) <- parseAndSlice dialect sql 3
            assertEqual "standalone comment retains its position" 5 (length (parsedUnits parsed))
            assertBool "the consumer keeps the possible write and its table" (all (`IntSet.member` deps) [1, 2])
            assertBool
                "the slice keeps the exact executable bytes"
                ("/*! INSERT INTO t VALUES (7) */;" `BSC.isInfixOf` sliceSql)
            assertEqual "both executable-comment units fence" 2 (graphBarrierActions graph)
            forM_ [2, 4] $ \idx -> do
                facts <- singleUnitFacts parsed idx
                assertEqual "no guessed catalog or expression effects" [] (factOps facts)
                assertEqual
                    "dedicated global barrier"
                    [(GlobalScope, ExecutableCommentBarrier)]
                    [(barrierScope b, barrierReason b) | b <- factBarriers facts]
            plain <- singleUnitFacts parsed 5
            assertEqual "ordinary comments stay trivia" [] (factBarriers plain)
        | dialect <- [MySQL, MariaDB]
        ]

mysqlFamilyPipesModeTests :: TestTree
mysqlFamilyPipesModeTests =
    testGroup
        "MySQL-family pipe mode dependencies"
        [ testCase (show dialect) $ do
            let sql =
                    BSC.unlines
                        [ "SET @m='PIPES_AS_CONCAT';"
                        , "SET SESSION sql_mode=@m;"
                        , "SELECT 1 + 2 || 3;"
                        , "SET SESSION sql_mode='';"
                        , "SELECT 1 || 0 AND 0;"
                        ]
            let options = (defaultParseOptions dialect) {parseSyntaxEdits = True, parseColumnIR = True}
            parsed <- either (assertFailure . show) pure (parseFrontend options sql)
            case drop 2 (parsedUnits parsed) of
                u : _ -> do
                    assertEqual "opaque is not a syntax error" Nothing (unitParseError u)
                    assertEqual "exact bytes" "SELECT 1 + 2 || 3" (stmtRaw (unitStatement u))
                    assertEqual "no edits from a guessed AST" (Just []) (factEdits <$> unitFacts u)
                _ -> assertFailure "missing ambiguous unit"
            facts <- singleUnitFacts parsed 3
            assertEqual "opaque unit has no modeled operations" [] (factOps facts)
            assertEqual
                "dedicated dependency fence"
                [(GlobalScope, UnknownMySQLPipesModeBarrier)]
                [(barrierScope b, barrierReason b) | b <- factBarriers facts]
            afterReset <- singleUnitFacts parsed 5
            assertEqual "literal reset resumes exact parsing" [] (factBarriers afterReset)
            (_, graph, deps, _) <- parseAndSlice dialect sql 3
            assertBool
                "retain the session-mode inputs"
                (graphHasGlobalBarrier graph && all (`IntSet.member` deps) [1, 2])
        | dialect <- [MySQL, MariaDB]
        ]

-- The mutation is last in the setup so the slice assertion concerns
-- precisely the write that either starts a cascade or targets the child.
mysqlFamilyCascadeTriggerFixtures :: [(String, [ByteString], ByteString, T.Text, Bool)]
mysqlFamilyCascadeTriggerFixtures =
    [
        ( "ON DELETE CASCADE"
        , fixture "ON DELETE CASCADE" "DELETE" "DELETE FROM p WHERE id=1;"
        , "SELECT id FROM c;"
        , ""
        , False
        )
    ,
        ( "ON UPDATE CASCADE"
        , fixture "ON UPDATE CASCADE" "UPDATE" "UPDATE p SET id=2 WHERE id=1;"
        , "SELECT id FROM c;"
        , "2"
        , False
        )
    ,
        ( "ON DELETE SET NULL"
        , fixture "ON DELETE SET NULL" "UPDATE" "DELETE FROM p WHERE id=1;"
        , "SELECT id IS NULL FROM c;"
        , "1"
        , False
        )
    ,
        ( "duplicate-key update cascades without firing the child trigger"
        , fixture "ON UPDATE CASCADE" "UPDATE" "INSERT INTO p VALUES(1) ON DUPLICATE KEY UPDATE id=2;"
        , "SELECT id FROM c;"
        , "2"
        , False
        )
    ,
        ( "duplicate-key UPDATE triggers can observe OLD values"
        ,
            [ "CREATE TABLE c(id INT, k INT UNIQUE DEFAULT 42, p INT);"
            , "CREATE TABLE log_t(id INT);"
            , "INSERT INTO c VALUES(1,42,7);"
            , "CREATE TRIGGER c_log AFTER UPDATE ON c FOR EACH ROW INSERT INTO log_t VALUES(OLD.id);"
            , "INSERT INTO c(p) VALUES(8) ON DUPLICATE KEY UPDATE p=VALUES(p);"
            ]
        , "SELECT p FROM c;"
        , "8"
        , True
        )
    ,
        ( "REPLACE cascades without firing the child trigger"
        , fixture "ON DELETE CASCADE" "DELETE" "REPLACE INTO p VALUES(1);"
        , "SELECT id FROM c;"
        , ""
        , False
        )
    ,
        ( "REPLACE observes an updated unique key and fires the target DELETE trigger"
        ,
            [ "CREATE TABLE c(id INT PRIMARY KEY, k INT UNIQUE);"
            , "CREATE TABLE noise(z INT);"
            , "CREATE TABLE log_t(id INT);"
            , "CREATE TRIGGER c_log AFTER DELETE ON c FOR EACH ROW INSERT INTO log_t VALUES(OLD.id);"
            , "INSERT INTO c VALUES(1,2);"
            , "UPDATE c SET k=42;"
            , "REPLACE INTO c VALUES(3,42);"
            ]
        , "SELECT id FROM c ORDER BY id;"
        , "3"
        , True
        )
    ,
        ( "explicit child DELETE"
        , fixture "ON DELETE CASCADE" "DELETE" "DELETE FROM c WHERE id=1;"
        , "SELECT id FROM c;"
        , ""
        , True
        )
    ]
    where
        fixture fk event mutation =
            [ "CREATE TABLE p(id INT PRIMARY KEY);"
            , "CREATE TABLE c(id INT, FOREIGN KEY(id) REFERENCES p(id) " <> fk <> ");"
            , "CREATE TABLE log_t(id INT);"
            , "CREATE TRIGGER c_log AFTER " <> event <> " ON c FOR EACH ROW INSERT INTO log_t VALUES(OLD.id);"
            , "INSERT INTO p VALUES(1);"
            , "INSERT INTO c VALUES(1);"
            , mutation
            ]

mysqlFamilyCascadeTriggerTests :: TestTree
mysqlFamilyCascadeTriggerTests =
    testGroup
        "MySQL-family foreign-key cascade trigger policy"
        ( [ testCase (show dialect <> " " <> label) $ do
                let count = length setup
                    root = count + 1
                    logSql = BSC.unlines (setup ++ ["SELECT id FROM log_t;"])
                    childSql = BSC.unlines (setup ++ [childQuery])
                (parsed, graph, logDeps, _) <- parseAndSlice dialect logSql root
                assertBool "all statements parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "trigger expansion does not create a global barrier" (not (graphHasGlobalBarrier graph))
                assertEqual
                    "log retains mutation exactly when the trigger can fire"
                    fires
                    (IntSet.member count logDeps)
                assertEqual "trigger definition follows the same rule" fires (IntSet.member 4 logDeps)
                (_, _, childDeps, _) <- parseAndSlice dialect childSql root
                assertBool
                    "child write survives slicing whether or not trigger runs"
                    (IntSet.member count childDeps)
          | dialect <- [MySQL, MariaDB]
          , (label, setup, childQuery, _, fires) <- mysqlFamilyCascadeTriggerFixtures
          ]
            ++ [ testCase (show dialect <> " transitive cascade reaches the leaf but not its trigger") $ do
                    let setup =
                            [ "CREATE TABLE p(id INT PRIMARY KEY);"
                            , "CREATE TABLE c(id INT PRIMARY KEY, FOREIGN KEY(id) REFERENCES p(id) ON DELETE CASCADE);"
                            , "CREATE TABLE g(id INT, FOREIGN KEY(id) REFERENCES c(id) ON DELETE CASCADE);"
                            , "CREATE TABLE log_t(id INT);"
                            , "CREATE TRIGGER g_log AFTER DELETE ON g FOR EACH ROW INSERT INTO log_t VALUES(OLD.id);"
                            , "INSERT INTO p VALUES(1);"
                            , "INSERT INTO c VALUES(1);"
                            , "INSERT INTO g VALUES(1);"
                            , "DELETE FROM p WHERE id=1;"
                            ]
                    (_, _, leafDeps, _) <- parseAndSlice dialect (BSC.unlines (setup ++ ["SELECT id FROM g;"])) 10
                    (_, _, logDeps, _) <- parseAndSlice dialect (BSC.unlines (setup ++ ["SELECT id FROM log_t;"])) 10
                    assertBool "parent mutation reaches the leaf" (IntSet.member 9 leafDeps)
                    assertBool "parent mutation cannot write the leaf log" (not (IntSet.member 9 logDeps))
               | dialect <- [MySQL, MariaDB]
               ]
        )

mysqlFamilyNativeCascadeTriggerTests :: SQLDialect -> MysqlServer -> TestTree
mysqlFamilyNativeCascadeTriggerTests dialect srv =
    testGroup
        "foreign-key cascade vs explicit child trigger"
        [ testCase label $
            forM_ [(childQuery, childResult), ("SELECT id FROM log_t;", if fires then "1" else "")] \(query, expected) -> do
                let sql = BSC.unlines (setup ++ [query])
                (_, _, _, sliceSql) <- parseAndSlice dialect sql (length setup + 1)
                assertEqual "native result" expected =<< execMysqlOrFail (show dialect) srv [] sql
                assertEqual "native slice" expected =<< execMysqlOrFail (show dialect) srv [] sliceSql
        | (label, setup, childQuery, childResult, fires) <- mysqlFamilyCascadeTriggerFixtures
        ]

mysqlMutationModifierTests :: SQLDialect -> Maybe MysqlServer -> TestTree
mysqlMutationModifierTests dialect server =
    testGroup
        (show dialect <> " mutation modifiers and skipped rows")
        [ testCase (BSC.unpack mutation) $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise(x INT);"
                        , "CREATE TABLE t(k INT PRIMARY KEY,p INT);"
                        , "INSERT INTO t VALUES(1,9),(2,3);"
                        , "CREATE TABLE ch(id INT,FOREIGN KEY(id) REFERENCES t(k));"
                        , "INSERT INTO ch VALUES(2);"
                        , "UPDATE t SET p=77 WHERE k=2;"
                        , mutation
                        , "SELECT p FROM t ORDER BY p;"
                        ]
            (_, graph, deps, sliced) <- parseAndSlice dialect sql 8
            assertBool "no global fence" (not (graphHasGlobalBarrier graph) && IntSet.notMember 1 deps)
            assertBool
                "mutation reaches t and retains the surviving payload"
                (all (`IntSet.member` deps) [6, 7])
            forM_ server $ \srv ->
                forM_ [sql, sliced] (assertEqual "native rows" expected <=< execMysqlOrFail (show dialect) srv [])
        | (mutation, expected) <-
            [ ("UPDATE LOW_PRIORITY t SET p=7 WHERE k=1;", "7\n77")
            , ("UPDATE IGNORE t SET k=1,p=7 WHERE k=2;", "9\n77")
            , ("DELETE QUICK FROM t WHERE k=1;", "77")
            , ("DELETE LOW_PRIORITY t FROM t JOIN ch ON ch.id=t.k+1;", "77")
            , ("DELETE QUICK FROM t USING t JOIN ch ON ch.id=t.k+1;", "77")
            , ("DELETE IGNORE FROM t;", "77")
            , ("DELETE LOW_PRIORITY QUICK IGNORE FROM t;", "77")
            ]
        ]

mysqlFamilyInsertSourceTests :: TestTree
mysqlFamilyInsertSourceTests =
    testGroup
        "MySQL-family SET source dependencies and VALUE edits"
        [ testCase (show dialect) $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a INT, b INT);"
                        , "CREATE TABLE src(v INT);"
                        , "INSERT INTO src VALUES(3);"
                        , "UPDATE src SET v=8;"
                        , "INSERT INTO t SET a=1,b=(SELECT v FROM src);"
                        , "SELECT b FROM t;"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice dialect sql 6
            assertBool "the SET source is modeled, not a syntax fence" (not (graphHasGlobalBarrier graph))
            assertBool "source update and target insert are retained" (all (`IntSet.member` deps) [4, 5])
            facts <- singleUnitFacts parsed 5
            case [dw | WriteDataOp dw <- factOps facts] of
                [dw] -> do
                    assertEqual "SET write columns" [Ident "a", Ident "b"] (dataWriteColumns dw)
                    assertBool "SET subquery reads the external source" $
                        any ((== "src") . nameText . nameRefName . readSource) (dataWriteReads dw)
                other -> assertFailure (show other)
            let input = "INSERT INTO t VALUE (1,2), (3,4);"
                options = (defaultParseOptions dialect) {parseSyntaxEdits = True}
            units <- either (assertFailure . show) (pure . parsedUnits) (parseFrontend options input)
            case units of
                [u] -> case unitFacts u of
                    Just sf ->
                        assertEqual "singular VALUE gets normal row edits" 2 $
                            length (filter ((== "remove-values_row") . parserEditLabel) (factEdits sf))
                    Nothing -> assertFailure "missing VALUE facts"
                _ -> assertFailure "expected one VALUE unit"
        | dialect <- [MySQL, MariaDB]
        ]

mysqlStraightJoinDependencyTests :: TestTree
mysqlStraightJoinDependencyTests =
    testGroup
        "MySQL-family STRAIGHT_JOIN read dependencies"
        [ check MySQL "ON a.k=b.k"
        , check MySQL "USING (k)"
        , check MariaDB ""
        ]
    where
        check dialect constraint =
            testCase (show dialect <> " " <> BSC.unpack constraint) $ do
                let joinText = if BSC.null constraint then "NATURAL STRAIGHT_JOIN" else "STRAIGHT_JOIN"
                    sql =
                        BSC.unlines
                            [ "CREATE TABLE a(k INT, x INT);"
                            , "CREATE TABLE b(k INT, y INT);"
                            , "INSERT INTO a VALUES (1,9);"
                            , "INSERT INTO b VALUES (0,8);"
                            , "UPDATE b SET k=1;"
                            ]
                    select = "SELECT a.x FROM a " <> joinText <> " b " <> constraint <> ";"
                    view = "CREATE VIEW joined AS " <> select <> "\nSELECT x FROM joined;"
                forM_ [(select, 6), (view, 7)] $ \(query, root) -> do
                    (_, graph, deps, _) <- parseAndSlice dialect (sql <> query) root
                    assertBool "no global parse barrier" (not (graphHasGlobalBarrier graph))
                    assertBool "the RHS update controls result membership" (IntSet.member 5 deps)

implicitJoinDependencyTests :: TestTree
implicitJoinDependencyTests =
    testGroup
        "Ordinary joins keep implicit matching-key dependencies"
        ( [ testCase (show dialect <> " " <> label <> " keeps both independent key updates") do
                let query = "SELECT lhs.payload,rhs.extra FROM a AS lhs " <> joinSql <> ";"
                forM_ [(query, 8), ("CREATE VIEW matched AS " <> query <> "\nSELECT payload FROM matched;", 9)] \(tailSql, root) -> do
                    deps <- checkedDeps dialect (fixture <> tailSql) root
                    assertBool "left key determines whether the row matches" (IntSet.member 5 deps)
                    assertBool "right key determines whether the row matches" (IntSet.member 6 deps)
                    when (label == "USING") $
                        assertBool "right non-key write remains removable" (not (IntSet.member 7 deps))
          | dialect <- [SQLite, PostgreSQL, MySQL, MariaDB]
          , (label, joinSql) <- [("USING", "JOIN b AS rhs USING(id)"), ("NATURAL", "NATURAL JOIN b AS rhs")]
          ]
            ++ [ testCase "SQLite preceding comma input can supply the left key" $ do
                    let sql =
                            fixture
                                <> "CREATE TABLE bridge(v INT);\nINSERT INTO bridge VALUES (8);\n"
                                <> "SELECT a.payload FROM a, bridge JOIN b USING(id);"
                    deps <- checkedDeps SQLite sql 10
                    assertBool "preceding comma input supplies id" (IntSet.member 5 deps)
                    assertBool "right key remains necessary" (IntSet.member 6 deps)
               , testCase "nested USING does not add keys to a following comma or an outer scope" $
                    forM_ [SQLite, PostgreSQL, MySQL, MariaDB] \dialect -> do
                        let sql =
                                fixture
                                    <> "CREATE TABLE noise(id INT, note INT);\nINSERT INTO noise VALUES (0,7);\n"
                                    <> "UPDATE noise SET id=1;\n"
                                    <> "SELECT q.payload, n.note FROM noise AS n, "
                                    <> "(SELECT l.payload FROM a AS l JOIN b AS r USING(id), noise AS trailing WHERE trailing.note=7) AS q;"
                        deps <- checkedDeps dialect sql 11
                        assertBool "both inner join keys still read" (all (`IntSet.member` deps) [5, 6])
                        assertBool "sibling and outer aliases do not supply matching key" (not (IntSet.member 10 deps))
               , testCase "stored USING view reads only the implicit keys of the joined inputs" $
                    forM_ [SQLite, PostgreSQL, MySQL, MariaDB] \dialect -> do
                        let sql =
                                fixture
                                    <> "CREATE TABLE noise(id INT, note INT);\nINSERT INTO noise VALUES (0,7);\n"
                                    <> "UPDATE noise SET id=1;\n"
                                    <> "CREATE VIEW matched AS SELECT l.payload,n.note FROM "
                                    <> "a AS l JOIN b AS r USING(id), noise AS n WHERE n.note=7;\n"
                                    <> "SELECT payload FROM matched;"
                        deps <- checkedDeps dialect sql 12
                        assertBool "view evaluation keeps both match writers" (all (`IntSet.member` deps) [5, 6])
                        assertBool "later comma source does not supply id" (not (IntSet.member 10 deps))
               , testCase "PostgreSQL grouped join alias reads both values, not an unrelated source row" $ do
                    let setupFor columns values =
                            fixture
                                <> "UPDATE a SET payload=99;\nUPDATE b SET extra=88;\n"
                                <> "CREATE TABLE noise("
                                <> columns
                                <> ");\nINSERT INTO noise VALUES ("
                                <> values
                                <> ");\n"
                                <> "UPDATE noise SET id=1;\n"
                        setup = setupFor "id INT, note INT" "0,7"
                        query = "SELECT g.payload,g.extra,n.note FROM (a JOIN b USING(id)) AS g CROSS JOIN noise AS n;"
                    forM_ [(query, 13), ("CREATE VIEW paired AS " <> query <> "\nSELECT payload FROM paired;", 14)] \(tailSql, root) -> do
                        deps <- checkedDeps PostgreSQL (setup <> tailSql) root
                        assertBool "the grouped alias reads both underlying values" (all (`IntSet.member` deps) [8, 9])
                        assertBool "the alias does not read the whole sibling row" (not (IntSet.member 12 deps))
                    let unused = "SELECT n.note FROM (a JOIN b USING(id)) AS g CROSS JOIN noise AS n;"
                    deps <- checkedDeps PostgreSQL (setup <> unused) 13
                    assertBool
                        "an unreferenced group alias still matches using both keys"
                        (all (`IntSet.member` deps) [5, 6])
                    assertBool
                        "an unreferenced group alias does not read its payloads"
                        (all (`IntSet.notMember` deps) [8, 9])
                    forM_ ["g", "g.*", "(g).payload"] \projection -> do
                        let grouped = "SELECT " <> projection <> ",n.note FROM (a JOIN b USING(id)) AS g CROSS JOIN noise AS n;"
                        rows <- checkedDeps PostgreSQL (setup <> grouped) 13
                        assertBool "group-valued references retain both group rows" (all (`IntSet.member` rows) [8, 9])
                        assertBool "group-valued references do not read sibling id" (IntSet.notMember 12 rows)
                    let shadowed =
                            setupFor "id INT, note INT, g INT" "0,7,0"
                                <> "UPDATE noise SET g=77;\n"
                                <> "SELECT g FROM (a JOIN b USING(id)) AS g CROSS JOIN noise AS n;"
                    shadowDeps <- checkedDeps PostgreSQL shadowed 14
                    assertBool "a same-named physical column keeps its own producer" (IntSet.member 13 shadowDeps)
                    assertBool "a same-named column does not require sibling id" (IntSet.notMember 12 shadowDeps)
               , testCase "PostgreSQL grouped join positional alias conservatively covers its unnamed inputs" $ do
                    let sql =
                            fixture
                                <> "CREATE TABLE bridge(v INT);\nINSERT INTO bridge VALUES (8);\n"
                                <> "SELECT g.payload FROM (a CROSS JOIN bridge) AS g(join_id,payload,v) "
                                <> "JOIN b AS rhs(join_id,extra) USING(join_id);"
                    deps <- checkedDeps PostgreSQL sql 10
                    assertBool
                        "grouped and simple aliases keep their physical key writes"
                        (all (`IntSet.member` deps) [5, 6])
               , testCase "PostgreSQL positional alias columns do not displace their physical key dependencies" $ do
                    let query = "SELECT lhs.payload FROM a AS lhs(join_id,payload) JOIN b AS rhs(join_id,extra) USING(join_id);"
                    forM_ [(query, 8), ("CREATE VIEW matched AS " <> query <> "\nSELECT payload FROM matched;", 9)] \(tailSql, root) -> do
                        deps <- checkedDeps PostgreSQL (fixture <> tailSql) root
                        assertBool
                            "unresolved name-to-position mapping conservatively retains both updates"
                            (all (`IntSet.member` deps) [5, 6])
               ]
        )
    where
        fixture =
            BSC.unlines
                [ "CREATE TABLE a(id INT, payload INT);"
                , "INSERT INTO a VALUES(0,10);"
                , "CREATE TABLE b(id INT, extra INT, spare INT);"
                , "INSERT INTO b VALUES(2,20,21);"
                , "UPDATE a SET id=1;"
                , "UPDATE b SET id=1;"
                , "UPDATE b SET spare=99;"
                ]
        checkedDeps dialect sql root = do
            (parsed, graph, deps, _) <- parseAndSlice dialect sql root
            assertEqual "fixture statement count" root (length (parsedUnits parsed))
            assertEqual
                "no parse error masquerades as protection"
                (replicate root Nothing)
                (map unitParseError (parsedUnits parsed))
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            pure deps

mysqlFamilyTriggerHeaderTests :: TestTree
mysqlFamilyTriggerHeaderTests =
    testGroup
        "MySQL-family trigger header dependencies"
        [ testCase "ordered CREATE keeps its prerequisite and retains the firing-time fence" $
            forM_ [MySQL, MariaDB] \dialect -> do
                let script =
                        "CREATE TABLE t(v INT);\nCREATE TABLE log(v INT);\nCREATE TABLE noise(v INT);\n"
                            <> "CREATE TRIGGER first_tr AFTER INSERT ON t FOR EACH ROW INSERT INTO log VALUES(10);\n"
                            <> "CREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW FOLLOWS first_tr INSERT INTO log VALUES(20);\n"
                (parsed, graph, deps, _) <- parseAndSlice dialect script 5
                assertBool "first trigger remains a definition prerequisite" (IntSet.member 4 deps)
                assertBool "unrelated input is not a definition prerequisite" (not (IntSet.member 3 deps))
                assertBool "only relation scope at definition time" (not (graphHasGlobalBarrier graph))
                facts <- singleUnitFacts parsed 5
                assertEqual
                    "ordered body isn't analyzed as unordered"
                    [TriggerOpaque]
                    [triggerBody t | DefineTriggerOp t <- factOps facts]
                case factBarriers facts of
                    [b] -> assertEqual "order prerequisite fence" UnknownTriggerBarrier (barrierReason b)
                    other -> assertFailure (show other)
                (_, firedGraph, firedDeps, _) <-
                    parseAndSlice dialect (script <> "INSERT INTO t VALUES(1);\nSELECT v FROM log;") 7
                assertBool "unknown execution order stays fenced" (graphHasGlobalBarrier firedGraph)
                assertBool
                    "both ordered trigger definitions and activating insert survive"
                    (all (`IntSet.member` firedDeps) [4, 5, 6])
        , testCase "only MySQL rejects a conditional trigger on a different owner" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE x(k INT); CREATE TABLE y(k INT); CREATE TABLE t(k INT);"
                        , "CREATE TRIGGER tr AFTER INSERT ON x FOR EACH ROW INSERT INTO t VALUES(NEW.k);"
                        , "CREATE TRIGGER IF NOT EXISTS tr AFTER INSERT ON y FOR EACH ROW INSERT INTO t VALUES(99);"
                        , "INSERT INTO x VALUES(8); INSERT INTO y VALUES(11); SELECT k FROM t;"
                        ]
            forM_ [MySQL, MariaDB] $ \dialect -> do
                (parsed, graph, deps, _) <- parseAndSlice dialect sql 8
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual "cross-table collision" (dialect == MySQL) (graphHasGlobalBarrier graph)
                assertBool "original trigger still present" (IntSet.member 4 deps)
                assertEqual "keep the rejected declaration only" (dialect == MySQL) (IntSet.member 5 deps)
        , testCase "IF NOT EXISTS doesn't install the second trigger body" $
            forM_ [MySQL, MariaDB] \dialect -> do
                let fixture =
                        "CREATE TABLE t(v INT);\nCREATE TABLE log(v INT);\n"
                            <> "CREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW INSERT INTO log VALUES(10);\n"
                            <> "CREATE DEFINER=CURRENT_USER TRIGGER IF NOT EXISTS tr AFTER INSERT ON t FOR EACH ROW SET @x=1;\n"
                            <> "INSERT INTO t VALUES(1);\nSELECT v FROM log;"
                (parsed, graph, deps, _) <- parseAndSlice dialect fixture 6
                facts <- singleUnitFacts parsed 4
                assertEqual
                    "dialect-specific idempotence reaches the catalog"
                    [if dialect == MySQL then SkipTriggerOnSameTable else SkipNamedTrigger]
                    [triggerCreateMode t | DefineTriggerOp t <- factOps facts]
                case [triggerBody t | DefineTriggerOp t <- factOps facts] of
                    [TriggerInline _] -> pure ()
                    other ->
                        assertFailure
                            ("explicit current user has the same body handling as the implicit definer: " <> show other)
                assertBool "the first body still fires" (all (`IntSet.member` deps) [3, 5])
                assertBool "skipped definition can be omitted" (not (IntSet.member 4 deps))
                assertBool "no global fence masks order or idempotence" (not (graphHasGlobalBarrier graph))
        ]

mysqlShareModeEditTests :: TestTree
mysqlShareModeEditTests =
    testCase "MySQL ORDER BY and LIMIT edits stop before the legacy share lock" $ do
        let sql = "SELECT a FROM t ORDER BY a LIMIT 1 LOCK IN SHARE MODE;"
            options = (defaultParseOptions MySQL) {parseSyntaxEdits = True}
        parsed <- either (assertFailure . show) pure (parseFrontend options sql)
        case parsedUnits parsed of
            [u] | Just sf <- unitFacts u ->
                forM_ ["remove-order_by", "remove-limit"] \label ->
                    case filter ((== label) . parserEditLabel) (factEdits sf) of
                        [e] -> do
                            let edited = BSC.take (parserEditStart e) sql <> parserEditReplacement e <> BSC.drop (parserEditEnd e) sql
                            assertBool
                                "editing a neighboring clause retains the lock"
                                ("LOCK IN SHARE MODE" `BSC.isInfixOf` edited)
                        other -> assertFailure ("expected a clause edit: " <> show other)
            _ -> assertFailure "expected one parsed legacy lock query"

limitedDeleteDependencyTests :: TestTree
limitedDeleteDependencyTests =
    testGroup
        "limited DELETE write scope"
        [ testCase (show dialect <> " keeps earlier updates to surviving rows") $ do
            let prefix =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT PRIMARY KEY,v INT);"
                        , "INSERT INTO t VALUES (1,0),(2,0);"
                        , "UPDATE t SET v=8 WHERE id=2;"
                        ]
                query = "SELECT v FROM t WHERE id=2;"
            forM_
                [("DELETE FROM t ORDER BY id LIMIT 1;", DeleteFilteredRows), ("DELETE FROM t;", DeleteAllRows)]
                $ \(delete, scope) -> do
                    let sql = prefix <> delete <> "\n" <> query
                    (parsed, graph, deps, _) <- parseAndSlice dialect sql 5
                    assertBool "the statements parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "no global barrier masks the result" (not (graphHasGlobalBarrier graph))
                    semantics <- singleUnitFacts parsed 4
                    assertEqual "delete scope in write facts" [DeleteWrite scope] $
                        [dataWriteKind w | WriteDataOp w <- factOps semantics]
                    assertBool "the slice keeps DELETE" (IntSet.member 4 deps)
                    when (scope == DeleteFilteredRows) $
                        assertBool "limited DELETE keeps the surviving row's UPDATE" (IntSet.member 3 deps)
        | dialect <- [MySQL, MariaDB, SQLite]
        ]

mariaDeleteHistoryModelTests :: TestTree
mariaDeleteHistoryModelTests =
    testGroup
        "MariaDB DELETE HISTORY dependencies"
        [ testCase "cutoff source and older writes survive in historical, not live slices" $ do
            let body =
                    setup
                        ++ [ "CREATE TABLE cfg(c DATETIME(6));"
                           , "INSERT INTO cfg VALUES ('2025-01-01');"
                           , "UPDATE cfg SET c=(SELECT row_start FROM h);"
                           , "WITH clock AS (SELECT c FROM cfg) DELETE HISTORY FROM h AS target BEFORE SYSTEM_TIME (SELECT c FROM clock);"
                           , "UPDATE h SET v=40;"
                           , "CREATE TABLE noise(x INT);"
                           ]
                run root = parseAndSlice MariaDB (BSC.unlines (body ++ [root])) (length body + 1)
            (parsed, graph, kept, _) <- run "SELECT v FROM h FOR SYSTEM_TIME ALL;"
            assertBool "known physical history remains scoped" (not (graphHasGlobalBarrier graph))
            facts <- singleUnitFacts parsed 8
            assertEqual "a history mutation has no ordinary data writes" [] [w | WriteDataOp w <- factOps facts]
            case [(target, cutoffReads) | PurgeMariaDBHistoryOp target cutoffReads <- factOps facts] of
                [(target, cutoffReads)] -> do
                    assertEqual "physical target" "h" (nameText (nameRefName target))
                    assertEqual
                        "cutoff follows the actual table through a CTE"
                        [("cfg", [Ident "c"])]
                        [(nameText (nameRefName (readSource r)), readColumns r) | r <- cutoffReads]
                other -> assertFailure (show other)
            assertEqual
                "later normal writes do not erase the history effect"
                [1 .. 9]
                (IntSet.toList (IntSet.delete 11 kept))
            (_, liveGraph, live, _) <- run "SELECT v FROM h;"
            assertBool "no global fence masking live behavior" (not (graphHasGlobalBarrier liveGraph))
            assertEqual
                "live update and row creation without history purge or cutoff"
                [1, 2, 9, 11]
                (IntSet.toList live)
        , testCase "stored temporal view sees a later purge without forcing it at definition" $ do
            let body = setup ++ ["CREATE VIEW hv AS SELECT v FROM h FOR SYSTEM_TIME ALL;", "DELETE HISTORY FROM h;"]
            (_, graph, kept, _) <- parseAndSlice MariaDB (BSC.unlines (body ++ ["SELECT v FROM hv;"])) 7
            assertBool "no unrelated global fence" (not (graphHasGlobalBarrier graph))
            assertBool "stored read observes purge at runtime" (IntSet.member 6 kept)
            (_, _, defineOnly, _) <- parseAndSlice MariaDB (BSC.unlines body) 5
            assertEqual "view declaration only binds schema" [1, 5] (IntSet.toList defineOnly)
        , testCase "possible self-source trigger effects keep even unrelated observers safe" $ do
            let direct = "DELETE HISTORY FROM h BEFORE SYSTEM_TIME (SELECT row_start FROM h);"
                throughView =
                    "CREATE VIEW clock AS SELECT row_start AS c FROM h;\n"
                        <> "DELETE HISTORY FROM h BEFORE SYSTEM_TIME (SELECT c FROM clock);"
                probe mutation =
                    let additional = BSC.lines mutation
                        statements = setup ++ ["CREATE TABLE log(v INT);"] ++ additional ++ ["SELECT count(*) FROM log;"]
                     in parseAndSlice MariaDB (BSC.unlines statements) (length statements)
            forM_ [direct, throughView] $ \mutation -> do
                (_, graph, kept, _) <- probe mutation
                assertBool
                    "source identity cannot establish a trigger-free engine path"
                    (graphHasGlobalBarrier graph)
                assertBool
                    "global fence reaches an ordinary unrelated observer"
                    (IntSet.member (5 + length (BSC.lines mutation)) kept)
        , testCase "ROW_COUNT observes affected history rows" $ do
            let script =
                    BSC.unlines $
                        setup ++ ["DELETE HISTORY FROM h;", "SELECT ROW_COUNT();"]
            (parsed, _, kept, _) <- parseAndSlice MariaDB script 6
            facts <- singleUnitFacts parsed 6
            assertBool "affected-row diagnostics are not an independent read" $
                MariaDBRowCountBarrier `elem` map barrierReason (factBarriers facts)
            assertBool "statement diagnostics keep the purge" (IntSet.member 5 kept)
        , testCase "explicit transaction keeps rollback rather than reviving a rolled-back purge" $ do
            let script =
                    BSC.unlines $
                        setup
                            ++ [ "START TRANSACTION;"
                               , "DELETE HISTORY FROM h;"
                               , "ROLLBACK;"
                               , "SELECT v FROM h FOR SYSTEM_TIME ALL;"
                               ]
            (_, graph, kept, _) <- parseAndSlice MariaDB script 8
            assertBool "transactional history is conservatively fenced" (graphHasGlobalBarrier graph)
            assertBool "preserve rollback in a history slice" (all (`IntSet.member` kept) [5, 6, 7])
        ]
    where
        setup =
            [ "CREATE TABLE h(id INT PRIMARY KEY,v INT) ENGINE=InnoDB WITH SYSTEM VERSIONING;"
            , "INSERT INTO h VALUES(1,10);"
            , "UPDATE h SET v=20;"
            , "UPDATE h SET v=30;"
            ]

mariaSystemTimeModelTests :: TestTree
mariaSystemTimeModelTests =
    testGroup
        "MariaDB FOR SYSTEM_TIME dependencies"
        [ testCase "an overwritten value remains a historical dependency, not a live read" $ do
            let historic =
                    BSC.unlines (fixture ++ ["SELECT v FROM h FOR SYSTEM_TIME AS OF TIMESTAMP '2025-01-01 00:00:15';"])
                live = BSC.unlines (fixture ++ ["SELECT v FROM h;"])
            (parsed, graph, keepHistory, _) <- parseAndSlice MariaDB historic 6
            facts <- singleUnitFacts parsed 6
            assertEqual
                "whole source history, not just the live v frontier"
                [("h", ReadMariaDBSystemTime, [])]
                (readShape facts)
            assertBool "known physical history stays relation-scoped" (not (graphHasGlobalBarrier graph))
            assertEqual "preserve overwritten UPDATE; drop noise" [1, 2, 3, 4, 6] (IntSet.toList keepHistory)
            (_, _, keepLive, _) <- parseAndSlice MariaDB live 6
            assertBool "live frontier can discard the overwritten write" (not (IntSet.member 3 keepLive))
        , testCase "both stored and caller-applied history flow through views" $
            forM_ [True, False] $ \stored -> do
                let clock = " FOR SYSTEM_TIME AS OF '2025-01-01 00:00:15'"
                    definition = "CREATE VIEW hv AS SELECT v FROM h" <> (if stored then clock else "") <> ";"
                    query = "SELECT v FROM hv" <> (if stored then "" else clock) <> ";"
                    sql = BSC.unlines (take 2 fixture ++ [definition] ++ drop 2 fixture ++ [query])
                (parsed, graph, deps, _) <- parseAndSlice MariaDB sql 7
                facts <- singleUnitFacts parsed 3
                case [v | DefineViewOp v <- factOps facts] of
                    [v] -> do
                        assertEqual
                            "stored view retains its source observation"
                            [if stored then ReadMariaDBSystemTime else ReadSchema]
                            (map readMode (viewSources v))
                        when stored $
                            assertEqual "historical reads must not narrow to a live output column" [] (viewColumnLineage v)
                    other -> assertFailure (show other)
                assertBool "known view history stays scoped" (not (graphHasGlobalBarrier graph))
                assertEqual
                    "retain writes after definition but drop unrelated DDL"
                    [1, 2, 3, 4, 5, 7]
                    (IntSet.toList deps)
        , testCase "defining a historical view does not execute its stored scan" $ do
            let definition = "CREATE VIEW hv AS SELECT v FROM h FOR SYSTEM_TIME ALL;"
                sql = BSC.unlines (take 2 fixture ++ [definition])
            (_, _, deps, _) <- parseAndSlice MariaDB sql 3
            assertEqual "keep the underlying schema without reading history yet" [1, 3] (IntSet.toList deps)
        , testCase "derived and CTE inputs retain history; scalar point subqueries keep their own reads" $ do
            let prefix =
                    BSC.unlines
                        (fixture ++ ["CREATE TABLE cfg(c DATETIME);", "INSERT INTO cfg VALUES ('2025-01-01 00:00:15');"])
                clauses =
                    [ "SELECT v FROM (SELECT v FROM h) FOR SYSTEM_TIME AS OF (SELECT c FROM cfg) a;"
                    , "WITH a AS (SELECT v FROM h) SELECT v FROM a FOR SYSTEM_TIME AS OF (SELECT c FROM cfg);"
                    ]
            forM_ clauses $ \query -> do
                (parsed, _, deps, _) <- parseAndSlice MariaDB (prefix <> query) 8
                facts <- singleUnitFacts parsed 8
                let modes = Map.fromList [(n, m) | (n, m, _) <- readShape facts]
                assertEqual "physical input h carries history" (Just ReadMariaDBSystemTime) (Map.lookup "h" modes)
                assertBool "time point retains cfg" (Map.member "cfg" modes)
                assertEqual
                    "retain older h write, point setup but not unrelated table"
                    [1, 2, 3, 4, 6, 7, 8]
                    (IntSet.toList deps)
        ]
    where
        fixture =
            [ "CREATE TABLE h(id INT PRIMARY KEY,v INT) ENGINE=InnoDB WITH SYSTEM VERSIONING;"
            , "INSERT INTO h VALUES(1,10);"
            , "UPDATE h SET v=20;"
            , "UPDATE h SET v=30;"
            , "CREATE TABLE noise(x INT);"
            ]
        readShape facts = [(nameText (nameRefName (readSource r)), readMode r, readColumns r) | ReadOp r <- factOps facts]

mariadbCycleRestrictModelTests :: TestTree
mariadbCycleRestrictModelTests =
    testGroup
        "MariaDB CYCLE RESTRICT dependencies"
        [ testCase "preserves the unprojected cycle key's producer, not the apparent physical name" $ do
            let sql = BSC.unlines (setup ++ [change, cycleQuery <> " ORDER BY n;"])
            (parsed, graph, deps, _) <- parseAndSlice MariaDB sql 5
            facts <- singleUnitFacts parsed 5
            let sourceReads =
                    [ (nameText (nameRefName (readSource r)), readMode r, Set.fromList (readColumns r))
                    | ReadOp r <- factOps facts
                    ]
            assertEqual
                "positional CTE output key is backed by seed.source_key"
                [("seed", ReadData, Set.fromList [Ident "n", Ident "source_key"])]
                sourceReads
            assertBool "modeled producer needs no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual
                "keep the observed update but drop the table named like the CTE"
                [1, 2, 4, 5]
                (IntSet.toList deps)
        , testCase "ordinary view evaluation keeps post-definition cycle-key writes" $ do
            let sql =
                    BSC.unlines
                        (setup ++ ["CREATE VIEW v AS " <> cycleQuery <> ";", change, "SELECT n FROM v ORDER BY n;"])
            (parsed, _, deps, _) <- parseAndSlice MariaDB sql 6
            viewFacts <- singleUnitFacts parsed 4
            case [v | DefineViewOp v <- factOps viewFacts] of
                [v] -> do
                    assertEqual "complete body reads; no output-only lineage" [] (viewColumnLineage v)
                    assertEqual
                        "view keeps the cycle-key source read"
                        [Set.fromList [Ident "n", Ident "source_key"]]
                        (map (Set.fromList . readColumns) (viewSources v))
                other -> assertFailure (show other)
            assertEqual "retain late data mutation and drop decoy" [1, 2, 4, 5, 6] (IntSet.toList deps)
        ]
    where
        setup =
            [ "CREATE TABLE seed(n INT,source_key INT);"
            , "INSERT INTO seed VALUES(1,0);"
            , "CREATE TABLE r(decoy INT);"
            ]
        change = "UPDATE seed SET source_key=1;"
        cycleQuery =
            "WITH RECURSIVE r(n,k) AS (SELECT s.n,s.source_key FROM seed AS s "
                <> "UNION ALL SELECT n+1,2-n FROM r WHERE n<4) CYCLE k RESTRICT SELECT n FROM r"

postgresLateralSourceModelTests :: TestTree
postgresLateralSourceModelTests =
    testCase "PostgreSQL LATERAL keeps correlated reads through query and function sources" $
        forM_
            [ "SELECT q.x FROM src s CROSS JOIN LATERAL (SELECT s.n AS x) q ORDER BY q.x;"
            , "SELECT q.x FROM src s CROSS JOIN LATERAL (VALUES (s.n)) q(x) ORDER BY q.x;"
            , "SELECT g.x FROM src s CROSS JOIN LATERAL generate_series(1,s.n) g(x) ORDER BY g.x;"
            ]
            \query -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE src(id INT,n INT);"
                            , "INSERT INTO src VALUES (1,1);"
                            , "UPDATE src SET n=2 WHERE id=1;"
                            , "CREATE TABLE noise(v INT);"
                            , query
                            ]
                (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                assertEqual
                    "the correlated input parses"
                    (replicate 5 Nothing)
                    (map unitParseError (parsedUnits parsed))
                assertBool "no global fence substitutes for a correlation edge" (not (graphHasGlobalBarrier graph))
                assertEqual "correlation retains only relevant statements" (IntSet.fromList [1, 2, 3, 5]) deps

postgresRowsFromModelTests :: TestTree
postgresRowsFromModelTests =
    testGroup
        "PostgreSQL ROWS FROM dependencies"
        [ testCase "an unprojected child's arguments still determine result row count" $ do
            let query = "SELECT r.a,r.n FROM cfg c CROSS JOIN LATERAL " <> group <> " ORDER BY r.n;"
                sql = BSC.unlines (setup ++ [write, query])
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
            facts <- singleUnitFacts parsed 5
            assertEqual
                "the unprojected child reads hi"
                [("cfg", [Ident "hi"])]
                [(nameText (nameRefName (readSource r)), readColumns r) | ReadOp r <- factOps facts]
            assertBool "recognized generators need no global barrier" (not (graphHasGlobalBarrier graph))
            assertEqual "preserve the bound write but drop noise" [1, 2, 4, 5] (IntSet.toList deps)
        , testCase "an ordinary view keeps an unprojected child's argument dependency" $ do
            let view = "CREATE VIEW z AS SELECT r.a,r.n FROM cfg c, " <> group <> ";"
                sql = BSC.unlines (setup ++ [view, write, "SELECT a FROM z ORDER BY n;"])
            (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 6
            facts <- singleUnitFacts parsed 4
            case [v | DefineViewOp v <- factOps facts] of
                [v] -> do
                    assertEqual "retain complete recorded source reads" [] (viewColumnLineage v)
                    assertEqual
                        "keep source hi through implicit LATERAL"
                        [[Ident "hi"]]
                        (map readColumns (viewSources v))
                other -> assertFailure (show other)
            assertBool "known physical identity stays scoped" (not (graphHasGlobalBarrier graph))
            assertEqual
                "late write changes view cardinality, unrelated table does not"
                [1, 2, 4, 5, 6]
                (IntSet.toList deps)
        , testCase "adjacent USING/NATURAL keep the unprojected matching key on the other input"
            $ forM_
                [("JOIN", " USING (id)", [Ident "id", Ident "payload"]), ("NATURAL JOIN", "", [])]
            $ \(joinText, suffix, columns) -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE cfg(id int,payload int);"
                            , "INSERT INTO cfg VALUES (2,9);"
                            , "CREATE TABLE unrelated(noise int);"
                            , "UPDATE cfg SET id=1 WHERE payload=9;"
                            , "SELECT c.payload FROM cfg c "
                                <> joinText
                                <> " ROWS FROM (generate_series(1,1)) AS r(id)"
                                <> suffix
                                <> ";"
                            ]
                (parsed, graph, deps, _) <- parseAndSlice PostgreSQL sql 5
                facts <- singleUnitFacts parsed 5
                assertEqual
                    "USING records its key; NATURAL conservatively reads the whole input"
                    [Set.fromList columns]
                    [Set.fromList (readColumns r) | ReadOp r <- factOps facts]
                assertBool "unrelated scopes are not globally fenced" (not (graphHasGlobalBarrier graph))
                assertEqual "preserve key movement and drop noise" [1, 2, 4, 5] (IntSet.toList deps)
        ]
    where
        setup =
            [ "CREATE TABLE cfg(id int,hi int);"
            , "INSERT INTO cfg VALUES (1,1);"
            , "CREATE TABLE unrelated(noise int);"
            ]
        write = "UPDATE cfg SET hi=3 WHERE id=1;"
        group = "ROWS FROM (generate_series(1,1),generate_series(1,c.hi)) WITH ORDINALITY AS r(a,b,n)"

mysqlTableModifierModelTests :: TestTree
mysqlTableModifierModelTests =
    testGroup
        "MySQL-family table modifiers dependencies"
        ( [ testCase (show dialect <> " retains the named index and unprojected partition-key UPDATE") $ do
                let sql = BSC.unlines (setup ++ [move, selected <> ";"])
                (parsed, _, deps, _) <- parseAndSlice dialect sql 6
                facts <- singleUnitFacts parsed 6
                assertEqual
                    "selection has a dedicated whole-source read"
                    [("p", ReadMySQLTableAccess, [])]
                    (readShape facts)
                assertEqual
                    "schema, index and needed data including partition movement"
                    [1, 2, 3, 5, 6]
                    (IntSet.toList deps)
          | dialect <- [MySQL, MariaDB]
          ]
            ++ [ testCase "a stored view retains the late removal of its required index" $ do
                    let sql =
                            BSC.unlines
                                ( setup
                                    ++ [ "CREATE VIEW chosen AS " <> selected <> ";"
                                       , "DROP INDEX ix ON p;"
                                       , "SELECT i FROM chosen ORDER BY i;"
                                       ]
                                )
                    (parsed, _, deps, _) <- parseAndSlice MySQL sql 7
                    facts <- singleUnitFacts parsed 5
                    case [view | DefineViewOp view <- factOps facts] of
                        [view] ->
                            assertEqual
                                "definition retains the access read for later expansion"
                                [ReadMySQLTableAccess]
                                (map readMode (viewSources view))
                        other -> assertFailure (show other)
                    assertEqual
                        "keep DROP INDEX even though the index is no longer live"
                        [1, 2, 3, 5, 6, 7]
                        (IntSet.toList deps)
               , testCase "a modifier on a MySQL CTE does not bind its same-named physical decoy" $ do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE src(i INT);"
                                , "INSERT INTO src VALUES (9);"
                                , "CREATE TABLE p(i INT);"
                                , "INSERT INTO p VALUES (10);"
                                , "WITH p AS (SELECT i FROM src) SELECT i FROM p PARTITION(absent) USE INDEX(absent);"
                                ]
                    (parsed, _, deps, _) <- parseAndSlice MySQL sql 5
                    facts <- singleUnitFacts parsed 5
                    assertEqual
                        "CTE resolves to its actual SELECT input"
                        ["src"]
                        [nameText (nameRefName (readSource r)) | ReadOp r <- factOps facts]
                    assertEqual "keep the CTE source only" [1, 2, 5] (IntSet.toList deps)
               ]
        )
    where
        setup =
            [ "CREATE TABLE p(i INT NOT NULL,k INT NOT NULL,PRIMARY KEY(i,k)) PARTITION BY RANGE(k) (PARTITION p0 VALUES LESS THAN (3),PARTITION p1 VALUES LESS THAN MAXVALUE);"
            , "CREATE INDEX ix ON p(i);"
            , "INSERT INTO p VALUES (1,1),(5,8),(8,8);"
            , "CREATE TABLE noise(x INT);"
            ]
        move = "UPDATE p SET k=1 WHERE i=8;"
        selected = "SELECT i FROM p PARTITION(p0) USE INDEX(ix) ORDER BY i"
        readShape facts = [(nameText (nameRefName (readSource r)), readMode r, readColumns r) | ReadOp r <- factOps facts]

mysqlFamilyRollupViewSQL :: ByteString -> ByteString
mysqlFamilyRollupViewSQL group =
    BSC.unlines
        [ "CREATE TABLE src(k INT,v INT);"
        , "INSERT INTO src VALUES (1,2),(2,3),(2,5);"
        , "CREATE VIEW totals AS SELECT k+1 AS bucket,SUM(v) AS n FROM src GROUP BY " <> group <> ";"
        , "UPDATE src SET k=2 WHERE k=1;"
        , "UPDATE src SET v=6 WHERE v=5;"
        , "CREATE TABLE noise(z INT);"
        , "SELECT n FROM totals ORDER BY n;"
        ]

generatedInputSlice :: SQLDialect -> ByteString -> IO (ByteString, ByteString)
generatedInputSlice dialect storage = do
    let sql =
            BSC.unlines
                [ "CREATE TABLE t(a INT, spare INT, g INT GENERATED ALWAYS AS(a+1) " <> storage <> ");"
                , "INSERT INTO t(a,spare) VALUES(1,2);"
                , "UPDATE t SET a=42;"
                , "UPDATE t SET spare=777;"
                , "SELECT g FROM t;"
                ]
    (parsed, _, deps, sliceSql) <- parseAndSlice dialect sql 5
    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
    assertEqual (show (dialect, storage)) (IntSet.fromList [1, 2, 3, 5]) deps
    pure (sql, sliceSql)

mysqlFamilyGeneratedLiveTest :: SQLDialect -> MysqlServer -> TestTree
mysqlFamilyGeneratedLiveTest dialect srv =
    testCase "stored and virtual generated reads retain the input mutation" $
        forM_ ["STORED", "VIRTUAL"] $ \storage -> do
            (sql, sliceSql) <- generatedInputSlice dialect storage
            let execute = execMysqlOrFail (show dialect) srv []
            assertEqual "original" "43" =<< execute sql
            assertEqual "dependency slice" "43" =<< execute sliceSql

mysqlFamilyRollupModelTests :: TestTree
mysqlFamilyRollupModelTests =
    testGroup
        "MySQL-family GROUP BY rollup dependencies"
        [ testCase (show dialect <> " " <> BSC.unpack group) $ do
            (parsed, graph, deps, _) <- parseAndSlice dialect (mysqlFamilyRollupViewSQL group) 7
            assertBool "every unit parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "the grouping shape needs no global barrier" (not (graphHasGlobalBarrier graph))
            assertBool "keep key and aggregate-input updates" (all (`IntSet.member` deps) [4, 5])
            assertBool "drop unrelated DDL" (not (IntSet.member 6 deps))
            viewFacts <- singleUnitFacts parsed 3
            case [view | DefineViewOp view <- factOps viewFacts] of
                [view] -> do
                    assertEqual "view does not narrow to projection-only lineage" [] (viewColumnLineage view)
                    assertBool
                        "retains both base columns, including when the grouping key names a projection alias"
                        ( Set.fromList [Ident "k", Ident "v"]
                            `Set.isSubsetOf` Set.fromList (concatMap readColumns (viewSources view))
                        )
                other -> assertFailure (show other)
        | (dialect, group) <-
            [(MySQL, "1 WITH ROLLUP"), (MySQL, "ROLLUP(1)"), (MariaDB, "bucket DESC WITH ROLLUP")]
        ]

mysqlFamilyRollupLiveTest :: SQLDialect -> MysqlServer -> TestTree
mysqlFamilyRollupLiveTest dialect srv =
    testCase "rollup view retains both the grouping and aggregation mutations in a native slice" $ do
        let group = if dialect == MySQL then "ROLLUP(1)" else "bucket DESC WITH ROLLUP"
            sql = mysqlFamilyRollupViewSQL group
            execute = execMysqlOrFail (show dialect) srv []
        (_, _, _, sliceSql) <- parseAndSlice dialect sql 7
        assertEqual "original detail and grand total" "11\n11" =<< execute sql
        assertEqual "sliced detail and grand total" "11\n11" =<< execute sliceSql

mysqlLikeTests :: SQLDialect -> Maybe MysqlServer -> TestTree
mysqlLikeTests dialect server =
    testCase (show dialect <> " LIKE snapshots generated keys and index ownership, not source rows") $
        forM_ ["LIKE src", "(LIKE src)"] $ \clause -> do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE src(k INT, g INT AS (k+1) STORED, p INT, spare INT);"
                        , "CREATE UNIQUE INDEX ix ON src(g); INSERT INTO src(k,p) VALUES(73,99);"
                        , "CREATE TABLE snap " <> clause <> "; CREATE TABLE t LIKE snap;"
                        , "DROP INDEX ix ON src;"
                        , "INSERT INTO t(k,p) VALUES(1,2); UPDATE t SET k=42; UPDATE t SET spare=11;"
                        , "INSERT IGNORE INTO t(k,p) VALUES(42,7); SELECT p FROM t ORDER BY p;"
                        ]
            (_, graph, deps, cut) <- parseAndSlice dialect sql 11
            assertBool "no global fence" (not (graphHasGlobalBarrier graph))
            assertEqual
                "key inputs, not source rows, later DDL or spare"
                (IntSet.fromList [1, 2, 4, 5, 7, 8, 10, 11])
                deps
            forM_ server $ \srv ->
                forM_ [sql, cut] (assertEqual "duplicate skipped" "2" <=< execMysqlOrFail "LIKE snapshot" srv [])

mysqlFunctionalIndexTests :: Maybe MysqlServer -> TestTree
mysqlFunctionalIndexTests server =
    testCase "MySQL functional UNIQUE inputs survive conflict checks without retaining spare columns" $
        forM_ [False, True] $ \alter ->
            forM_
                [ ("INSERT IGNORE INTO t VALUES(-42,9,7,1);", "2")
                , ("INSERT INTO t VALUES(-42,9,7,1) ON DUPLICATE KEY UPDATE p=8;", "8")
                ]
                $ \(insert, expected) -> do
                    let table = "CREATE TABLE t(k INT,g INT,p INT,spare INT"
                        index = "UNIQUE KEY ix (g,(abs(k)))"
                        setup =
                            if alter
                                then [table <> ");", "ALTER TABLE t ADD " <> index <> ";"]
                                else [table <> "," <> index <> ");"]
                        sql =
                            BSC.unlines
                                ( setup
                                    ++ [ "INSERT INTO t VALUES(1,1,2,0);"
                                       , "UPDATE t SET k=42;"
                                       , "UPDATE t SET g=9;"
                                       , "UPDATE t SET spare=99;"
                                       , insert
                                       , "SELECT p FROM t ORDER BY p;"
                                       ]
                                )
                        root = length setup + 6
                    (_, graph, deps, cut) <- parseAndSlice MySQL sql root
                    assertBool "no global fence" (not (graphHasGlobalBarrier graph))
                    assertEqual
                        "plain and functional inputs only"
                        (IntSet.delete (root - 2) (IntSet.fromList [1 .. root]))
                        deps
                    forM_ server $ \srv ->
                        forM_
                            [sql, cut]
                            (assertEqual "one matching row" expected <=< execMysqlOrFail "functional unique key" srv [])

mysqlRecomputedIndexTests :: Maybe MysqlServer -> TestTree
mysqlRecomputedIndexTests server =
    testCase "MySQL inline nonunique expressions can reject an update" $
        forM_ [False, True] $ \alter ->
            forM_ [False, True] $ \dropIndex ->
                forM_ [False, True] $ \computed -> do
                    let table = "CREATE TABLE t(x INT,y INT,p INT,spare INT"
                        index = if computed then "KEY ix ((100 DIV (y-x)))" else "KEY ix (x,y)"
                        setup =
                            if alter
                                then [table <> ");", "ALTER TABLE t ADD " <> index <> ";"]
                                else [table <> "," <> index <> ");"]
                        script =
                            setup
                                ++ [ "INSERT INTO t VALUES(1,2,3,4);"
                                   , if dropIndex then "DROP INDEX ix ON t;" else "UPDATE t SET y=42;"
                                   , "UPDATE t SET spare=99;"
                                   , "UPDATE t SET x=2,p=7;"
                                   , "SELECT p FROM t;"
                                   ]
                        sql = BSC.unlines script
                        root = length script
                    (_, graph, deps, cut) <- parseAndSlice MySQL sql root
                    assertBool
                        "no fence or spare"
                        (not (graphHasGlobalBarrier graph) && IntSet.notMember (root - 2) deps)
                    assertEqual
                        "only a computed index needs the old input or release"
                        computed
                        (IntSet.member (root - 3) deps)
                    forM_ server $ \srv -> forM_ [sql, cut] (assertEqual "valid row" "7" <=< execMysqlOrFail "computed index" srv [])

mysqlSemanticTests :: MysqlServer -> TestTree
mysqlSemanticTests srv =
    testGroup
        "MySQL 8.4 vs mysqld live semantic alignment"
        [ mysqlFunctionalIndexTests (Just srv)
        , mysqlRecomputedIndexTests (Just srv)
        , mysqlFamilyRollupLiveTest MySQL srv
        , mysqlFamilyGeneratedLiveTest MySQL srv
        , mysqlLikeTests MySQL (Just srv)
        , mysqlMutationModifierTests MySQL (Just srv)
        , mysqlFamilyNativeCascadeTriggerTests MySQL srv
        , testCase "DROP TEMPORARY TABLE does not implicitly commit whereas DROP TABLE commits" $ do
            let sqlNoCommit =
                    BSC.unlines
                        [ "CREATE TABLE base (a INT) ENGINE=InnoDB;"
                        , "CREATE TEMPORARY TABLE tmp_x (k INT);"
                        , "BEGIN;"
                        , "INSERT INTO base VALUES (1);"
                        , "DROP TEMPORARY TABLE tmp_x;"
                        , "ROLLBACK;"
                        , "SELECT COUNT(*) FROM base;"
                        ]
                sqlCommits =
                    BSC.unlines
                        [ "CREATE TABLE base (a INT) ENGINE=InnoDB;"
                        , "CREATE TABLE perm_x (k INT) ENGINE=InnoDB;"
                        , "BEGIN;"
                        , "INSERT INTO base VALUES (1);"
                        , "DROP TABLE perm_x;"
                        , "ROLLBACK;"
                        , "SELECT COUNT(*) FROM base;"
                        ]
            out0 <- execMysqlOrFail "MySQL DROP TEMPORARY TABLE" srv [] sqlNoCommit
            assertEqual "live mysqld rolls back INSERT after DROP TEMPORARY TABLE" "0" out0
            (_, _, deps0, slice0) <- parseAndSlice MySQL sqlNoCommit 7
            assertBool "excludes DROP TEMPORARY TABLE from SELECT COUNT(*) slice" (not (IntSet.member 5 deps0))
            sliceOut0 <- execMysqlOrFail "MySQL DROP TEMPORARY TABLE slice" srv [] slice0
            assertEqual "slice matches live mysqld result" out0 sliceOut0

            out1 <- execMysqlOrFail "MySQL DROP TABLE" srv [] sqlCommits
            assertEqual "live mysqld commits INSERT when DROP TABLE executes" "1" out1
            (_, _, deps1, slice1) <- parseAndSlice MySQL sqlCommits 7
            assertBool "retains INSERT before implicit-commit DROP TABLE" (IntSet.member 4 deps1)
            assertBool "excludes no-op ROLLBACK after implicit commit" (not (IntSet.member 6 deps1))
            sliceOut1 <- execMysqlOrFail "MySQL DROP TABLE slice" srv [] slice1
            assertEqual "slice reproduces committed count 1" out1 sliceOut1
        , testCase "RENAME TABLE skips TEMPORARY shadow while ALTER TABLE RENAME renames TEMPORARY" $ do
            let sqlRename =
                    BSC.unlines
                        [ "CREATE TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (10);"
                        , "CREATE TEMPORARY TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "RENAME TABLE r1 TO r2;"
                        , "SELECT a FROM r2;"
                        ]
                sqlAlterRename =
                    BSC.unlines
                        [ "CREATE TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (10);"
                        , "CREATE TEMPORARY TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "ALTER TABLE r1 RENAME TO r2;"
                        , "SELECT a FROM r2;"
                        ]
            outRen <- execMysqlOrFail "MySQL RENAME TABLE" srv [] sqlRename
            assertEqual "live mysqld RENAME TABLE renames permanent r1 -> 10" "10" outRen
            (parsedRen, _, depsRen, sliceRen) <- parseAndSlice MySQL sqlRename 7
            renFacts <- singleUnitFacts parsedRen 6
            assertBool
                "MySQL RENAME TABLE emits RenamePermanentRelation"
                (any (\case RenameOp _ RenamePermanentRelation {} -> True; _ -> False) (factOps renFacts))
            assertBool "retains permanent r1 DDL" (IntSet.member 1 depsRen)
            assertBool "retains permanent r1 INSERT" (IntSet.member 2 depsRen)
            assertBool "excludes temporary r1 DDL" (not (IntSet.member 3 depsRen))
            assertBool "excludes temporary r1 INSERT" (not (IntSet.member 4 depsRen))
            assertBool "excludes noise" (not (IntSet.member 5 depsRen))
            sliceOutRen <- execMysqlOrFail "MySQL RENAME TABLE slice" srv [] sliceRen
            assertEqual "slice reproduces permanent rename result" outRen sliceOutRen

            outAlt <- execMysqlOrFail "MySQL ALTER RENAME" srv [] sqlAlterRename
            assertEqual "live mysqld ALTER TABLE RENAME renames temporary r1 -> 20" "20" outAlt
            (_, _, depsAlt, sliceAlt) <- parseAndSlice MySQL sqlAlterRename 7
            assertBool "retains temporary r1 DDL" (IntSet.member 3 depsAlt)
            assertBool "retains temporary r1 INSERT" (IntSet.member 4 depsAlt)
            assertBool "excludes permanent r1 DDL" (not (IntSet.member 1 depsAlt))
            assertBool "excludes permanent r1 INSERT" (not (IntSet.member 2 depsAlt))
            sliceOutAlt <- execMysqlOrFail "MySQL ALTER RENAME slice" srv [] sliceAlt
            assertEqual "slice reproduces temporary alter rename result" outAlt sliceOutAlt
        , testCase "TEMPORARY tables are scoped by USE database and accessible qualified" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE DATABASE occam_sem_d1;"
                        , "CREATE DATABASE occam_sem_d2;"
                        , "USE occam_sem_d1;"
                        , "CREATE TEMPORARY TABLE st (a INT);"
                        , "INSERT INTO st VALUES (99);"
                        , "USE occam_sem_d2;"
                        , "CREATE TABLE st (a INT);"
                        , "INSERT INTO st VALUES (11);"
                        , "SELECT a FROM st;"
                        , "SELECT a FROM occam_sem_d1.st;"
                        ]
            outFull <- execMysqlOrFail "MySQL USE temp scope" srv ["occam_sem_d1", "occam_sem_d2"] sql
            assertEqual
                "live mysqld isolates d1 temp from d2 unqual and allows d1.st"
                ["11", "99"]
                (T.lines outFull)
            (_, _, depsUnqual, sliceUnqual) <- parseAndSlice MySQL sql 9
            assertBool
                "unqual SELECT in d2 retains d2 perm st"
                (IntSet.member 7 depsUnqual && IntSet.member 8 depsUnqual)
            assertBool
                "unqual SELECT in d2 excludes d1 temp st"
                (not (IntSet.member 4 depsUnqual || IntSet.member 5 depsUnqual))
            sliceOutUnqual <-
                execMysqlOrFail "MySQL USE d2 slice" srv ["occam_sem_d1", "occam_sem_d2"] sliceUnqual
            assertEqual "d2 slice matches 11" "11" sliceOutUnqual

            (_, _, depsQual, sliceQual) <- parseAndSlice MySQL sql 10
            assertBool
                "qualified SELECT d1.st retains d1 temp st"
                (IntSet.member 4 depsQual && IntSet.member 5 depsQual)
            sliceOutQual <-
                execMysqlOrFail "MySQL USE d1.st slice" srv ["occam_sem_d1", "occam_sem_d2"] sliceQual
            assertEqual "d1.st slice matches 99" "99" sliceOutQual
        ]

-- ---------------------------------------------------------------------------
-- 5. MariaDB 11.4 vs live mariadbd semantic alignment
-- ---------------------------------------------------------------------------

mariadbSemanticTests :: MysqlServer -> TestTree
mariadbSemanticTests srv =
    testGroup
        "MariaDB 11.4 vs mariadbd live semantic alignment"
        [ mysqlFamilyRollupLiveTest MariaDB srv
        , mysqlFamilyGeneratedLiveTest MariaDB srv
        , mysqlLikeTests MariaDB (Just srv)
        , mysqlMutationModifierTests MariaDB (Just srv)
        , mysqlFamilyNativeCascadeTriggerTests MariaDB srv
        , testCase "DROP TEMPORARY TABLE/SEQUENCE do not commit; CREATE TEMPORARY SEQUENCE commits" $ do
            let sqlDropTemp =
                    BSC.unlines
                        [ "CREATE TABLE base (a INT) ENGINE=InnoDB;"
                        , "CREATE TEMPORARY SEQUENCE tseq;"
                        , "BEGIN;"
                        , "INSERT INTO base VALUES (1);"
                        , "DROP TEMPORARY SEQUENCE tseq;"
                        , "ROLLBACK;"
                        , "SELECT COUNT(*) FROM base;"
                        ]
                sqlCreateTempSeq =
                    BSC.unlines
                        [ "CREATE TABLE base (a INT) ENGINE=InnoDB;"
                        , "BEGIN;"
                        , "INSERT INTO base VALUES (1);"
                        , "CREATE TEMPORARY SEQUENCE tseq;"
                        , "ROLLBACK;"
                        , "SELECT COUNT(*) FROM base;"
                        ]
            outDrop <- execMysqlOrFail "MariaDB DROP TEMPORARY SEQUENCE" srv [] sqlDropTemp
            assertEqual "live mariadbd does not commit on DROP TEMPORARY SEQUENCE" "0" outDrop
            (_, _, depsDrop, sliceDrop) <- parseAndSlice MariaDB sqlDropTemp 7
            assertBool "excludes DROP TEMPORARY SEQUENCE" (not (IntSet.member 5 depsDrop))
            sliceOutDrop <- execMysqlOrFail "MariaDB DROP TEMPORARY SEQUENCE slice" srv [] sliceDrop
            assertEqual "slice matches 0" outDrop sliceOutDrop

            outCreate <- execMysqlOrFail "MariaDB CREATE TEMPORARY SEQUENCE" srv [] sqlCreateTempSeq
            assertEqual "live mariadbd commits on CREATE TEMPORARY SEQUENCE" "1" outCreate
            (_, _, depsCreate, sliceCreate) <- parseAndSlice MariaDB sqlCreateTempSeq 6
            assertBool "retains INSERT committed by CREATE TEMPORARY SEQUENCE" (IntSet.member 3 depsCreate)
            assertBool "excludes no-op ROLLBACK after implicit commit" (not (IntSet.member 5 depsCreate))
            sliceOutCreate <- execMysqlOrFail "MariaDB CREATE TEMPORARY SEQUENCE slice" srv [] sliceCreate
            assertEqual "slice matches 1" outCreate sliceOutCreate
        , testCase "RENAME TABLE renames shadowing TEMPORARY table (diverging from MySQL)" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (10);"
                        , "CREATE TEMPORARY TABLE r1 (a INT);"
                        , "INSERT INTO r1 VALUES (20);"
                        , "CREATE TABLE noise (z INT);"
                        , "RENAME TABLE r1 TO r2;"
                        , "SELECT a FROM r2;"
                        ]
            outFull <- execMysqlOrFail "MariaDB RENAME TABLE" srv [] sql
            assertEqual "live mariadbd RENAME TABLE renames temporary r1 -> 20" "20" outFull
            (parsed, _, deps, sliceSql) <- parseAndSlice MariaDB sql 7
            renFacts <- singleUnitFacts parsed 6
            assertBool
                "MariaDB RENAME TABLE emits RenameRelation (not RenamePermanentRelation)"
                (any (\case RenameOp _ RenameRelation {} -> True; _ -> False) (factOps renFacts))
            assertBool "retains temporary r1 DDL" (IntSet.member 3 deps)
            assertBool "retains temporary r1 INSERT" (IntSet.member 4 deps)
            assertBool "excludes permanent r1 DDL" (not (IntSet.member 1 deps))
            assertBool "excludes permanent r1 INSERT" (not (IntSet.member 2 deps))
            assertBool "excludes noise" (not (IntSet.member 5 deps))
            sliceOut <- execMysqlOrFail "MariaDB RENAME TABLE slice" srv [] sliceSql
            assertEqual "slice reproduces MariaDB temporary rename result" outFull sliceOut
        , testCase "TEMPORARY tables are scoped by USE database and accessible qualified" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE DATABASE occam_sem_d1;"
                        , "CREATE DATABASE occam_sem_d2;"
                        , "USE occam_sem_d1;"
                        , "CREATE TEMPORARY TABLE st (a INT);"
                        , "INSERT INTO st VALUES (99);"
                        , "USE occam_sem_d2;"
                        , "SELECT a FROM occam_sem_d1.st;"
                        ]
            outFull <- execMysqlOrFail "MariaDB qualified temp" srv ["occam_sem_d1", "occam_sem_d2"] sql
            assertEqual "live mariadbd reads d1.st after USE d2" "99" outFull
            (_, _, deps, sliceSql) <- parseAndSlice MariaDB sql 7
            assertBool "retains d1 temp DDL and INSERT" (IntSet.member 4 deps && IntSet.member 5 deps)
            sliceOut <-
                execMysqlOrFail "MariaDB qualified temp slice" srv ["occam_sem_d1", "occam_sem_d2"] sliceSql
            assertEqual "slice reads 99" outFull sliceOut
        ]

-- ---------------------------------------------------------------------------
-- 6. ClickHouse 26.8 vs live clickhouse local semantic alignment
-- ---------------------------------------------------------------------------

-- The second match and its rows appear after the Merge table is declared.
clickhouseMergeLiveSQL :: ByteString
clickhouseMergeLiveSQL =
    BSC.unlines
        [ "CREATE DATABASE occam_merge;"
        , "CREATE TABLE occam_merge.part_a(x Int32) ENGINE=Memory;"
        , "INSERT INTO occam_merge.part_a VALUES (1);"
        , "CREATE TABLE occam_merge.union_t(x Int32) ENGINE=Merge('occam_merge','^part_');"
        , "CREATE TABLE occam_merge.part_b(x Int32) ENGINE=Memory;"
        , "INSERT INTO occam_merge.part_b VALUES (2);"
        , "INSERT INTO occam_merge.part_a VALUES (3);"
        , "SELECT x FROM occam_merge.union_t ORDER BY x;"
        ]

clickhouseMergeModelTests :: TestTree
clickhouseMergeModelTests =
    testGroup
        "ClickHouse Merge dependency model"
        [ testCase "dynamic Merge inputs and writes survive both sides of declaration" $ do
            (parsed, graph, deps, _) <- parseAndSlice ClickHouse clickhouseMergeLiveSQL 8
            facts <- singleUnitFacts parsed 4
            assertEqual
                "one explicit fence for runtime input matching"
                [(GlobalScope, UnmodeledMergeEngineSourcesBarrier)]
                [(barrierScope b, barrierReason b) | b <- factBarriers facts]
            assertEqual
                "the table definition remains modeled"
                1
                (length [() | DefineTableOp _ <- factOps facts])
            assertBool "all matching source definitions and writes stay" (all (`IntSet.member` deps) [1 .. 7])
            assertEqual "no syntax fallback" 1 (graphBarrierActions graph)
        , testCase "MergeTree and Memory engine identifiers do not fence" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE side(x Int32) ENGINE=Memory;"
                        , "CREATE TABLE t(x Int32) ENGINE=MergeTree ORDER BY x;"
                        , "INSERT INTO t VALUES (1);"
                        , "SELECT x FROM t;"
                        ]
            (_, graph, deps, _) <- parseAndSlice ClickHouse sql 4
            assertEqual "no engine fences" 0 (graphBarrierActions graph)
            assertBool "the unrelated table can be dropped" (not (IntSet.member 1 deps))
        , testCase "quoted Merge engine identifies the same storage engine" $ do
            let sql = "CREATE TABLE t(x Int32) ENGINE = /* engine */ `Merge`('d','^part_');"
            (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
            facts <- singleUnitFacts parsed 1
            assertEqual
                "fence the actual engine name"
                [UnmodeledMergeEngineSourcesBarrier]
                (map barrierReason (factBarriers facts))
        ]

clickhouseIntervalOperandModelTest :: TestTree
clickhouseIntervalOperandModelTest =
    testCase "ClickHouse INTERVAL reads nested subscript, cast, and arithmetic columns" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE src(a Array(Int32),idx UInt64,n Int32) ENGINE=Memory;"
                    , "INSERT INTO src VALUES ([3,6],1,1);"
                    , "ALTER TABLE src UPDATE idx=2 WHERE 1 SETTINGS mutations_sync=2;"
                    , "CREATE TABLE noise(v Int32) ENGINE=Memory;"
                    , "SELECT toDate('2025-01-01') + INTERVAL abs(a[idx] + n::Int32) + 1 DD AS shifted FROM src;"
                    ]
        (parsed, graph, deps, _) <- parseAndSlice ClickHouse sql 5
        assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
        assertBool "no global fence substitutes for precise reads" (not (graphHasGlobalBarrier graph))
        facts <- singleUnitFacts parsed 5
        assertEqual
            "operand columns only, not the interval unit or output alias"
            [Set.fromList [Ident "a", Ident "idx", Ident "n"]]
            [Set.fromList (readColumns r) | ReadOp r <- factOps facts]
        assertBool "subscript-changing update is kept" (IntSet.member 3 deps)
        assertBool "unrelated table is removed" (not (IntSet.member 4 deps))

clickhouseLimitTiesViewSQL :: ByteString
clickhouseLimitTiesViewSQL =
    BSC.unlines
        [ "CREATE TABLE src(p UInt64,k UInt64) ENGINE=Memory;"
        , "INSERT INTO src VALUES (10,1),(20,1),(30,2);"
        , "CREATE TABLE cfg(k UInt64,n UInt64) ENGINE=Memory;"
        , "INSERT INTO cfg VALUES (1,0);"
        , "CREATE VIEW v AS SELECT p,if(k=1,CAST((SELECT max(n) FROM cfg) AS UInt64),k) AS score FROM src ORDER BY score LIMIT 1 WITH TIES;"
        , "ALTER TABLE cfg UPDATE n=3 WHERE k=1 SETTINGS mutations_sync=2;"
        , "CREATE TABLE noise(z UInt64) ENGINE=Memory;"
        , "SELECT p FROM v ORDER BY p;"
        ]

clickhouseLimitTiesModelTests :: TestTree
clickhouseLimitTiesModelTests =
    testGroup
        "ClickHouse LIMIT WITH TIES dependencies"
        [ testCase "a view's unprojected sort alias keeps its source update" $ do
            (parsed, _, deps, _) <- parseAndSlice ClickHouse clickhouseLimitTiesViewSQL 8
            assertBool "every unit parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "retain the update that changes peer selection" (IntSet.member 6 deps)
            assertBool "exclude unrelated table" (not (IntSet.member 7 deps))
            facts <- singleUnitFacts parsed 5
            case [view | DefineViewOp view <- factOps facts] of
                [view] -> do
                    assertEqual "no plain view lineage" [] (viewColumnLineage view)
                    assertBool
                        "sort alias uses cfg"
                        (any ((== "cfg") . nameText . nameRefName . readSource) (viewSources view))
                other -> assertFailure (show other)
        , testCase "a dynamic global tie count keeps its source update" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE cfg(n UInt64) ENGINE=Memory;"
                        , "INSERT INTO cfg VALUES (1);"
                        , "ALTER TABLE cfg UPDATE n=4 WHERE n=1 SETTINGS mutations_sync=2;"
                        , "CREATE TABLE noise(z UInt64) ENGINE=Memory;"
                        , "SELECT number%3 k FROM numbers(7) ORDER BY k LIMIT CAST((SELECT max(n) FROM cfg) AS UInt64) WITH TIES;"
                        ]
            (parsed, _, deps, _) <- parseAndSlice ClickHouse sql 5
            assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
            assertBool "retain tied-limit count source update" (IntSet.member 3 deps)
            assertBool "discard unrelated table" (not (IntSet.member 4 deps))
        ]

clickhouseOrderFillCases :: [(String, [ByteString], T.Text)]
clickhouseOrderFillCases =
    [ ("ties and pagination", [fill <> " LIMIT 3 OFFSET 1;"], "0\t9\n1\t0\n2\t8")
    ,
        ( "ordinary view"
        , ["CREATE VIEW filled AS " <> fill <> ";", "SELECT k,p FROM filled ORDER BY k,p;"]
        , allRows
        )
    ,
        ( "CTAS"
        , ["CREATE TABLE filled ENGINE=Memory AS " <> fill <> ";", "SELECT k,p FROM filled ORDER BY k,p;"]
        , allRows
        )
    ,
        ( "empty nested input"
        , ["SELECT count(*) FROM (" <> input <> " WHERE 0" <> sorting <> ") nested;"]
        , "4"
        )
    ]
    where
        input = "SELECT k,p FROM src"
        sorting = " ORDER BY k WITH FILL FROM 0 TO CAST((SELECT max(n) FROM bounds) AS UInt64) STEP 1, p"
        fill = input <> sorting
        allRows = "0\t7\n0\t9\n1\t0\n2\t8\n3\t0"

clickhouseOrderFillSetup :: [ByteString]
clickhouseOrderFillSetup =
    [ "CREATE TABLE src(k UInt64,p UInt64) ENGINE=Memory;"
    , "INSERT INTO src VALUES (0,9),(0,7),(2,8);"
    , "CREATE TABLE bounds(n UInt64) ENGINE=Memory;"
    , "INSERT INTO bounds VALUES (4);"
    , "CREATE TABLE noise(z UInt64) ENGINE=Memory;"
    ]

clickhouseOrderFillModelTests :: TestTree
clickhouseOrderFillModelTests =
    testGroup
        "ClickHouse ORDER BY WITH FILL dependencies"
        ( testCase
            "EXISTS with FILL is a data read, not a plain row-existence shortcut"
            ( do
                let sql =
                        "CREATE TABLE src(k UInt64) ENGINE=Memory; SELECT EXISTS (SELECT 1 FROM src ORDER BY k WITH FILL FROM 0 TO 3);"
                (parsed, _, _, _) <- parseAndSlice ClickHouse sql 2
                facts <- singleUnitFacts parsed 2
                assertEqual "empty input can still produce rows" [ReadData] [readMode r | ReadOp r <- factOps facts]
            )
            : [ testCase scenario $ do
                    let sql = BSC.unlines (clickhouseOrderFillSetup ++ stmts)
                        root = length clickhouseOrderFillSetup + length stmts
                    (parsed, _, deps, _) <- parseAndSlice ClickHouse sql root
                    assertBool "every unit parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "keep fill bound's insert" (IntSet.member 4 deps)
                    assertBool "leave out unrelated table" (not (IntSet.member 5 deps))
                    when (scenario == "ordinary view") do
                        facts <- singleUnitFacts parsed 6
                        case [v | DefineViewOp v <- factOps facts] of
                            [view] -> do
                                assertEqual "synthesized values do not have plain column lineage" [] (viewColumnLineage view)
                                assertBool "view retains bound source" (any readsBounds (viewSources view))
                            other -> assertFailure (show other)
              | (scenario, stmts, _) <- clickhouseOrderFillCases
              ]
        )
    where
        readsBounds = (== "bounds") . nameText . nameRefName . readSource

clickhouseGroupedViewSQL :: ByteString -> ByteString
clickhouseGroupedViewSQL key =
    BSC.unlines
        [ "CREATE TABLE src(p UInt64,k UInt64) ENGINE=Memory;"
        , "INSERT INTO src VALUES (1,1),(2,2),(3,2);"
        , "CREATE VIEW v AS SELECT k+1 AS g, count(*) AS n FROM src GROUP BY " <> key <> " WITH CUBE;"
        , "ALTER TABLE src UPDATE k=2 WHERE p=1 SETTINGS mutations_sync=2;"
        , "CREATE TABLE noise(z UInt64) ENGINE=Memory;"
        , "SELECT n FROM v ORDER BY n;"
        ]

clickhouseGroupModifiersModelTests :: TestTree
clickhouseGroupModifiersModelTests =
    testGroup
        "ClickHouse GROUP BY modifiers dependencies"
        [ testCase "subtotal views retain unprojected ordinal/alias keys" $
            forM_ ["1", "g"] \key -> do
                (parsed, graph, deps, _) <- parseAndSlice ClickHouse (clickhouseGroupedViewSQL key) 6
                assertBool "all units parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "no global barrier" (not (graphHasGlobalBarrier graph))
                assertBool "grouping key update changes the number of groups" (IntSet.member 4 deps)
                assertBool "leave out unrelated table" (not (IntSet.member 5 deps))
                facts <- singleUnitFacts parsed 3
                case [view | DefineViewOp view <- factOps facts] of
                    [view] -> do
                        assertEqual "plain value lineage is insufficient" [] (viewColumnLineage view)
                        assertBool
                            "view still reads the underlying key"
                            (any (elem (Ident "k") . readColumns) (viewSources view))
                    other -> assertFailure (show other)
        , testCase "grouping expansion is not classified as simple count or existence" $
            forM_
                [ "SELECT count(*) FROM src GROUP BY ALL WITH ROLLUP;"
                , "SELECT EXISTS (SELECT 1 FROM src GROUP BY k WITH CUBE);"
                ]
                \query -> do
                    let sql = "CREATE TABLE src(k UInt64) ENGINE=Memory; " <> query
                    (parsed, _, _, _) <- parseAndSlice ClickHouse sql 2
                    facts <- singleUnitFacts parsed 2
                    assertEqual
                        "do not derive nonemptiness/cardinality from the read mode"
                        [ReadData]
                        [readMode r | ReadOp r <- factOps facts]
        ]

clickhouseJoinStrictnessSetup :: [ByteString]
clickhouseJoinStrictnessSetup =
    [ "CREATE TABLE a (id UInt8, p UInt8) ENGINE=MergeTree ORDER BY tuple();"
    , "CREATE TABLE b (id UInt8, z UInt8) ENGINE=MergeTree ORDER BY tuple();"
    , "INSERT INTO a VALUES (1,11),(2,12),(4,14);"
    , "INSERT INTO b VALUES (1,21),(1,21),(3,23),(5,25);"
    ]

clickhouseJoinStrictnessCases :: [(String, [ByteString], ByteString, ByteString, T.Text, T.Text)]
clickhouseJoinStrictnessCases =
    [
        ( "LEFT SEMI reads an unprojected right key"
        , []
        , "ALTER TABLE b UPDATE id=2 WHERE z=23 SETTINGS mutations_sync=2;"
        , "SELECT a.p FROM a LEFT SEMI JOIN b USING(id) ORDER BY a.p;"
        , "11\n12"
        , "11"
        )
    ,
        ( "RIGHT ANTI view reads an unprojected left key"
        , ["CREATE VIEW unmatched AS SELECT b.z AS z,a.p AS other FROM a RIGHT ANTI JOIN b USING(id);"]
        , "ALTER TABLE a UPDATE id=3 WHERE p=12 SETTINGS mutations_sync=2;"
        , "SELECT z FROM unmatched ORDER BY z;"
        , "25"
        , "23\n25"
        )
    ,
        ( "a left-side comma input supplies the match key"
        , ["CREATE TABLE bridge(d UInt8) ENGINE=Memory;", "INSERT INTO bridge VALUES (9);"]
        , "ALTER TABLE a UPDATE id=3 WHERE p=12 SETTINGS mutations_sync=2;"
        , "SELECT a.p FROM a, bridge LEFT SEMI JOIN b USING(id) ORDER BY a.p;"
        , "11\n12"
        , "11"
        )
    ,
        ( "LEFT ANY retains a lookup-value update without changing its key"
        , []
        , "ALTER TABLE b UPDATE z=42 WHERE id=1 SETTINGS mutations_sync=2;"
        , "SELECT b.z FROM a ANY LEFT JOIN b ON a.id=b.id WHERE a.id=1 ORDER BY b.z SETTINGS join_algorithm='hash', max_threads=1;"
        , "42"
        , "21"
        )
    ]

clickhouseJoinStrictnessScript :: [ByteString] -> [ByteString] -> ByteString -> [ByteString]
clickhouseJoinStrictnessScript pre mutations root =
    clickhouseJoinStrictnessSetup
        ++ pre
        ++ mutations
        ++ ["CREATE TABLE noise(z Int32) ENGINE=Memory;", root]

clickhouseJoinStrictnessModelTests :: TestTree
clickhouseJoinStrictnessModelTests =
    testGroup
        "ClickHouse JOIN strictness dependencies"
        ( [ testCase scenario $ do
                let stmts = clickhouseJoinStrictnessScript pre [mutation] root
                    mutationIdx = length clickhouseJoinStrictnessSetup + length pre + 1
                (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
                assertBool "every unit parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "no global fence masks the dependencies" (not (graphHasGlobalBarrier graph))
                assertBool "keeps the match-changing update" (IntSet.member mutationIdx deps)
                assertBool "drops unrelated DDL" (not (IntSet.member (mutationIdx + 1) deps))
          | (scenario, pre, mutation, root, _, _) <- clickhouseJoinStrictnessCases
          ]
            ++ [ testCase "an explicit alias list does not hide ClickHouse physical reads" $ do
                    let sql = "SELECT l.p FROM a AS l(id,p) ANY LEFT JOIN b ON l.id=b.id;"
                    (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
                    facts <- singleUnitFacts parsed 1
                    assertEqual
                        "physical reads stay named"
                        (Map.fromList [("a", Set.fromList [Ident "id", Ident "p"]), ("b", Set.singleton (Ident "id"))])
                        ( Map.fromList
                            [(nameText (nameRefName (readSource r)), Set.fromList (readColumns r)) | ReadOp r <- factOps facts]
                        )
               , testCase "USING reads its key inputs but not following comma or outer siblings"
                    $ forM_
                        [ "SELECT noise.z,a.p,b.z FROM a LEFT SEMI JOIN b USING(id), noise;"
                        , "SELECT noise.z,q.p,q.z FROM noise CROSS JOIN (SELECT a.p,b.z FROM a LEFT SEMI JOIN b USING(id)) q;"
                        ]
                    $ \sql -> do
                        (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
                        facts <- singleUnitFacts parsed 1
                        assertEqual
                            "scoped reads by table"
                            ( Map.fromList
                                [ ("a", Set.fromList [Ident "id", Ident "p"])
                                , ("b", Set.fromList [Ident "id", Ident "z"])
                                , ("noise", Set.singleton (Ident "z"))
                                ]
                            )
                            ( Map.fromList
                                [(nameText (nameRefName (readSource r)), Set.fromList (readColumns r)) | ReadOp r <- factOps facts]
                            )
               ]
        )

clickhousePasteSetup :: [ByteString]
clickhousePasteSetup =
    [ "CREATE TABLE lsrc (lk UInt8, p UInt8) ENGINE=MergeTree ORDER BY tuple();"
    , "CREATE TABLE rsrc (rk UInt8, z UInt8) ENGINE=MergeTree ORDER BY tuple();"
    , "INSERT INTO lsrc VALUES (1,11),(2,12),(4,14);"
    , "INSERT INTO rsrc VALUES (1,20),(2,21);"
    ]

clickhousePastePair :: ByteString
clickhousePastePair =
    "SELECT l.p AS p,r.z AS z FROM (SELECT p FROM lsrc ORDER BY lk LIMIT 3) l PASTE JOIN "

clickhousePasteNoise :: ByteString
clickhousePasteNoise = "CREATE TABLE noise (z UInt8) ENGINE=Memory;"

clickhousePasteCases :: [(String, [ByteString], ByteString, T.Text, T.Text)]
clickhousePasteCases =
    [
        ( "inline source order"
        , []
        , clickhousePastePair <> "(SELECT z FROM rsrc ORDER BY rk LIMIT 2) r" <> tailSql
        , after
        , before
        )
    ,
        ( "stored view containing PASTE"
        , ["CREATE VIEW paired AS " <> clickhousePastePair <> "(SELECT z FROM rsrc ORDER BY rk LIMIT 2) r;"]
        , "SELECT p,z FROM paired" <> tailSql
        , after
        , before
        )
    ,
        ( "ordinary view feeding PASTE"
        , ["CREATE VIEW ranked AS SELECT z FROM rsrc ORDER BY rk LIMIT 2;"]
        , clickhousePastePair <> "ranked r" <> tailSql
        , after
        , before
        )
    ,
        ( "CTE feeding PASTE"
        , []
        , "WITH r AS (SELECT z FROM rsrc ORDER BY rk LIMIT 2) " <> clickhousePastePair <> "r" <> tailSql
        , after
        , before
        )
    ]
    where
        tailSql = " ORDER BY p SETTINGS max_threads=1;"
        after = "11\t21\n12\t20"
        before = "11\t20\n12\t21"

clickhousePasteMutation :: ByteString
clickhousePasteMutation = "ALTER TABLE rsrc UPDATE rk=3 WHERE z=20 SETTINGS mutations_sync=2;"

clickhousePasteDedupSetup :: [ByteString]
clickhousePasteDedupSetup =
    [ "CREATE TABLE lt (id UInt8,p UInt8) ENGINE=MergeTree ORDER BY id;"
    , "CREATE TABLE rt (id UInt8,z UInt8) ENGINE=Memory;"
    , "INSERT INTO lt VALUES (1,11),(1,11),(2,12);"
    , "INSERT INTO rt VALUES (1,21),(2,22),(3,23);"
    , "CREATE VIEW paired AS SELECT a.p AS p,b.z AS z FROM (SELECT p FROM lt ORDER BY id) a PASTE JOIN (SELECT z FROM rt ORDER BY id) b;"
    ]

clickhousePasteDedupQuery :: ByteString
clickhousePasteDedupQuery = "SELECT p,z FROM paired ORDER BY z SETTINGS max_threads=1;"

clickhousePasteNamespaceScript :: [ByteString]
clickhousePasteNamespaceScript =
    [ "CREATE DATABASE old_ns;"
    , "CREATE DATABASE new_ns;"
    , "CREATE TABLE old_ns.x (k UInt8) ENGINE=Memory;"
    , "CREATE TABLE new_ns.x (k UInt8) ENGINE=Memory;"
    , "INSERT INTO old_ns.x VALUES (4),(5);"
    , "INSERT INTO new_ns.x VALUES (7),(8);"
    , "USE old_ns;"
    , "CREATE VIEW v AS SELECT k FROM x ORDER BY k;"
    , "USE new_ns;"
    , "CREATE TABLE r (z UInt8) ENGINE=Memory;"
    , "INSERT INTO r VALUES (21),(22);"
    , "SELECT l.k,r.z FROM old_ns.v l PASTE JOIN (SELECT z FROM r ORDER BY z) r ORDER BY l.k SETTINGS max_threads=1;"
    ]

clickhouseOptimizeDedupScript :: [ByteString] -> ByteString -> [ByteString]
clickhouseOptimizeDedupScript omitted tailSql =
    filter
        (`notElem` omitted)
        [ "CREATE TABLE t (p UInt8,q UInt8,k UInt8,g UInt8,payload UInt8) ENGINE=MergeTree PARTITION BY (p,q) ORDER BY k SETTINGS enable_block_number_column=1,enable_block_offset_column=1;"
        , "INSERT INTO t VALUES (1,1,1,5,10),(1,1,1,5,20),(1,2,1,5,30),(1,2,1,6,40);"
        , clickhouseDedupUpdate
        , "CREATE TABLE cfg(pick UInt8) ENGINE=Memory;"
        , "INSERT INTO cfg VALUES (1);"
        , clickhouseDedupPartitionInput
        , "CREATE TABLE unrelated(z UInt8) ENGINE=Memory;"
        , "INSERT INTO unrelated VALUES (99);"
        , "CREATE VIEW v AS SELECT p,q FROM t;"
        , clickhouseDedupOptimize tailSql
        , "SELECT p,q,count() FROM v GROUP BY p,q ORDER BY p,q;"
        ]

clickhouseDedupUpdate, clickhouseDedupPartitionInput :: ByteString
clickhouseDedupUpdate = "UPDATE t SET g=5 WHERE q=2 AND payload=40;"
clickhouseDedupPartitionInput = "INSERT INTO cfg VALUES (2);"

clickhouseDedupOptimize :: ByteString -> ByteString
clickhouseDedupOptimize tailSql =
    "OPTIMIZE TABLE t PARTITION tuple(1,(SELECT max(pick) FROM cfg)) FINAL DEDUPLICATE"
        <> tailSql
        <> ";"

clickhouseOptimizeDedupModelTests :: TestTree
clickhouseOptimizeDedupModelTests =
    testCase
        "ClickHouse OPTIMIZE DEDUPLICATE BY retains the partition source and row-removing operation through a view"
        $ forM_
            [ " BY p,q,k,g"
            , " BY * EXCEPT payload"
            , " BY COLUMNS('^(p|q|k|g|payload)$') EXCEPT STRICT payload"
            , ""
            ]
        $ \tailSql -> do
            let stmts = clickhouseOptimizeDedupScript [] tailSql
            (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
            assertEqual
                "all statements parse"
                (replicate (length stmts) Nothing)
                (map unitParseError (parsedUnits parsed))
            assertBool "not a global fallback" (not (graphHasGlobalBarrier graph))
            assertEqual
                "keeps both sources and OPTIMIZE through the already-defined view, omits unrelated writes"
                (IntSet.fromList [1, 2, 3, 4, 5, 6, 9, 10, 11])
                deps
            facts <- singleUnitFacts parsed 10
            case [w | WriteDataOp w <- factOps facts] of
                [write] -> do
                    assertEqual "not a full deletion" (DeleteWrite DeleteFilteredRows) (dataWriteKind write)
                    assertEqual
                        "reads the whole target (including survivor values) and the dynamic partition selector"
                        [("t", ReadData, []), ("cfg", ReadData, [Ident "pick"])]
                        [(nameText (nameRefName (readSource r)), readMode r, readColumns r) | r <- dataWriteReads write]
                    case factBarriers facts of
                        [barrier] -> do
                            assertEqual
                                "existing relation-scoped storage fence"
                                (RelationScope (dataWriteTarget write))
                                (barrierScope barrier)
                            assertEqual "existing storage barrier kind" UnknownAlterBarrier (barrierReason barrier)
                        other -> assertFailure (show other)
                other -> assertFailure (show other)

clickhouseOptimizeClusterModelTests :: TestTree
clickhouseOptimizeClusterModelTests =
    testCase
        "ClickHouse OPTIMIZE DEDUPLICATE BY leaves legacy distributed DEDUPLICATE unmodeled as a local write"
        $ do
            let sql = "OPTIMIZE TABLE t ON CLUSTER sample_cluster FINAL DEDUPLICATE;"
            (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
            assertEqual
                "legacy distributed syntax still parses"
                [Nothing]
                (map unitParseError (parsedUnits parsed))
            facts <- singleUnitFacts parsed 1
            case factOps facts of
                [ReadOp rd] -> do
                    assertEqual
                        "whole target is still read"
                        ("t", ReadData, [])
                        (nameText (nameRefName (readSource rd)), readMode rd, readColumns rd)
                    assertEqual
                        "legacy relation fence is retained"
                        [RelationScope (readSource rd)]
                        (map barrierScope (factBarriers facts))
                other -> assertFailure ("expected legacy read, not a local deletion: " <> show other)

clickhouseCollationScript :: Bool -> ByteString -> [ByteString]
clickhouseCollationScript mutation locale =
    [ "CREATE TABLE words(id UInt8, label String) ENGINE=MergeTree ORDER BY id SETTINGS enable_block_number_column=1,enable_block_offset_column=1;"
    , "INSERT INTO words VALUES (2,'z'),(3,'zz');"
    ]
        ++ ["UPDATE words SET label='" <> encodeUtf8 "ä" <> "' WHERE id=3;" | mutation]
        ++ [ "CREATE TABLE unrelated(x UInt8) ENGINE=Memory;"
           , "CREATE VIEW chosen AS SELECT id,label AS sort_key FROM words ORDER BY sort_key ASC NULLS LAST"
                <> locale
                <> " LIMIT 1;"
           , "SELECT id FROM chosen ORDER BY id;"
           ]

clickhouseOffsetFetchViewScript :: [ByteString]
clickhouseOffsetFetchViewScript =
    [ "CREATE TABLE src(id UInt8, rank UInt8) ENGINE=MergeTree ORDER BY id SETTINGS enable_block_number_column=1,enable_block_offset_column=1;"
    , "INSERT INTO src VALUES (1,1),(2,2),(3,3),(4,4);"
    , "CREATE TABLE skips(o UInt8) ENGINE=Memory;"
    , "INSERT INTO skips VALUES (0);"
    , "CREATE TABLE caps(n UInt8) ENGINE=Memory;"
    , "INSERT INTO caps VALUES (1);"
    , "CREATE TABLE unrelated(z UInt8) ENGINE=Memory;"
    , "CREATE VIEW paged AS SELECT id,rank AS page_key FROM src ORDER BY page_key OFFSET (SELECT max(o) FROM skips) ROWS FETCH NEXT (SELECT max(n) FROM caps) ROWS ONLY;"
    , "UPDATE src SET rank=0 WHERE id=4;"
    , "INSERT INTO skips VALUES (1);"
    , "INSERT INTO caps VALUES (2);"
    , "SELECT id FROM paged ORDER BY id;"
    ]

clickhouseOffsetFetchModelTests :: TestTree
clickhouseOffsetFetchModelTests =
    testCase "ClickHouse OFFSET FETCH preserves ordering and both live bounds through a view" $ do
        let stmts = clickhouseOffsetFetchViewScript
        (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
        assertEqual
            "all statements parse"
            (replicate (length stmts) Nothing)
            (map unitParseError (parsedUnits parsed))
        assertBool "no new global barrier" (not (graphHasGlobalBarrier graph))
        assertEqual
            "keeps live ordering and later writes to both bounds, omits unrelated table"
            (IntSet.fromList ([1 .. 6] ++ [8 .. 12]))
            deps
        facts <- singleUnitFacts parsed 8
        case [v | DefineViewOp v <- factOps facts] of
            [view] -> assertEqual "does not narrow to id and lose sort alias inputs" [] (viewColumnLineage view)
            other -> assertFailure (show other)

clickhouseTypedParameterModelTests :: TestTree
clickhouseTypedParameterModelTests =
    testGroup
        "ClickHouse typed query parameters"
        [ testCase "typed value filters do not add invented relation or column reads" $ do
            let script =
                    BSC.unlines
                        [ "CREATE TABLE t(k UInt8,v UInt8) ENGINE=Memory;"
                        , "INSERT INTO t VALUES(1,10),(2,20);"
                        , "CREATE TABLE noise(n UInt8) ENGINE=Memory;"
                        , "SELECT v FROM t WHERE k={x:UInt8};"
                        ]
            (parsed, graph, deps, _) <- parseAndSlice ClickHouse script 4
            assertEqual "parsed" (replicate 4 Nothing) (map unitParseError (parsedUnits parsed))
            assertBool "no global fallback for an externally bound value" (not (graphHasGlobalBarrier graph))
            assertEqual "only statement inputs kept" (IntSet.fromList [1, 2, 4]) deps
            facts <- singleUnitFacts parsed 4
            let inputColumns = [readColumns r | ReadOp r <- factOps facts, readMode r == ReadData]
            case inputColumns of
                [cols] ->
                    assertBool
                        "one source with only its actual columns"
                        (length cols == 2 && all (`elem` cols) [Ident "v", Ident "k"])
                other -> assertFailure (show other)
        , testCase "existing session effect conservatively keeps SET param_ before the consumer" $ do
            let script = "SET param_x='2'; SELECT {x:UInt8};"
            (parsed, graph, deps, _) <- parseAndSlice ClickHouse script 2
            assertEqual "parsed" [Nothing, Nothing] (map unitParseError (parsedUnits parsed))
            assertBool "existing session effect remains conservative" (graphHasGlobalBarrier graph)
            assertEqual "binding and consumer both survive" (IntSet.fromList [1, 2]) deps
        ]

clickhouseCollationModelTests :: TestTree
clickhouseCollationModelTests =
    testCase "ClickHouse ORDER BY COLLATE retains view sort-key writes without inventing a locale read" $ do
        let stmts = clickhouseCollationScript True " COLLATE 'de'"
        (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
        assertEqual
            "all statements parse"
            (replicate (length stmts) Nothing)
            (map unitParseError (parsedUnits parsed))
        assertBool "no global fallback" (not (graphHasGlobalBarrier graph))
        assertEqual
            "keeps sort-key-only UPDATE and omits unrelated table"
            (IntSet.fromList [1, 2, 3, 5, 6])
            deps
        facts <- singleUnitFacts parsed 5
        case [v | DefineViewOp v <- factOps facts] of
            [definition] -> do
                assertEqual
                    "keeps the complete source reads, not narrow view lineage"
                    []
                    (viewColumnLineage definition)
                case map readColumns (viewSources definition) of
                    [columns] -> do
                        assertBool "underlying alias input is still read" (Ident "label" `elem` columns)
                        assertBool "locale is not read" (Ident "de" `notElem` columns)
                    other -> assertFailure (show other)
            other -> assertFailure (show other)

clickhouseLightweightDmlScript :: [ByteString]
clickhouseLightweightDmlScript =
    [ "CREATE TABLE target(p UInt8, q UInt8, id UInt8, v Int32) ENGINE=MergeTree PARTITION BY (p,q) ORDER BY id SETTINGS enable_block_number_column=1,enable_block_offset_column=1;"
    , "INSERT INTO target VALUES (1,1,1,10),(1,1,2,11),(1,2,1,20),(1,2,2,21),(2,2,1,30),(2,2,2,31);"
    , "CREATE TABLE cfg(k UInt8) ENGINE=Memory;"
    , "INSERT INTO cfg VALUES (1);"
    , "INSERT INTO cfg VALUES (2);"
    , "CREATE TABLE picked(k UInt8) ENGINE=Memory;"
    , "INSERT INTO picked VALUES (1);"
    , "INSERT INTO picked VALUES (2);"
    , "CREATE TABLE unrelated(z UInt8) ENGINE=Memory;"
    , "UPDATE target SET v=v+100 IN PARTITION tuple(1,(SELECT max(k) FROM cfg)) WHERE id=(SELECT max(k) FROM picked);"
    , "DELETE FROM target IN PARTITION tuple(2,(SELECT max(k) FROM cfg)) WHERE id=(SELECT max(k) FROM picked) SETTINGS lightweight_deletes_sync=2;"
    , "SELECT p,q,id,v FROM target ORDER BY p,q,id;"
    ]

clickhouseLightweightDmlModelTests :: TestTree
clickhouseLightweightDmlModelTests =
    testGroup
        "ClickHouse lightweight DML dependencies"
        [ testCase "partition expressions and predicates contribute independent reads to filtered writes" $ do
            let stmts = clickhouseLightweightDmlScript
            (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
            assertEqual
                "all statements parse"
                (replicate (length stmts) Nothing)
                (map unitParseError (parsedUnits parsed))
            assertBool "no global fallback" (not (graphHasGlobalBarrier graph))
            assertEqual
                "keeps both partition and predicate inserts, omits unrelated table"
                (IntSet.fromList [1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12])
                deps
            forM_ [(10, UpdateWrite UpdateFilteredRows), (11, DeleteWrite DeleteFilteredRows)] $ \(idx, scope) -> do
                facts <- singleUnitFacts parsed idx
                case [w | WriteDataOp w <- factOps facts] of
                    [write] -> do
                        assertEqual "write kind" scope (dataWriteKind write)
                        assertEqual
                            "write is on the target relation"
                            "target"
                            (nameText (nameRefName (dataWriteTarget write)))
                        forM_ ["cfg", "picked"] $ \name ->
                            assertBool "native selector relation contributes to write dependencies" $
                                any
                                    (\r -> nameText (nameRefName (readSource r)) == name && readColumns r == [Ident "k"])
                                    (dataWriteReads write)
                    other -> assertFailure (show other)
        , testCase "a constant predicate on one partition is not a full-relation overwrite" $ do
            forM_
                [ ("UPDATE t SET v=7 IN PARTITION 1 WHERE 1;", UpdateWrite UpdateFilteredRows)
                , ("DELETE FROM t IN PARTITION ID '1' WHERE 1;", DeleteWrite DeleteFilteredRows)
                ]
                $ \(sql, scope) -> do
                    (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
                    facts <- singleUnitFacts parsed 1
                    assertEqual
                        "filtered write even with WHERE 1"
                        [scope]
                        [dataWriteKind w | WriteDataOp w <- factOps facts]
        ]

clickhousePasteJoinModelTests :: TestTree
clickhousePasteJoinModelTests =
    testGroup
        "ClickHouse PASTE JOIN dependencies"
        ( [ testCase scenario $ do
                let stmts = clickhousePasteSetup ++ definitions ++ [clickhousePasteMutation, clickhousePasteNoise, root]
                    mutationIdx = length clickhousePasteSetup + length definitions + 1
                (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
                assertBool "all statements parse" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertBool "known input histories are relation-local" (not (graphHasGlobalBarrier graph))
                assertBool "retains update of the unprojected order key" (IntSet.member mutationIdx deps)
                assertBool "excludes unrelated DDL" (not (IntSet.member (mutationIdx + 1) deps))
          | (scenario, definitions, root, _, _) <- clickhousePasteCases
          ]
            ++ [ testCase "view definition preserves markers but does not evaluate its candidate-order pipeline" $ do
                    let sql =
                            BSC.unlines
                                (clickhousePasteSetup ++ ["CREATE VIEW paired AS " <> clickhousePastePair <> "rsrc r;"])
                    (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 5
                    facts <- singleUnitFacts parsed 5
                    assertEqual "no runtime barrier on the view definition" 0 (graphBarrierActions graph)
                    case [v | DefineViewOp v <- factOps facts] of
                        [definition] -> do
                            assertEqual "no narrow output-only view lineage" [] (viewColumnLineage definition)
                            assertEqual
                                "both markers survive for evaluation"
                                [ReadPositionalInput, ReadPositionalInput]
                                (map readMode (viewSources definition))
                        other -> assertFailure (show other)
               , testCase "renamed positional inputs retain old-name history" $ do
                    let stmts =
                            clickhousePasteSetup
                                ++ [ clickhousePasteMutation
                                   , "RENAME TABLE rsrc TO moved;"
                                   , clickhousePastePair <> "(SELECT z FROM moved ORDER BY rk) r;"
                                   ]
                    (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) 7
                    assertBool "rename fixture parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "unproved name history fences" (graphHasGlobalBarrier graph)
                    assertBool "keeps the update under the old name and the rename" (all (`IntSet.member` deps) [5, 6])
               , testCase "stored PASTE view keeps an input storage operation at evaluation" $ do
                    let stmts =
                            clickhousePasteDedupSetup
                                ++ ["OPTIMIZE TABLE lt FINAL DEDUPLICATE;", clickhousePasteNoise, clickhousePasteDedupQuery]
                    (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
                    assertBool "DEDUPLICATE fixture parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "known input history stays local" (not (graphHasGlobalBarrier graph))
                    assertBool
                        "includes input OPTIMIZE but not unrelated table"
                        (IntSet.member 6 deps && not (IntSet.member 7 deps))
               , testCase "a changed query namespace does not discard the original view input" $ do
                    let stmts = clickhousePasteNamespaceScript
                    (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
                    assertBool
                        "cross-database view fixture parses"
                        (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertBool "changed input binding takes conservative path" (graphHasGlobalBarrier graph)
                    assertBool "original input still has its data" (IntSet.member 5 deps)
               , testCase "only preceding comma sources are positional inputs" $ do
                    let sql = "SELECT a.p,b.z,c.d,after.q FROM a,b PASTE JOIN c,after;"
                    (parsed, _, _, _) <- parseAndSlice ClickHouse sql 1
                    facts <- singleUnitFacts parsed 1
                    assertEqual
                        "left comma input participates; following comma input does not"
                        ( Map.fromList
                            [ ("a", ReadPositionalInput)
                            , ("b", ReadPositionalInput)
                            , ("c", ReadPositionalInput)
                            , ("after", ReadData)
                            ]
                        )
                        (Map.fromList [(nameText (nameRefName (readSource r)), readMode r) | ReadOp r <- factOps facts])
               ]
        )

clickhouseSemanticTests :: TestTree
clickhouseSemanticTests =
    testGroup
        "ClickHouse 26.8 vs clickhouse local live semantic alignment"
        [ testCase
            "ClickHouse OPTIMIZE DEDUPLICATE BY native slice keeps an input write and OPTIMIZE through an existing view"
            $ do
                forM_
                    [" BY p,q,k,g", " BY * EXCEPT payload", " BY COLUMNS('^(p|q|k|g|payload)$') EXCEPT STRICT payload"]
                    $ \selector -> do
                        let stmts = clickhouseOptimizeDedupScript [] selector
                            sql = BSC.unlines stmts
                        (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length stmts)
                        assertEqual "only the selected partition loses a duplicate" "1\t1\t2\n1\t2\t1"
                            =<< execClickHouseOrFail sql
                        assertEqual "graph-selected SQL preserves both partition counts" "1\t1\t2\n1\t2\t1"
                            =<< execClickHouseOrFail sliceSql
                let selector = " BY p,q,k,g"
                    replay omitted = execClickHouseOrFail (BSC.unlines (clickhouseOptimizeDedupScript omitted selector))
                assertEqual "without the write the selected keys differ" "1\t1\t2\n1\t2\t2"
                    =<< replay [clickhouseDedupUpdate]
                assertEqual
                    "without the second selector input write a different partition is deduplicated"
                    "1\t1\t1\n1\t2\t2"
                    =<< replay [clickhouseDedupPartitionInput]
                assertEqual "without the storage operation the stored view still sees both rows" "1\t1\t2\n1\t2\t2"
                    =<< replay [clickhouseDedupOptimize selector]
                assertEqual "including the payload prevents the same duplicate removal" "1\t1\t2\n1\t2\t2"
                    =<< execClickHouseOrFail (BSC.unlines (clickhouseOptimizeDedupScript [] " BY *"))
        , testCase "ClickHouse OPTIMIZE DEDUPLICATE BY native star partition reads column positions" $ do
            let choose =
                    "OPTIMIZE TABLE t PARTITION tuple(1,tupleElement((SELECT * FROM cfg),1)) FINAL DEDUPLICATE BY p,q,k,g;"
                scenario removeFirst =
                    let cfg =
                            if removeFirst
                                then
                                    ["CREATE TABLE cfg(next_pick UInt8, padding UInt8) ENGINE=Memory;", "INSERT INTO cfg VALUES (1,3);"]
                                else
                                    [ "CREATE TABLE cfg(pick UInt8, next_pick UInt8, padding UInt8) ENGINE=Memory;"
                                    , "INSERT INTO cfg VALUES (2,1,3);"
                                    ]
                        setup = take 3 (clickhouseOptimizeDedupScript [] "")
                     in BSC.unlines (setup ++ cfg ++ [choose, "SELECT q,count() FROM t GROUP BY q ORDER BY q;"])
            assertEqual "SELECT * first field picks partition 2" "1\t2\n2\t1"
                =<< execClickHouseOrFail (scenario False)
            assertEqual "deleting the first field would silently pick a different partition" "1\t1\n2\t2"
                =<< execClickHouseOrFail (scenario True)
        , testCase "ClickHouse OPTIMIZE DEDUPLICATE BY native rejects missing partition keys" $ do
            let sql = BSC.unlines (clickhouseOptimizeDedupScript [] " BY q,k,g")
            clickhouseLocalQuery sql >>= \case
                Left err ->
                    assertBool "engine requires the remaining key" (T.isInfixOf "PARTITION BY but 'p' is missing" err)
                Right rows -> assertFailure ("native unexpectedly accepted omitted partition key: " <> T.unpack rows)
        , testCase
            "ClickHouse ORDER BY COLLATE natively changes a view's top row without losing its source write"
            $ do
                let stmts = clickhouseCollationScript True " COLLATE 'de'"
                    sql = BSC.unlines stmts
                    run mutation locale = execClickHouseOrFail (BSC.unlines (clickhouseCollationScript mutation locale))
                (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length stmts)
                assertEqual "German sorts ä before z" "3" =<< execClickHouseOrFail sql
                assertEqual "actual graph slice preserves the German top row" "3" =<< execClickHouseOrFail sliceSql
                assertEqual "without the update, the row's label is zz" "2" =<< run False " COLLATE 'de'"
                assertEqual "Swedish sorts ä after z" "2" =<< run True " COLLATE $$sv$$"
                assertEqual "binary sorting selects another row" "2" =<< run True ""
        , testCase "ClickHouse ORDER BY COLLATE and a distinct WITH FILL key compose natively" $
            assertEqual
                "collated groups are ordered before filling their numeric gaps"
                "a\t0\na\t1\na\t2\nZ\t0\nZ\t1\nZ\t2"
                =<< execClickHouseOrFail
                    "SELECT s,n FROM values('s String,n UInt8',('a',1),('Z',0)) ORDER BY s COLLATE 'en',n WITH FILL FROM 0 TO 3 STEP 1;"
        , testCase "ClickHouse lightweight DML native slice preserves partition and predicate selection" $ do
            let statements = clickhouseLightweightDmlScript
                sql = BSC.unlines statements
                expected = "1\t1\t1\t10\n1\t1\t2\t11\n1\t2\t1\t20\n1\t2\t2\t121\n2\t2\t1\t30"
            (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length statements)
            assertEqual "UPDATE/DELETE affect only the selected partitions and rows" expected
                =<< execClickHouseOrFail sql
            assertEqual "graph-selected SQL preserves the native result" expected
                =<< execClickHouseOrFail sliceSql
            assertEqual
                "without the partition source's second insert"
                "1\t1\t1\t10\n1\t1\t2\t111\n1\t2\t1\t20\n1\t2\t2\t21\n2\t2\t1\t30\n2\t2\t2\t31"
                =<< execClickHouseOrFail (BSC.unlines (filter (/= "INSERT INTO cfg VALUES (2);") statements))
            assertEqual
                "without the predicate source's second insert"
                "1\t1\t1\t10\n1\t1\t2\t11\n1\t2\t1\t120\n1\t2\t2\t21\n2\t2\t2\t31"
                =<< execClickHouseOrFail (BSC.unlines (filter (/= "INSERT INTO picked VALUES (2);") statements))
        , testCase "ClickHouse lightweight DML native handles ID, trailing tuples, and assignment membership" $ do
            let statements =
                    [ "CREATE TABLE demo(p UInt8,id UInt8,v Int32) ENGINE=MergeTree PARTITION BY p ORDER BY id SETTINGS enable_block_number_column=1,enable_block_offset_column=1;"
                    , "INSERT INTO demo VALUES (1,1,10),(1,2,20),(2,1,30),(2,2,40);"
                    , "UPDATE demo SET v=id=1 OR NOT id IN (7) IN PARTITION (1,) WHERE id=1 SETTINGS max_threads=DEFAULT;"
                    , "DELETE FROM demo IN PARTITION ID '2' WHERE id=1;"
                    , "SELECT p,id,v FROM demo ORDER BY p,id;"
                    ]
            assertEqual
                "UPDATE's IN and DELETE's exact part ID have independent meanings"
                "1\t1\t1\n1\t2\t20\n2\t2\t40"
                =<< execClickHouseOrFail (BSC.unlines statements)
        , testCase "ClickHouse PASTE JOIN native slices retain order-key updates" $
            forM_ clickhousePasteCases \(scenario, definitions, root, expected, withoutMutation) -> do
                let prefix = clickhousePasteSetup ++ definitions
                    stmts = prefix ++ [clickhousePasteMutation, clickhousePasteNoise, root]
                    sql = BSC.unlines stmts
                (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length stmts)
                assertEqual (scenario <> " original") expected =<< execClickHouseOrFail sql
                assertEqual (scenario <> " slice") expected =<< execClickHouseOrFail sliceSql
                assertEqual (scenario <> " without the unprojected update") withoutMutation
                    =<< execClickHouseOrFail (BSC.unlines (prefix ++ [root]))
        , testCase "ClickHouse PASTE JOIN native views preserve storage and namespace behavior" $ do
            let dedup =
                    clickhousePasteDedupSetup
                        ++ ["OPTIMIZE TABLE lt FINAL DEDUPLICATE;", clickhousePasteNoise, clickhousePasteDedupQuery]
            forM_ [(dedup, "11\t21\n12\t22"), (clickhousePasteNamespaceScript, "4\t21\n5\t22")] $ \(stmts, expected) -> do
                let sql = BSC.unlines stmts
                (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length stmts)
                assertEqual "original results" expected =<< execClickHouseOrFail sql
                assertEqual "slice matches" expected =<< execClickHouseOrFail sliceSql
            assertEqual "without the storage operation" "11\t21\n11\t22\n12\t23"
                =<< execClickHouseOrFail (BSC.unlines (clickhousePasteDedupSetup ++ [clickhousePasteDedupQuery]))
        , testCase "ClickHouse PASTE JOIN native generator projection changes ordinal pairing" $ do
            assertEqual "ORDER BY 2 sorts by z with the original projection" "0\t21\n1\t22"
                =<< execClickHouseOrFail (Join.generatorOrdinalQuery "PASTE" True)
            assertEqual "removing pad makes ORDER BY 2 sort by k" "0\t22\n1\t21"
                =<< execClickHouseOrFail (Join.generatorOrdinalQuery "PASTE" False)
        , testCase "ClickHouse PASTE JOIN natively truncates and scopes comma pairing" $ do
            let run tailSql =
                    execClickHouseOrFail $
                        BSC.unlines
                            [ "CREATE TABLE a (p UInt8) ENGINE=Memory;"
                            , "CREATE TABLE b (z UInt8) ENGINE=Memory;"
                            , "CREATE TABLE c (q UInt8) ENGINE=Memory;"
                            , "CREATE TABLE empty (e UInt8) ENGINE=Memory;"
                            , "INSERT INTO a VALUES (1),(2);"
                            , "INSERT INTO b VALUES (3),(4);"
                            , "INSERT INTO c VALUES (5),(6),(7);"
                            , "SELECT count() FROM " <> tailSql <> " SETTINGS max_threads=1;"
                            ]
            forM_
                [ ("a, b PASTE JOIN c", "3")
                , ("a CROSS JOIN b PASTE JOIN c", "3")
                , ("a PASTE JOIN b, c", "6")
                , ("a PASTE JOIN b CROSS JOIN c", "6")
                , ("a PASTE JOIN empty", "0")
                , ("empty PASTE JOIN c", "0")
                ]
                (\(tailSql, rows) -> assertEqual "native row cardinality" rows =<< run tailSql)
        , testCase "ClickHouse JOIN strictness preserves native mutations through slicing" $
            forM_ clickhouseJoinStrictnessCases \(scenario, pre, mutation, root, expected, withoutMutation) -> do
                let stmts = clickhouseJoinStrictnessScript pre [mutation] root
                    sql = BSC.unlines stmts
                (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql (length stmts)
                assertEqual (scenario <> " original") expected =<< execClickHouseOrFail sql
                assertEqual (scenario <> " slice") expected =<< execClickHouseOrFail sliceSql
                assertEqual (scenario <> " without the mutation") withoutMutation
                    =<< execClickHouseOrFail (BSC.unlines (clickhouseJoinStrictnessScript pre [] root))
        , testCase "ClickHouse JOIN strictness preserves the requested side and exposes both values"
            $ forM_
                [ ("LEFT SEMI", "", "11\t21")
                , ("RIGHT SEMI", "", "11\t21\n11\t21")
                , ("LEFT ANTI", "", "12\t0\n14\t0")
                , ("LEFT ANTI", " SETTINGS join_use_nulls=1", "12\t\\N\n14\t\\N")
                ]
            $ \(op, settings, expected) ->
                assertEqual "native output rows" expected
                    =<< execClickHouseOrFail
                        ( BSC.unlines
                            ( clickhouseJoinStrictnessSetup
                                ++ ["SELECT a.p,b.z FROM a " <> op <> " JOIN b USING (id) ORDER BY a.p,b.z" <> settings <> ";"]
                            )
                        )
        , testCase "ClickHouse GROUP BY modifiers keep subtotal rows in native slices" $ do
            let sql = clickhouseGroupedViewSQL "1"
            (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql 6
            assertEqual "native original" "3\n3" =<< execClickHouseOrFail sql
            assertEqual "native slice" "3\n3" =<< execClickHouseOrFail sliceSql
        , testCase "ClickHouse LIMIT WITH TIES retains peers and view sort updates natively" $ do
            assertEqual "the boundary peer is also returned" "0\n0\n0"
                =<< execClickHouseOrFail "SELECT number%3 k FROM numbers(8) ORDER BY k LIMIT 2 WITH TIES;"
            assertEqual "OFFSET skips an earlier peer" "0\n0"
                =<< execClickHouseOrFail "SELECT number%3 k FROM numbers(8) ORDER BY k LIMIT 1 OFFSET 1 WITH TIES;"
            (_, _, _, sliceSql) <- parseAndSlice ClickHouse clickhouseLimitTiesViewSQL 8
            assertEqual "native original" "30" =<< execClickHouseOrFail clickhouseLimitTiesViewSQL
            assertEqual "native slice" "30" =<< execClickHouseOrFail sliceSql
        , testCase "ClickHouse ORDER BY WITH FILL live slices preserve synthesized rows" $
            forM_ clickhouseOrderFillCases \(scenario, stmts, expected) -> do
                let sql = BSC.unlines (clickhouseOrderFillSetup ++ stmts)
                    root = length clickhouseOrderFillSetup + length stmts
                (_, _, _, sliceSql) <- parseAndSlice ClickHouse sql root
                assertEqual (scenario <> " original") expected =<< execClickHouseOrFail sql
                assertEqual (scenario <> " slice") expected =<< execClickHouseOrFail sliceSql
        , testCase "Merge reads matching tables and rows created after its declaration" $ do
            original <- execClickHouseOrFail clickhouseMergeLiveSQL
            assertEqual "live Merge returns all matching source rows" "1\n2\n3" original
            (_, _, _, sliceSql) <- parseAndSlice ClickHouse clickhouseMergeLiveSQL 8
            assertEqual "the dependency slice retains the same values" original
                =<< execClickHouseOrFail sliceSql
        , testCase "ALTER TABLE ... UPDATE tracks write/column reads without GlobalScope" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z Int32) ENGINE = Memory;"
                        , "CREATE TABLE items (id Int32, v Int32) ENGINE = MergeTree ORDER BY id;"
                        , "INSERT INTO items VALUES (1, 10), (2, 20);"
                        , "ALTER TABLE items UPDATE v = v + 5 WHERE id = 1 SETTINGS mutations_sync = 1;"
                        , "SELECT v FROM items WHERE id = 1;"
                        ]
            outFull <- execClickHouseOrFail sql
            assertEqual "live ClickHouse ALTER UPDATE yields 15" "15" outFull
            (parsed, graph, deps, sliceSql) <- parseAndSlice ClickHouse sql 5
            assertBool "no GlobalScope fence on ALTER UPDATE" (not (graphHasGlobalBarrier graph))
            updFacts <- singleUnitFacts parsed 4
            assertEqual
                "ALTER UPDATE records UpdateFilteredRows write and column v"
                [(UpdateWrite UpdateFilteredRows, [Ident "v"])]
                [ (dataWriteKind dw, dataWriteUnqualifiedColumns dw)
                | WriteDataOp dw <- factOps updFacts
                ]
            assertBool "retains items DDL" (IntSet.member 2 deps)
            assertBool "retains items INSERT" (IntSet.member 3 deps)
            assertBool "retains ALTER TABLE items UPDATE" (IntSet.member 4 deps)
            assertBool "excludes noise table" (not (IntSet.member 1 deps))
            sliceOut <- execClickHouseOrFail sliceSql
            assertEqual "slice reproduces ClickHouse ALTER UPDATE output 15" outFull sliceOut
        , testCase "DETACH TABLE / ATTACH TABLE isolates unrelated noise without GlobalScope" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE noise (z Int32) ENGINE = Memory;"
                        , "CREATE DATABASE db_ch_sem;"
                        , "CREATE TABLE db_ch_sem.t (a Int32) ENGINE = MergeTree ORDER BY a;"
                        , "INSERT INTO db_ch_sem.t VALUES (7);"
                        , "DETACH TABLE db_ch_sem.t SYNC;"
                        , "ATTACH TABLE db_ch_sem.t;"
                        , "SELECT a FROM db_ch_sem.t;"
                        ]
            outFull <- execClickHouseOrFail sql
            assertEqual "live ClickHouse DETACH/ATTACH keeps row 7" "7" outFull
            (_, graph, deps, sliceSql) <- parseAndSlice ClickHouse sql 7
            assertBool
                "no GlobalScope fence on ClickHouse DETACH/ATTACH TABLE"
                (not (graphHasGlobalBarrier graph))
            assertBool "retains DB DDL" (IntSet.member 2 deps)
            assertBool "retains table DDL" (IntSet.member 3 deps)
            assertBool "retains INSERT" (IntSet.member 4 deps)
            assertBool "retains DETACH" (IntSet.member 5 deps)
            assertBool "retains ATTACH" (IntSet.member 6 deps)
            assertBool "excludes noise" (not (IntSet.member 1 deps))
            sliceOut <- execClickHouseOrFail sliceSql
            assertEqual "slice reproduces DETACH/ATTACH output 7" outFull sliceOut
        , testCase "CREATE MATERIALIZED VIEW ... TO retains src, dst, and INSERT INTO src" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE src (k UInt32) ENGINE = Memory;"
                        , "CREATE TABLE dst (k UInt32) ENGINE = Memory;"
                        , "CREATE MATERIALIZED VIEW mv TO dst AS SELECT k * 10 AS k FROM src;"
                        , "INSERT INTO src VALUES (1), (2);"
                        , "SELECT k FROM dst ORDER BY k;"
                        ]
            outFull <- execClickHouseOrFail sql
            assertEqual "live ClickHouse MV TO routes rows into dst" ["10", "20"] (T.lines outFull)
            (_, _, deps, sliceSql) <- parseAndSlice ClickHouse sql 5
            assertBool "retains src" (IntSet.member 1 deps)
            assertBool "retains dst" (IntSet.member 2 deps)
            assertBool "retains mv" (IntSet.member 3 deps)
            assertBool "retains INSERT INTO src" (IntSet.member 4 deps)
            sliceOut <- execClickHouseOrFail sliceSql
            assertEqual "slice reproduces MV TO rows" outFull sliceOut
        ]
