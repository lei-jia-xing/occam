{-# LANGUAGE OverloadedStrings #-}

-- | ClickHouse 26.8 semantic models and optional native slice replay.
module SemanticAlignmentChecks.ClickHouse (
    clickhouseSemanticTests,
    clickhouseMergeModelTests,
    clickhouseOrderFillModelTests,
    clickhouseIntervalOperandModelTest,
    clickhouseLimitTiesModelTests,
    clickhouseGroupModifiersModelTests,
    clickhouseJoinStrictnessModelTests,
    clickhousePasteJoinModelTests,
    clickhouseOptimizeDedupModelTests,
    clickhouseStoragePartitionTests,
    clickhouseStorageMaintenanceProofTests,
    clickhouseOptimizeClusterModelTests,
    clickhouseTypedParameterModelTests,
    clickhouseOffsetFetchModelTests,
    clickhouseCollationModelTests,
    clickhouseLightweightDmlModelTests,
) where

import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import ExtraEngineOracles (clickhouseLocalQuery)
import JoinContractFixtures qualified as Join
import Occam.Core (
    BarrierReason (StorageMaintenanceBarrier, UnknownAlterBarrier, UnmodeledMergeEngineSourcesBarrier),
    BarrierScope (GlobalScope, RelationScope),
    CatalogOp (DefineTableOp, DefineViewOp, ReadCatalogOp, ReadOp, WriteDataOp),
    DeleteScope (DeleteFilteredRows),
    Ident (..),
    ReadFact (readColumns, readMode, readSource),
    ReadMode (ReadData, ReadPositionalInput),
    ScopedBarrier (barrierReason, barrierScope),
    SemanticFacts (factBarriers, factOps),
    UpdateScope (UpdateFilteredRows),
    ViewDef (viewColumnLineage, viewSources),
    WriteKind (DeleteWrite, UpdateWrite),
    dataWriteKind,
    dataWriteReads,
    dataWriteTarget,
    dataWriteUnqualifiedColumns,
    nameRefName,
    nameText,
 )
import Occam.Dependency (DependencyGraph (graphBarrierActions, graphEdges, graphHasGlobalBarrier))
import Occam.Facts (StatementUnit (unitParseError))
import Occam.Frontend.Pipeline (parseFrontend)
import Occam.Parser (
    ParseOptions (parseServerConfig),
    ParsedSQL (parsedUnits),
    SQLDialect (ClickHouse, PostgreSQL, SQLite),
    ServerConfig (serverTableNamesCaseSensitive),
    defaultParseOptions,
    defaultServerConfig,
 )
import SemanticAlignmentChecks.SliceAssertions (
    parseAndSlice,
    relaxedBackwardSlice,
    singleUnitFacts,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

execClickHouseOrFail :: ByteString -> IO T.Text
execClickHouseOrFail sql = do
    res <- clickhouseLocalQuery sql
    case res of
        Left err ->
            assertFailure ("clickhouse local failed: " <> T.unpack err <> "\nSQL:\n" <> BSC.unpack sql)
        Right out -> pure (T.strip out)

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

-- Named Join storage is independent of FROM/CTE binding. A merge()
-- pattern instead consults catalog contents and the matched tables' rows.
functionReadCases :: [(String, [ByteString], T.Text)]
functionReadCases =
    [
        ( "pattern table function"
        ,
            [ "CREATE TABLE t(i UInt32) ENGINE=Memory;"
            , "INSERT INTO t VALUES(1);"
            , "SELECT i FROM merge(currentDatabase(), '^t$');"
            ]
        , "1"
        )
    ,
        ( "schema lookup through stored view"
        ,
            [ "CREATE TABLE default.t(x UInt8) ENGINE=Memory;"
            , "CREATE VIEW default.v AS SELECT hasColumnInTable('default','t','y') AS b;"
            , "ALTER TABLE default.t ADD COLUMN y UInt16;"
            , "SELECT b FROM default.v;"
            ]
        , "1"
        )
    ,
        ( "functional membership of named Set"
        ,
            [ "CREATE TABLE default.lookup(k UInt8) ENGINE=Set;"
            , "INSERT INTO default.lookup VALUES(1);"
            , "SELECT in(1,default.lookup), notIn(1,default.lookup), globalIn(1,default.lookup), globalNotIn(1,default.lookup), nullIn(1,default.lookup), notNullIn(1,default.lookup), globalNullIn(1,default.lookup), globalNotNullIn(1,default.lookup);"
            ]
        , "1\t0\t1\t0\t1\t0\t1\t0"
        )
    , ("Join lookup", joinSetup ++ ["SELECT joinGet('j','x',toUInt64(1));"], "one")
    ,
        ( "qualified Join lookup"
        , joinSetup ++ ["SELECT joinGetOrNull('default.j','x',toUInt64(1));"]
        , "one"
        )
    ,
        ( "explicit default after unqualified definition"
        ,
            [ "CREATE TABLE j(k UInt64,x String) ENGINE=Join(ANY,LEFT,k);"
            , "INSERT INTO j VALUES (1,'one');"
            , "SELECT joinGet('default.j','x',toUInt64(1));"
            ]
        , "one"
        )
    ,
        ( "nested live pattern view"
        ,
            [ "CREATE TABLE t(i UInt32) ENGINE=Memory;"
            , "INSERT INTO t VALUES(1);"
            , "CREATE VIEW v AS SELECT i FROM merge(currentDatabase(), '^t$');"
            , "CREATE VIEW v2 AS SELECT i FROM v;"
            , "INSERT INTO t VALUES(2);"
            , "SELECT i FROM v2 ORDER BY i;"
            ]
        , "1\n2"
        )
    , ("computed Join name", joinSetup ++ ["SELECT joinGet(concat('j',''),'x',toUInt64(1));"], "one")
    ,
        ( "late catalog table through an ordinary view"
        ,
            [ "CREATE VIEW seen AS SELECT name FROM system.tables WHERE database='default';"
            , "CREATE TABLE late_probe(k UInt64) ENGINE=Memory;"
            , "SELECT count() FROM seen WHERE name='late_probe';"
            ]
        , "1"
        )
    ,
        ( "late catalog row count through nested views"
        ,
            [ "CREATE TABLE late_probe(k UInt64) ENGINE=Memory;"
            , "CREATE VIEW seen AS SELECT total_rows,name FROM system.tables WHERE database='default';"
            , "CREATE VIEW nested_seen AS SELECT total_rows,name FROM seen;"
            , "INSERT INTO late_probe VALUES(1),(2);"
            , "SELECT total_rows FROM nested_seen WHERE name='late_probe';"
            ]
        , "2"
        )
    ]
    where
        joinSetup =
            [ "CREATE TABLE default.j(k UInt64,x String) ENGINE=Join(ANY,LEFT,k);"
            , "INSERT INTO default.j VALUES (1,'one');"
            ]

matcherCases :: [(ByteString, T.Text)]
matcherCases =
    [ ("COLUMNS('^[ab]$') APPLY(x -> x + 1)", "2\t3")
    , ("COLUMNS('^[ab]$') EXCEPT(b)", "1")
    , ("COLUMNS('^[ab]$') REPLACE(a+10 AS a)", "11\t2")
    , ("COLUMNS(a,b) REPLACE(a+10 AS a) APPLY(x -> x*2)", "22\t4")
    , ("t.COLUMNS(a,b) REPLACE(a*2 AS a) REPLACE(a+10 AS a)", "2\t2")
    , ("concat(COLUMNS('^[ab]$') APPLY(toString)) AS joined", "12")
    , ("* APPLY(x -> x+1)", "2\t3\t100")
    ]

matcherSQL :: ByteString -> ByteString
matcherSQL projection =
    BSC.unlines
        [ "CREATE TABLE t(a UInt32, b UInt32, other UInt32) ENGINE=Memory;"
        , "INSERT INTO t VALUES(1,2,99);"
        , "CREATE TABLE noise(a UInt32) ENGINE=Memory;"
        , "SELECT " <> projection <> " FROM t;"
        ]

namedInCases :: [(String, [ByteString], T.Text)]
namedInCases =
    [ ("Set storage", basic ++ ["SELECT id FROM sales WHERE id IN allowed ORDER BY id;"], "2")
    ,
        ( "GLOBAL NOT IN"
        , basic ++ ["SELECT id FROM sales WHERE id GLOBAL NOT IN allowed ORDER BY id;"]
        , "1"
        )
    , ("scalar column first", shadow ++ ["SELECT id FROM sales WHERE id IN allowed ORDER BY id;"], "1")
    , ("qualified Set", shadow ++ ["SELECT id FROM sales WHERE id IN default.allowed ORDER BY id;"], "2")
    ,
        ( "selected alias"
        , basic ++ ["SELECT id AS allowed FROM sales WHERE id IN allowed ORDER BY id;"]
        , "1\n2"
        )
    ,
        ( "CTE"
        , basic ++ ["WITH allowed AS (SELECT 1 AS k) SELECT id FROM sales WHERE id IN allowed ORDER BY id;"]
        , "1"
        )
    ,
        ( "nested GLOBAL"
        , basic ++ ["SELECT id FROM sales WHERE id GLOBAL IN ((allowed)) ORDER BY id;"]
        , "2"
        )
    ,
        ( "CTE"
        , basic ++ ["WITH allowed AS (SELECT 1 AS k) SELECT id FROM sales WHERE in(id,allowed) ORDER BY id;"]
        , "1"
        )
    ,
        ( "functional scalar column first"
        , shadow ++ ["SELECT id FROM sales WHERE in(id,allowed) ORDER BY id;"]
        , "1"
        )
    , ("parenthesized", basic ++ ["SELECT id FROM sales WHERE id IN (allowed) ORDER BY id;"], "2")
    ]
    where
        set = ["CREATE TABLE allowed(k UInt32) ENGINE=Set;", "INSERT INTO allowed VALUES(2);"]
        basic = set ++ ["CREATE TABLE sales(id UInt32) ENGINE=Memory;", "INSERT INTO sales VALUES(1),(2);"]
        shadow =
            set
                ++ [ "CREATE TABLE sales(id UInt32, allowed UInt32) ENGINE=Memory;"
                   , "INSERT INTO sales VALUES(1,1),(2,3);"
                   ]

directRouteScript :: [ByteString] -> ByteString -> ByteString
directRouteScript changes observation =
    BSC.unlines $
        [ "CREATE TABLE src(i UInt32) ENGINE=Memory;"
        , "CREATE TABLE dst(i UInt32) ENGINE=Memory;"
        , "CREATE MATERIALIZED VIEW mv TO dst AS SELECT * FROM src;"
        ]
            ++ changes
            ++ [observation]

directRouteCases :: [(String, [ByteString], T.Text)]
directRouteCases =
    [ ("initial source", [write], "1")
    , ("renamed away", [move, "INSERT INTO moved VALUES(2);"], "")
    , ("rename back", [move, back, write], "1")
    , ("recreate source", ["DROP TABLE src;", source, write], "1")
    , ("original moved, new source unbound", [move, source, write, "INSERT INTO moved VALUES(2);"], "")
    , ("restore after occupied slot", [move, source, "DROP TABLE src;", back, write], "1")
    ,
        ( "new destination"
        ,
            [ write
            , "RENAME TABLE dst TO old_dst;"
            , "CREATE TABLE dst(i UInt32) ENGINE=Memory;"
            , "INSERT INTO src VALUES(2);"
            ]
        , "2"
        )
    , ("remove view", [write, "DROP VIEW mv;", "INSERT INTO src VALUES(2);"], "1")
    , ("rename view", ["RENAME TABLE mv TO moved_mv;", write], "1")
    , ("truncate source", [write, "TRUNCATE TABLE src;", "INSERT INTO src VALUES(2);"], "1\n2")
    ]
    where
        source = "CREATE TABLE src(i UInt32) ENGINE=Memory;"
        move = "RENAME TABLE src TO moved;"
        back = "RENAME TABLE moved TO src;"
        write = "INSERT INTO src VALUES(1);"

structureCopySQL :: ByteString -> ByteString
structureCopySQL clause =
    BSC.unlines
        [ "CREATE TABLE seed(i UInt32) ENGINE=Memory;"
        , "INSERT INTO seed VALUES(9);"
        , "CREATE TABLE noise(x UInt32) ENGINE=Memory;"
        , "CREATE TABLE copied " <> clause <> ";"
        , "SELECT count(i) FROM copied;"
        ]

-- A copied Merge engine matches a table created only after the copy. A
-- declaration-time catalog prefix or a link to the original table is not enough.
inheritedStorageSQL :: [ByteString] -> [ByteString] -> ByteString
inheritedStorageSQL prepare body =
    BSC.unlines $
        [ "CREATE DATABASE dyn;"
        , "CREATE TABLE dyn.seed(i UInt32) ENGINE=Memory;"
        , "INSERT INTO dyn.seed VALUES(9);"
        ]
            ++ prepare
            ++ ["CREATE TABLE dyn.copied AS dyn.seed;"]
            ++ body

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
        , testCase "simple routed insert touches dst but not an unrelated table" $ do
            let updates =
                    [ "CREATE TABLE noise(i UInt32) ENGINE=Memory;"
                    , "INSERT INTO src VALUES(1);"
                    , "INSERT INTO noise VALUES(3);"
                    ]
                check observed wanted = do
                    let sql = directRouteScript updates observed
                    (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 7
                    let (kept, _) = relaxedBackwardSlice sql parsed graph 7
                    assertEqual "literal relation support" (IntSet.fromList wanted) kept
            check "SELECT i FROM dst;" [1, 2, 3, 5, 7]
            check "SELECT i FROM noise;" [4, 6, 7]
        , testCase "a moved and restored route shares the mutation prefix across writers" $ do
            let count = 128
                changes =
                    ["RENAME TABLE src TO moved;", "RENAME TABLE moved TO src;"]
                        ++ replicate count "INSERT INTO src VALUES(1);"
                sql = directRouteScript changes "SELECT count() FROM dst;"
                root = length changes + 4
            (parsed, graph, _, _) <- parseAndSlice ClickHouse sql root
            let (kept, _) = relaxedBackwardSlice sql parsed graph root
                edges = sum (map Set.size (Map.elems (graphEdges graph)))
            assertBool "all source inserts remain" (all (`IntSet.member` kept) [6 .. root - 1])
            assertBool ("linear edge budget: " ++ show edges) (edges < 16 * count)
        , testCase "explicit local storage copies the source definition but not rows" $
            forM_ ["AS seed", "AS seed ENGINE=Memory", "ENGINE=Null AS seed"] \clause -> do
                let sql = structureCopySQL clause
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 5
                assertBool "no parse fallback" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                let (kept, _) = relaxedBackwardSlice sql parsed graph 5
                assertEqual "copy needs schema, not old rows" (IntSet.fromList [1, 4, 5]) kept
        , testCase "unsupported explicit engine and repeated AS do not silently become copies" $
            forM_ ["AS seed ENGINE=Merge(currentDatabase(), '^part_')", "AS seed ENGINE=Memory AS seed"] \clause -> do
                (parsed, _, _, _) <- parseAndSlice ClickHouse ("CREATE TABLE copied " <> clause <> ";") 1
                assertBool
                    "outside modeled structure-copy boundary"
                    (any ((/= Nothing) . unitParseError) (parsedUnits parsed))
        , testCase "COLUMNS transformers keep their input and original projection" $
            forM_ matcherCases \(projection, _) -> do
                let sql = matcherSQL projection
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 4
                assertBool "no parse fallback" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                let (kept, _) = relaxedBackwardSlice sql parsed graph 4
                assertEqual "drop unrelated table" (IntSet.fromList [1, 2, 4]) kept
        , testCase "COLUMNS does not accept direct or parenthesized aliases or modifiers after parentheses" $
            forM_ ["COLUMNS(number) AS zz", "(COLUMNS(number)) AS zz", "(COLUMNS(number)) APPLY(toString)"] \projection -> do
                parsed <-
                    either
                        (assertFailure . show)
                        pure
                        (parseFrontend (defaultParseOptions ClickHouse) ("SELECT " <> projection <> " FROM numbers(1);"))
                assertBool "invalid matcher syntax" (any ((/= Nothing) . unitParseError) (parsedUnits parsed))
        , testCase "named IN retains physical inputs but not a table shadowed by a CTE" $
            forM_ namedInCases \(label, statements, _) -> do
                let sql = BSC.unlines statements
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 5
                assertBool label (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                let (kept, _) = relaxedBackwardSlice sql parsed graph 5
                assertBool "source rows kept" (all (`IntSet.member` kept) [3, 4])
                when (label == "Set storage") (assertEqual label (IntSet.fromList [1 .. 5]) kept)
                when (label == "CTE") (assertEqual label (IntSet.fromList [3, 4, 5]) kept)
        , testCase "scalar SQL lambdas retain definition history, hidden inputs and lookup diagnostics" $ do
            let define = "CREATE FUNCTION myDouble AS x -> x * 2;"
                call = "SELECT myDouble(4);"
                noise = "SELECT 7;"
                table = "CREATE TABLE default.t(i UInt8) ENGINE=Memory;"
                write = "INSERT INTO default.t VALUES(4);"
                probe = "CREATE FUNCTION summed AS x -> x + (SELECT sum(i) FROM default.t);"
                cases =
                    [ ([define, noise, call], [1, 3])
                    , ([define, "CREATE FUNCTION IF NOT EXISTS myDouble AS x -> x+1;", call], [1 .. 3])
                    , ([define, "DROP FUNCTION myDouble;", call], [1 .. 3])
                    ,
                        ( [table, probe, "CREATE VIEW default.v AS SELECT summed(3) AS x;", write, "SELECT x FROM default.v;"]
                        , [1 .. 5]
                        )
                    , ([table, probe, write, "SELECT arrayMap(summed, [3]);"], [1 .. 4])
                    ,
                        (
                            [ table
                            , "CREATE FUNCTION `s\\x75mmed` AS x -> x+(SELECT sum(i) FROM default.t);"
                            , write
                            , "SELECT summed(3);"
                            ]
                        , [1 .. 4]
                        )
                    , ([define, table, write, "SELECT mydouble(4);"], [1, 4])
                    , ([define, noise], [2])
                    ]
            forM_ cases \(stmts, expected) -> do
                let sql = BSC.unlines stmts
                    root = length stmts
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql root
                assertBool (BSC.unpack sql) (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual
                    (BSC.unpack sql)
                    (IntSet.fromList expected)
                    (fst (relaxedBackwardSlice sql parsed graph root))
        , testCase "omitted ClickHouse columns replay stored reads at INSERT, not just CREATE" $ do
            let statements insert =
                    [ "CREATE TABLE default.j(k UInt64,v UInt64) ENGINE=Join(ANY,LEFT,k);"
                    , "CREATE FUNCTION myVal AS x -> joinGet('default.j','v',toUInt64(x));"
                    , "CREATE TABLE default.dst(x UInt8,v UInt64 DEFAULT myVal(1)) ENGINE=Memory;"
                    , "INSERT INTO default.j VALUES(1,9);"
                    , insert
                    , "SELECT v FROM default.dst;"
                    ]
                cases =
                    [ ("INSERT INTO default.dst(x) VALUES(1);", True)
                    , ("INSERT INTO default.dst(v,x) VALUES(DEFAULT,1);", True)
                    , ("INSERT INTO default.dst VALUES(1,NULL);", True)
                    , ("INSERT INTO default.dst(x,v) VALUES(1,42);", False)
                    ]
            forM_ cases \(insert, needed) -> do
                let sql = BSC.unlines (statements insert)
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 6
                assertBool (BSC.unpack sql) (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual
                    (BSC.unpack insert)
                    needed
                    (IntSet.member 4 (fst (relaxedBackwardSlice sql parsed graph 6)))
        , testCase "ClickHouse added defaults bind lookup schema and read old parts lazily" $ do
            forM_
                [ (True, "SELECT v FROM t ORDER BY x;", True)
                , (False, "SELECT v FROM t ORDER BY x;", False)
                , (True, "SELECT count(*) FROM t;", False)
                ]
                $ \(hasOldParts, query, needsLateWrite) -> do
                    let stmts =
                            [ "CREATE TABLE j(k UInt64,n UInt64) ENGINE=Join(ANY,LEFT,k);"
                            , "CREATE TABLE t(x UInt64) ENGINE=MergeTree PARTITION BY x ORDER BY x;"
                            ]
                                ++ ["INSERT INTO t VALUES (1);" | hasOldParts]
                                ++ [ "ALTER TABLE t ADD COLUMN v UInt64 DEFAULT joinGet('default.j','n',x);"
                                   , "INSERT INTO t(x) VALUES (2);"
                                   , "INSERT INTO j VALUES (1,9),(2,12);"
                                   , query
                                   ]
                        sql = BSC.unlines stmts
                        root = length stmts
                    (parsed, graph, _, _) <- parseAndSlice ClickHouse sql root
                    assertBool (BSC.unpack sql) (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    let sliced = fst (relaxedBackwardSlice sql parsed graph root)
                    assertBool "ADD COLUMN binds the Join schema" (IntSet.member 1 sliced)
                    assertEqual (BSC.unpack sql) needsLateWrite (IntSet.member (root - 1) sliced)
        , testCase "ClickHouse virtual and stored columns observe Join inputs at different times" $ do
            let cases =
                    [ ("ALIAS", True, "computed", True)
                    , ("ALIAS", False, "computed", True)
                    , ("ALIAS", False, "k", False)
                    , ("MATERIALIZED", True, "computed", True)
                    , ("MATERIALIZED", False, "computed", False)
                    ]
            forM_ cases \(kind, early, observed, needed) -> do
                let lookupWrite = "INSERT INTO default.j VALUES (1,9);"
                    sourceWrite = "INSERT INTO default.src VALUES (1);"
                    sql =
                        BSC.unlines $
                            [ "CREATE TABLE default.j(k UInt64,v UInt64) ENGINE=Join(ANY,LEFT,k);"
                            , "CREATE TABLE default.src(k UInt64,computed UInt64 "
                                <> kind
                                <> " joinGet('default.j','v',k)) ENGINE=Memory;"
                            ]
                                ++ (if early then [lookupWrite, sourceWrite] else [sourceWrite, lookupWrite])
                                ++ ["SELECT " <> observed <> " FROM default.src;"]
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 5
                assertBool (BSC.unpack sql) (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual
                    (BSC.unpack sql)
                    needed
                    (IntSet.member (if early then 3 else 4) (fst (relaxedBackwardSlice sql parsed graph 5)))
        , testCase "stored columns read virtual inputs during insertion" $ do
            forM_ ["DEFAULT", "MATERIALIZED"] \kind -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE default.j(k UInt64,v UInt64) ENGINE=Join(ANY,LEFT,k);"
                            , "CREATE TABLE default.src(k UInt64,a UInt64 ALIAS joinGet('default.j','v',k),b UInt64 "
                                <> kind
                                <> " a) ENGINE=Memory;"
                            , "ALTER TABLE default.src RENAME COLUMN a TO c;"
                            , "INSERT INTO default.j VALUES(1,9);"
                            , "INSERT INTO default.src(k) VALUES(1);"
                            , "SELECT b FROM default.src;"
                            ]
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 6
                assertBool (BSC.unpack sql) (IntSet.member 4 (fst (relaxedBackwardSlice sql parsed graph 6)))
        , testCase "a materialized-view insert can evaluate its destination column default" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE default.j(k UInt64,v UInt64) ENGINE=Join(ANY,LEFT,k);"
                        , "CREATE FUNCTION myVal AS x -> joinGet('default.j','v',toUInt64(x));"
                        , "CREATE TABLE default.dst(x UInt8,v UInt64 DEFAULT myVal(1)) ENGINE=Memory;"
                        , "CREATE TABLE default.src(x UInt8) ENGINE=Memory;"
                        , "CREATE MATERIALIZED VIEW default.mv TO default.dst AS SELECT x FROM default.src;"
                        , "INSERT INTO default.j VALUES(1,9);"
                        , "INSERT INTO default.src VALUES(1);"
                        , "SELECT v FROM default.dst;"
                        ]
            (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 8
            assertEqual
                "route plus late input"
                (IntSet.fromList [1 .. 8])
                (fst (relaxedBackwardSlice sql parsed graph 8))
        , testCase "relation-valued function arguments retain the definitions and rows" $
            forM_ functionReadCases \(label, stmts, _) -> do
                let sql = BSC.unlines stmts
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql (length stmts)
                let (deps, _) = relaxedBackwardSlice sql parsed graph (length stmts)
                assertEqual label (IntSet.fromList [1 .. length stmts]) deps
        , testCase "ClickHouse CHECK accepts bare and parenthesized table expressions" $
            forM_ ["k=1", "(k=1)", "(k=1) AND k<2"] \predicate -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE noise(i UInt64) ENGINE=Memory;"
                            , "CREATE TABLE dst(k UInt64, CONSTRAINT valid CHECK "
                                <> predicate
                                <> ", z UInt64 DEFAULT 7) ENGINE=Memory;"
                            , "INSERT INTO dst(k) VALUES(1);"
                            , "SELECT z FROM dst;"
                            ]
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 4
                assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                assertEqual
                    "keep constrained table only"
                    (IntSet.fromList [2, 3, 4])
                    (fst (relaxedBackwardSlice sql parsed graph 4))
        , testCase "other table CHECK grammars still require parentheses" $
            forM_ [PostgreSQL, SQLite] \dialect -> do
                let parses predicate = case parseFrontend
                        (defaultParseOptions dialect)
                        ("CREATE TABLE dst(k INT, CONSTRAINT valid CHECK " <> predicate <> ");") of
                        Left _ -> False
                        Right parsed -> all ((== Nothing) . unitParseError) (parsedUnits parsed)
                assertBool (show dialect <> " parenthesized") (parses "(k=1)")
                assertBool (show dialect <> " bare rejected") (not (parses "k=1"))
        , testCase "catalog-looking CTEs and aliases do not read the live catalog" $ do
            let check stmts required = do
                    let sql = BSC.unlines stmts
                    (parsed, graph, _, _) <- parseAndSlice ClickHouse sql (length stmts)
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertEqual
                        "unrelated history pruned"
                        (IntSet.fromList required)
                        (fst (relaxedBackwardSlice sql parsed graph (length stmts)))
                noise =
                    [ "CREATE TABLE noise(k UInt64) ENGINE=Memory;"
                    , "INSERT INTO noise VALUES(9);"
                    ]
            check
                ( ["CREATE VIEW seen AS WITH tables AS (SELECT toUInt64(7) AS k) SELECT k FROM tables;"]
                    ++ noise
                    ++ ["SELECT k FROM seen;"]
                )
                [1, 4]
            check
                ( [ "CREATE TABLE default.tables(k UInt64) ENGINE=Memory;"
                  , "CREATE VIEW seen AS SELECT k FROM default.tables AS system;"
                  , "INSERT INTO default.tables VALUES(7);"
                  ]
                    ++ noise
                    ++ ["SELECT k FROM seen;"]
                )
                [1, 2, 3, 6]
        , testCase "ClickHouse CHECK storage reads follow insert and constraint ownership" $ do
            let joinTable = "CREATE TABLE j(k UInt64,v UInt64) ENGINE=Join(ANY,LEFT,k);"
                checked engine =
                    "CREATE TABLE dst(k UInt64, CONSTRAINT valid CHECK joinGet('default.j','v',k)=9) ENGINE="
                        <> engine
                        <> ";"
                joinRows = "INSERT INTO j VALUES(1,9);"
                insertRow = "INSERT INTO dst VALUES(1);"
                root = "SELECT k FROM dst;"
                removeCheck = "ALTER TABLE dst DROP CONSTRAINT valid;"
                check stmts expected = do
                    let sql = BSC.unlines stmts
                    (parsed, graph, _, _) <- parseAndSlice ClickHouse sql (length stmts)
                    assertBool "fully parsed" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
                    assertEqual
                        "late input and constraint lifecycle"
                        expected
                        (IntSet.member (length stmts - 2) (fst (relaxedBackwardSlice sql parsed graph (length stmts))))
            check [checked "Memory", joinTable, joinRows, insertRow, root] True
            check [joinTable, checked "Memory", removeCheck, joinRows, insertRow, root] True
            check
                [joinTable, checked "MergeTree ORDER BY tuple()", removeCheck, joinRows, insertRow, root]
                False
            check [joinTable, checked "Log", removeCheck, joinRows, insertRow, root] True
        , testCase "literal column existence reads schema, not rows" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE default.t(x UInt8) ENGINE=Memory;"
                        , "INSERT INTO default.t VALUES(7);"
                        , "SELECT hasColumnInTable('default','t','x');"
                        ]
            (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 3
            let (kept, _) = relaxedBackwardSlice sql parsed graph 3
            assertEqual "row insertion is irrelevant" (IntSet.fromList [1, 3]) kept
        , testCase "Join storage uses configured table name folding, not function name folding" $
            forM_ [(Nothing, "DB.J"), (Just False, "db.j")] \(override, expected) -> do
                let opts =
                        (defaultParseOptions ClickHouse)
                            { parseServerConfig = defaultServerConfig {serverTableNamesCaseSensitive = override}
                            }
                parsed <-
                    either (assertFailure . show) pure (parseFrontend opts "SELECT joinGet('DB.J','x',toUInt64(1));")
                facts <- singleUnitFacts parsed 1
                assertEqual
                    "literal lookup uses declaration naming rules"
                    [expected]
                    [nameText (nameRefName (readSource f)) | ReadOp f <- factOps facts]
        , testCase "dynamic catalog reads are case sensitive and do not affect numeric generators" $
            forM_ ["SELECT * FROM MERGE('default','^t$');", "SELECT * FROM numbers(1);"] \stmt -> do
                (parsed, _, _, _) <- parseAndSlice ClickHouse stmt 1
                facts <- singleUnitFacts parsed 1
                assertBool "no ClickHouse catalog read" (ReadCatalogOp `notElem` factOps facts)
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

clickhouseStoragePartitionTests :: TestTree
clickhouseStoragePartitionTests = testCase "ClickHouse partition transfers publish row changes only for affected relations"
    $ forM_
        [ ("ALTER TABLE dst REPLACE PARTITION 1 FROM src;", "dst", [1, 2, 3, 4, 7, 8])
        , ("ALTER TABLE dst ATTACH PARTITION 1 FROM src;", "src", [1, 3, 8])
        , ("ALTER TABLE src MOVE PARTITION 1 TO TABLE dst;", "src", [1, 2, 3, 4, 7, 8])
        , ("ALTER TABLE dst DROP PARTITION 1;", "dst", [2, 4, 7, 8])
        ]
    $ \(op, target, kept) -> do
        let stmts =
                [ "CREATE TABLE src(k UInt8,x UInt16) ENGINE=MergeTree PARTITION BY k ORDER BY x;"
                , "CREATE TABLE dst(k UInt8,x UInt16) ENGINE=MergeTree PARTITION BY k ORDER BY x;"
                , "INSERT INTO src VALUES (1,17);"
                , "INSERT INTO dst VALUES (1,91);"
                , "CREATE TABLE noise(k UInt8) ENGINE=Memory;"
                , "INSERT INTO noise VALUES(1);"
                , op
                , "SELECT k,x FROM " <> target <> " ORDER BY k,x;"
                ]
        (parsed, graph, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
        assertEqual
            "all statements parse"
            (replicate (length stmts) Nothing)
            (map unitParseError (parsedUnits parsed))
        assertBool "no global storage barrier" (not (graphHasGlobalBarrier graph))
        assertEqual "partition provenance" (IntSet.fromList kept) deps

clickhouseStorageMaintenanceProofTests :: TestTree
clickhouseStorageMaintenanceProofTests = testCase "ClickHouse storage maintenance preserves local proof only for proven inputs"
    $ forM_
        [
            ( "CREATE TABLE peer(id UInt8,p UInt8) ENGINE=MergeTree ORDER BY id;"
            , "ALTER TABLE lt REPLACE PARTITION tuple() FROM peer;"
            , False
            )
        ,
            ( "CREATE TABLE peer(id UInt8,p UInt8) ENGINE=Distributed(cluster,default,lt);"
            , "ALTER TABLE lt REPLACE PARTITION tuple() FROM peer;"
            , True
            )
        ,
            ( "CREATE TABLE peer(id UInt8,p UInt8) ENGINE=Distributed(cluster,default,lt);"
            , "OPTIMIZE TABLE peer FINAL DEDUPLICATE;"
            , True
            )
        ,
            ( "CREATE TABLE peer(id UInt8,p UInt8) ENGINE=Memory;"
            , "OPTIMIZE TABLE missing FINAL DEDUPLICATE;"
            , True
            )
        ]
    $ \(define, maintenance, expectOpaque) -> do
        let stmts =
                clickhousePasteDedupSetup ++ [define, maintenance, clickhousePasteNoise, clickhousePasteDedupQuery]
        (parsed, _, deps, _) <- parseAndSlice ClickHouse (BSC.unlines stmts) (length stmts)
        assertBool "maintenance fixture parses" (all ((== Nothing) . unitParseError) (parsedUnits parsed))
        assertEqual
            "unknown storage mutation expires local positional-input proof"
            expectOpaque
            (IntSet.member (length stmts - 1) deps)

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
                            assertEqual "modeled local storage maintenance" StorageMaintenanceBarrier (barrierReason barrier)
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
                    assertEqual
                        "distributed maintenance remains opaque"
                        [UnknownAlterBarrier]
                        (map barrierReason (factBarriers facts))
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
        [ testCase "direct materialized view destination preserves rename, recreation and source row history" $
            forM_ directRouteCases \(label, changes, expected) -> do
                let sql = directRouteScript changes "SELECT i FROM dst ORDER BY i;"
                    root = length changes + 4
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql root
                let (_, sliced) = relaxedBackwardSlice sql parsed graph root
                assertEqual (label ++ " native") expected =<< execClickHouseOrFail sql
                assertEqual (label ++ " slice") expected =<< execClickHouseOrFail sliced
        , testCase "explicit local storage AS table copies no rows, unlike AS SELECT" $
            forM_
                [ ("AS seed", "0")
                , ("AS seed ENGINE=Memory", "0")
                , ("ENGINE=Null AS seed", "0")
                , ("ENGINE=Memory AS SELECT * FROM seed", "1")
                ]
                \(clause, wanted) -> do
                    let sql = structureCopySQL clause
                    (_, _, _, sliced) <- parseAndSlice ClickHouse sql 5
                    assertEqual "native original" wanted =<< execClickHouseOrFail sql
                    assertEqual "native slice" wanted =<< execClickHouseOrFail sliced
        , testCase "inherited engine evidence follows live source identity and observes later catalog rows" $ do
            let merge = "CREATE TABLE dyn.seed(i UInt32) ENGINE=Merge('dyn','^part_');"
                observe = "SELECT i FROM dyn.v ORDER BY i;"
                later =
                    [ "CREATE VIEW dyn.v AS SELECT i FROM dyn.copied;"
                    , "CREATE TABLE dyn.part_new(i UInt32) ENGINE=Memory;"
                    , "INSERT INTO dyn.part_new VALUES(42);"
                    , observe
                    ]
                cases =
                    [
                        (
                            [ "CREATE TABLE dyn.other(i UInt32) ENGINE=Merge('dyn','^part_');"
                            , "EXCHANGE TABLES dyn.seed AND dyn.other;"
                            ]
                        , "42"
                        )
                    , (["RENAME TABLE dyn.seed TO dyn.old;", merge], "42")
                    , (["DROP TABLE dyn.seed;", merge], "42")
                    , (["RENAME TABLE dyn.seed TO dyn.old;", "RENAME TABLE dyn.old TO dyn.seed;"], "")
                    ]
            forM_ cases \(prepare, wanted) -> do
                let sql = inheritedStorageSQL prepare later
                    root = 4 + length prepare + length later
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql root
                let (_, sliced) = relaxedBackwardSlice sql parsed graph root
                assertEqual "native original" wanted =<< execClickHouseOrFail sql
                assertEqual "native slice" wanted =<< execClickHouseOrFail sliced
        , testCase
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
        , testCase "COLUMNS replays non-star selectors and ordered projection transformers" $
            forM_ matcherCases \(projection, expected) -> do
                let sql = matcherSQL projection
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 4
                let (_, cut) = relaxedBackwardSlice sql parsed graph 4
                assertEqual "native" expected =<< execClickHouseOrFail sql
                assertEqual "slice" expected =<< execClickHouseOrFail cut
        , testCase "stored matcher expansion observes rows inserted after view declaration" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(a UInt32, b UInt32, other UInt32) ENGINE=Memory;"
                        , "CREATE VIEW v AS SELECT COLUMNS('^[ab]$') EXCEPT(b) FROM t;"
                        , "INSERT INTO t VALUES(7,8,99);"
                        , "SELECT * FROM v;"
                        ]
            (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 4
            let (kept, cut) = relaxedBackwardSlice sql parsed graph 4
            assertEqual "view and late insert" (IntSet.fromList [1 .. 4]) kept
            assertEqual "native" "7" =<< execClickHouseOrFail sql
            assertEqual "actual slice" "7" =<< execClickHouseOrFail cut
        , testCase "named IN replays the Set, scalar, or CTE actually bound" $
            forM_ namedInCases \(label, statements, expected) -> do
                let sql = BSC.unlines statements
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql 5
                let (_, cut) = relaxedBackwardSlice sql parsed graph 5
                assertEqual label expected =<< execClickHouseOrFail sql
                assertEqual label expected =<< execClickHouseOrFail cut
        , testCase "ClickHouse bare table CHECK preserves successful insert" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE dst(k UInt64, CONSTRAINT valid CHECK (k=1) AND k<2, z UInt64 DEFAULT 7) ENGINE=Memory;"
                        , "INSERT INTO dst(k) VALUES(1);"
                        , "SELECT z FROM dst;"
                        ]
            (_, _, _, cut) <- parseAndSlice ClickHouse sql 3
            assertEqual "native original" "7" =<< execClickHouseOrFail sql
            assertEqual "native slice" "7" =<< execClickHouseOrFail cut
        , testCase "ClickHouse relation-valued function arguments preserve native values" $
            forM_ functionReadCases \(label, stmts, expected) -> do
                let sql = BSC.unlines stmts
                (parsed, graph, _, _) <- parseAndSlice ClickHouse sql (length stmts)
                let (_, sliceSql) = relaxedBackwardSlice sql parsed graph (length stmts)
                assertEqual (label <> " original") expected =<< execClickHouseOrFail sql
                assertEqual (label <> " slice") expected =<< execClickHouseOrFail sliceSql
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
