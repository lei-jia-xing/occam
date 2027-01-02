module FrontendSemanticsChecks (tests) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Data.List (sort)
import Data.String (fromString)
import Occam.Core (
    AlterChange (..),
    AlterDomainAction (..),
    AlterDomainDef (..),
    AlterStatisticsAction (..),
    AlterStatisticsDef (..),
    AlterTable (..),
    AlterTypeAction (..),
    AlterTypeDef (..),
    BarrierReason (..),
    BarrierScope (..),
    BeginPolicy (..),
    CatalogOp (..),
    ColumnAlteration (ReplaceColumnDefinition),
    ColumnDef (..),
    ColumnDefault (AutoIncrementDefault, NoColumnDefault),
    ConflictAction (..),
    Constraint (..),
    DataWrite (..),
    DeleteScope (..),
    DmlOutput (..),
    DomainDef (..),
    DropMode (..),
    DropObject (..),
    DropOp (..),
    ForeignKey (..),
    Ident (..),
    IndexShape (PlainIndex),
    InlineIndexKind (..),
    KeyColumns (..),
    MaterializedViewPopulation (..),
    Name (..),
    NameRef (..),
    ObjectRef (..),
    ReadFact (..),
    ReadMode (..),
    RelationKind (TableRelation),
    ScopedBarrier (..),
    SearchPathEntry (..),
    SearchPathValue (..),
    SemanticFacts (..),
    SequenceDef (..),
    SequenceOwner (..),
    SequenceWrite (..),
    SessionEffect (..),
    SessionScope (..),
    SessionValue (..),
    SourceColumn (..),
    StatisticsDef (..),
    TableDef (..),
    TriggerBody (..),
    TriggerDef (..),
    TriggerEffect (..),
    TriggerEvent (..),
    TriggerTiming (..),
    TxEffect (..),
    TypeDef (..),
    TypeRefOp (..),
    UpdateScope (..),
    ViewColumnLineage (..),
    ViewDef (..),
    WriteKind (..),
 )
import Occam.Dependency (analyzeStatements)
import Occam.Facts (StatementFacts (..), StatementUnit (..))
import Occam.Frontend.Pipeline (parseFrontend)
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (..),
    defaultParseOptions,
 )
import Occam.Parser.Dialect (DialectProfile (dialectGrammar), dialectProfile)
import Occam.Parser.Grammar (
    AlterGrammar (..),
    CreateObjectSpec (..),
    DropGrammar (..),
    DropObjectSpec (..),
    GrammarProfile (..),
    ObjectTargetKind (..),
    Support (..),
    UtilityGrammar (..),
    createSpecOf,
    dropSpecOf,
 )
import Occam.Slicer (backwardSliceFast)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "Pure-Haskell frontend semantics"
        [ viewAndLineageTests
        , triggerTests
        , testCase "external COPY explains the direction without weakening its barrier" do
            forM_
                [ ("COPY t TO 'fixture.csv';", "COPY t TO STDOUT;", "COPY writes to an external destination")
                , ("COPY t FROM 'fixture.csv';", "COPY t FROM STDIN;", "COPY reads from an external source")
                ]
                $ \(external, stream, detail) -> do
                    facts <- parseSingleFacts PostgreSQL external
                    streamFacts <- parseSingleFacts PostgreSQL stream
                    assertEqual
                        "external fence"
                        [ScopedBarrier GlobalScope UnknownStatementBarrier (Just detail)]
                        (factBarriers facts)
                    assertEqual "standard stream has no external fence" [] (factBarriers streamFacts)
                    assertBool "table operation present" (not (null (factOps facts)))
                    assertEqual "table operation identical to stream control" (factOps streamFacts) (factOps facts)
        , sequenceAndPureTableTests
        , mysqlAndMariaDbTests
        , mysqlFamilyWithPlacementTests
        , mysqlFamilyTransactionCompletionTests
        , testCase "ABORT shares the native full rollback effect" $ do
            forM_
                [ (DuckDB, "ABORT;", [TxRollbackAll])
                , (DuckDB, "ABORT TRANSACTION;", [TxRollbackAll])
                , (PostgreSQL, "ABORT WORK;", [TxRollbackAll])
                , (PostgreSQL, "ABORT AND NO CHAIN;", [TxRollbackAll])
                , (PostgreSQL, "ABORT WORK AND CHAIN;", [TxRollbackAll, TxBegin BeginIgnore])
                ]
                $ \(dialect, sql, expected) -> do
                    facts <- parseSingleFacts dialect sql
                    assertEqual "transaction effects" expected (factPostTx facts)
                    assertEqual "no barrier" [] (factBarriers facts)
        , testCase "DuckDB START aliases share BEGIN and transaction-mode facts" $ do
            forM_ [("", []), (" READ ONLY", [TxSetReadOnly True]), (" READ WRITE", [TxSetReadOnly False])] $ \(suffix, post) ->
                forM_ ["", " WORK", " TRANSACTION"] $ \middle -> do
                    let tailSql = middle <> suffix <> ";"
                    facts <- parseSingleFacts DuckDB ("START" <> tailSql)
                    begin <- parseSingleFacts DuckDB ("BEGIN" <> tailSql)
                    assertEqual "same transaction opener" (factPreTx begin) (factPreTx facts)
                    assertEqual "access mode" post (factPostTx facts)
                    assertEqual "no barrier" [] (factBarriers facts)
        , sqlitePragmaAndVirtualTableTests
        , postgresRulePartitionAndOnlyTests
        , postgresAssignmentTargetTests
        , duckdbSemanticsTests
        , clickhouseSemanticsTests
        , clickhouseOrderByAllReads
        , builtinFunctionSemanticsTests
        , scopedBarrierSemanticsTests
        , transactionAndSpecialBuiltinSemanticsTests
        , grammarRegressionSemantics
        ]

grammarRegressionSemantics :: TestTree
grammarRegressionSemantics =
    testGroup
        "DML conflict, assignment, and column-binding dependencies"
        [ testCase "SQLite visits every conflict arm and identifies its possible update" $ do
            facts <-
                parseSingleFacts
                    SQLite
                    "INSERT INTO t(c) VALUES(1) ON CONFLICT(a) DO NOTHING ON CONFLICT(b) DO UPDATE SET d=e;"
            case writeFacts facts of
                [dw, update] -> do
                    assertEqual "conflict action" (InsertWrite ConflictUpdate) (dataWriteKind dw)
                    assertEqual "insert columns" [Ident "c"] (dataWriteColumns dw)
                    assertEqual
                        "conflict reads"
                        [Ident "a", Ident "b", Ident "e"]
                        (concatMap readColumns (dataWriteReads dw))
                    assertEqual
                        "possible SQLite UPSERT update"
                        (UpdateWrite UpdateSqliteUpsertRows)
                        (dataWriteKind update)
                    assertEqual "only conflict assignments trigger UPDATE OF" [Ident "d"] (dataWriteColumns update)
                other -> assertFailure ("expected insert and possible update, got " <> show other)
        , testCase "REPLACE keeps source reads before its possible conflict delete" $
            mapM_
                ( \dialect -> do
                    facts <- parseSingleFacts dialect "REPLACE INTO t(a) SELECT a FROM u;"
                    case writeFacts facts of
                        [del, ins] -> do
                            assertEqual
                                "possible delete is explicit"
                                (DeleteWrite DeleteReplaceConflictRows)
                                (dataWriteKind del)
                            assertEqual "followed by insert" (InsertWrite ConflictReplace) (dataWriteKind ins)
                            assertBool "source reads precede both writes" (not (null (dataWriteReads del)))
                            assertEqual "no duplicate source reads" [] (dataWriteReads ins)
                        other -> assertFailure ("expected conflict delete and insert, got " <> show other)
                )
                [SQLite, MySQL, MariaDB]
        , testCase "PostgreSQL inline primary key still implies NOT NULL" $ do
            facts <- parseSingleFacts PostgreSQL "CREATE TABLE t(k TEXT PRIMARY KEY);"
            assertEqual
                "non-SQLite handling unchanged"
                [True]
                (concatMap (map columnNotNull . tableColumns) (tableDefs facts))
        , testCase "PostgreSQL row assignments keep every target column" $ do
            facts <- parseSingleFacts PostgreSQL "UPDATE t SET (a,b) = (SELECT c,d FROM u);"
            case writeFacts facts of
                [dw] -> do
                    assertEqual "assigned columns belong to the target" [Ident "a", Ident "b"] (dataWriteColumns dw)
                    assertEqual "no competing SET target" [] (dataWriteUnqualifiedColumns dw)
                other -> assertFailure ("expected one write, got " <> show other)
        , testCase "DuckDB INSERT OR REPLACE records an update on conflict" $ do
            facts <- parseSingleFacts DuckDB "INSERT OR REPLACE INTO t BY NAME SELECT 1 AS k, 2 AS p;"
            case writeFacts facts of
                [ins, update] -> do
                    assertEqual "probe unique keys" [ReadUniqueConflictKeys] (map readMode (dataWriteReads ins))
                    assertEqual "insert with possible update" (InsertWrite ConflictUpdate) (dataWriteKind ins)
                    assertEqual "update only on conflict" (UpdateWrite UpdateFilteredRows) (dataWriteKind update)
                    assertEqual "supplied columns" [Ident "k", Ident "p"] (dataWriteColumns update)
                other -> assertFailure (show other)
        , testCase "DuckDB BY NAME binds the query's output names" $ do
            facts <- parseSingleFacts DuckDB "INSERT INTO t BY NAME SELECT 1 AS b, 2 AS a;"
            case writeFacts facts of
                [dw] -> assertEqual "named insert columns" [Ident "b", Ident "a"] (dataWriteColumns dw)
                other -> assertFailure ("expected one write, got " <> show other)
        ]

transactionAndSpecialBuiltinSemanticsTests :: TestTree
transactionAndSpecialBuiltinSemanticsTests =
    testGroup
        "Transaction mode and special built-in semantics"
        [ testCase "DuckDB BEGIN/START TRANSACTION READ ONLY/WRITE sets TxSetReadOnly semantics" $ do
            fBegin <- parseSingleFacts DuckDB "BEGIN READ ONLY;"
            assertEqual "BEGIN READ ONLY preTx" [TxBegin BeginError] (factPreTx fBegin)
            assertEqual "BEGIN READ ONLY postTx" [TxSetReadOnly True] (factPostTx fBegin)
            fStart <- parseSingleFacts DuckDB "START TRANSACTION READ WRITE;"
            assertEqual "START TRANSACTION READ WRITE preTx" [TxBegin BeginError] (factPreTx fStart)
            assertEqual "START TRANSACTION READ WRITE postTx" [TxSetReadOnly False] (factPostTx fStart)
        , testCase "PostgreSQL SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY emits session RO effect" $ do
            fRo <- parseSingleFacts PostgreSQL "SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY;"
            assertEqual
                "SET SESSION CHARACTERISTICS READ ONLY"
                [SetVariable ScopeSession (Name [Ident "default_transaction_read_only"]) (SessionBool True)]
                (factSession fRo)
        , testCase "special built-ins preserve read column lineage across clauses" $ do
            fPg <-
                parseSingleFacts
                    PostgreSQL
                    "SELECT SUBSTRING(s FOR n FROM pos), POSITION(a = 1 IN s) FROM t;"
            let pgReadCols = map (\(ReadFact _ _ cols _) -> cols) (readFacts fPg)
            assertEqual
                "PG special built-in reads"
                [[Ident "s", Ident "n", Ident "pos", Ident "a"]]
                pgReadCols
            fMa <- parseSingleFacts MariaDB "SELECT JSON_ARRAYAGG(DISTINCT v ORDER BY v LIMIT k) FROM t;"
            let maReadCols = map (\(ReadFact _ _ cols _) -> cols) (readFacts fMa)
            assertEqual
                "MariaDB JSON_ARRAYAGG LIMIT reads"
                [[Ident "v", Ident "k"]]
                maReadCols
            fRel <- parseSingleFacts MySQL "RELEASE SAVEPOINT sp1;"
            assertEqual "MySQL RELEASE SAVEPOINT" [TxReleaseSavepoint (Ident "sp1")] (factPostTx fRel)
        ]

parseUnits :: SQLDialect -> ByteString -> IO [StatementUnit]
parseUnits dialect sql =
    case parseFrontend (defaultParseOptions dialect) sql of
        Left err -> assertFailure ("parseFrontend failed: " <> show err)
        Right parsed -> pure (parsedUnits parsed)

parseSingleFacts :: SQLDialect -> ByteString -> IO SemanticFacts
parseSingleFacts dialect sql = do
    units <- parseUnits dialect sql
    case units of
        [unit] -> case (unitParseError unit, unitFacts unit) of
            (Just err, _) -> assertFailure ("unexpected parse error: " <> show err)
            (Nothing, Nothing) -> assertFailure "expected unitFacts"
            (Nothing, Just sf) -> pure (factSemantics sf)
        other -> assertFailure ("expected 1 unit, got " <> show (length other))

tableDefs :: SemanticFacts -> [TableDef]
tableDefs facts = [t | DefineTableOp t <- factOps facts]

viewDefs :: SemanticFacts -> [ViewDef]
viewDefs facts = [v | DefineViewOp v <- factOps facts]

triggerDefs :: SemanticFacts -> [TriggerDef]
triggerDefs facts = [t | DefineTriggerOp t <- factOps facts]

readFacts :: SemanticFacts -> [ReadFact]
readFacts facts = [r | ReadOp r <- factOps facts]

writeFacts :: SemanticFacts -> [DataWrite]
writeFacts facts = [w | WriteDataOp w <- factOps facts]

seqWrites :: SemanticFacts -> [SequenceWrite]
seqWrites facts = [sw | WriteSequenceOp sw <- factOps facts]

plainRef :: [Ident] -> NameRef
plainRef parts = NameRef (Name parts) False

-- ---------------------------------------------------------------------------
-- 1. Views & Column Lineage
-- ---------------------------------------------------------------------------

viewAndLineageTests :: TestTree
viewAndLineageTests =
    testGroup
        "Views and column lineage"
        [ testCase "CREATE VIEW records schema reads, projection columns, lineage, and condition columns" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE VIEW v (out_a, out_b) AS SELECT t.a, t.b + 1 FROM t WHERE t.c > 0 ORDER BY t.d;"
            assertEqual "no barriers" [] (factBarriers facts)
            case viewDefs facts of
                [v] -> do
                    assertEqual "view name" (Name [Ident "v"]) (viewName v)
                    assertEqual "not materialized" False (viewMaterialized v)
                    assertEqual "output columns" [Ident "out_a", Ident "out_b"] (viewColumns v)
                    assertEqual "source mode" [ReadSchema] (map readMode (viewSources v))
                    assertEqual
                        "lineage extracted"
                        [ ViewColumnLineage (Ident "out_a") (Just [SourceColumn (plainRef [Ident "t"]) (Ident "a")])
                        , ViewColumnLineage (Ident "out_b") (Just [SourceColumn (plainRef [Ident "t"]) (Ident "b")])
                        ]
                        (viewColumnLineage v)
                    assertEqual
                        "condition columns"
                        [ SourceColumn (plainRef [Ident "t"]) (Ident "c")
                        , SourceColumn (plainRef [Ident "t"]) (Ident "d")
                        ]
                        (viewConditionColumns v)
                other -> assertFailure ("expected 1 view def, got " <> show other)
        , testCase "CREATE MATERIALIZED VIEW reads source data" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE MATERIALIZED VIEW mv AS SELECT id FROM src;"
            assertEqual "no barriers" [] (factBarriers facts)
            case viewDefs facts of
                [v] -> do
                    assertBool "materialized" (viewMaterialized v)
                    assertEqual "source mode" [ReadData] (map readMode (viewSources v))
                other -> assertFailure ("expected 1 matview def, got " <> show other)
        , testCase "CREATE MATERIALIZED VIEW WITH NO DATA does not evaluate nextval" do
            let statement = "CREATE MATERIALIZED VIEW mv AS SELECT pg_catalog.nextval('s') AS n FROM src"
            withData <- parseSingleFacts PostgreSQL (statement <> " WITH DATA;")
            noData <- parseSingleFacts PostgreSQL (statement <> " WITH NO DATA;")
            assertEqual "WITH DATA evaluates nextval" 1 (length (seqWrites withData))
            assertEqual "WITH NO DATA does not advance the sequence" [] (seqWrites noData)
            assertEqual "WITH NO DATA still binds the sequence" [ReadSchema] (map readMode (readFacts noData))
            case viewDefs noData of
                [v] -> do
                    assertEqual "unpopulated" (Just ViewUnpopulated) (viewPopulation v)
                    assertEqual "source mode" [ReadSchema] (map readMode (viewSources v))
                other -> assertFailure ("expected 1 matview def, got " <> show other)
        , testCase "CREATE OR REPLACE VIEW sets orReplace flag" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE OR REPLACE VIEW v AS SELECT a FROM t;"
            case viewDefs facts of
                [v] -> assertBool "orReplace" (viewOrReplace v)
                other -> assertFailure ("expected 1 view def, got " <> show other)
        ]

-- ---------------------------------------------------------------------------
-- 2. Triggers
-- ---------------------------------------------------------------------------

triggerTests :: TestTree
triggerTests =
    testGroup
        "Triggers"
        [ testCase "SQLite CREATE TRIGGER analyzes inline body DML and reads" do
            facts <-
                parseSingleFacts
                    SQLite
                    "CREATE TRIGGER tr AFTER INSERT ON src BEGIN INSERT INTO audit VALUES (NEW.id); END;"
            assertEqual "no barriers" [] (factBarriers facts)
            case triggerDefs facts of
                [tr] -> do
                    assertEqual "timing" TriggerAfter (triggerTiming tr)
                    assertEqual "events" [TriggerInsert] (triggerEvents tr)
                    assertEqual "table" (plainRef [Ident "src"]) (triggerTable tr)
                    case triggerBody tr of
                        TriggerInline effs -> assertBool "non-empty inline effects" (not (null effs))
                        other -> assertFailure ("expected TriggerInline, got " <> show other)
                other -> assertFailure ("expected 1 trigger def, got " <> show other)
        , testCase "PostgreSQL CREATE TRIGGER EXECUTE FUNCTION produces TriggerFunction on target table" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE TRIGGER tr BEFORE UPDATE ON t FOR EACH ROW EXECUTE FUNCTION audit_fn();"
            case triggerDefs facts of
                [tr] -> do
                    assertEqual "timing" TriggerBefore (triggerTiming tr)
                    assertEqual "events" [TriggerUpdate []] (triggerEvents tr)
                    assertEqual "function body" (TriggerFunction (Name [Ident "audit_fn"]) []) (triggerBody tr)
                other -> assertFailure ("expected 1 trigger def, got " <> show other)
        , testCase "MySQL trigger session reads stay fenced outside DDL ops" do
            facts <-
                parseSingleFacts
                    MySQL
                    "CREATE TRIGGER tr AFTER INSERT ON src FOR EACH ROW INSERT INTO audit VALUES(LAST_INSERT_ID());"
            case map triggerBody (triggerDefs facts) of
                [TriggerInline effs] ->
                    assertBool
                        "unmodeled operation has a global fence"
                        ( TriggerBarrier
                            (ScopedBarrier GlobalScope UnsupportedTriggerBodyBarrier (Just "unmodeled operation in trigger body"))
                            `elem` effs
                        )
                other -> assertFailure ("expected one inline trigger, got " <> show other)
        , testCase "MySQL trigger with DDL in body emits UnsupportedTriggerBodyBarrier inside inline effects" do
            facts <-
                parseSingleFacts
                    MySQL
                    "CREATE TRIGGER tr AFTER INSERT ON src FOR EACH ROW BEGIN CREATE TABLE tmp (x INT); END;"
            case triggerDefs facts of
                [tr] -> case triggerBody tr of
                    TriggerInline effs ->
                        assertBool
                            "contains UnsupportedTriggerBodyBarrier"
                            (any isUnsupportedTriggerBarrier effs)
                    other -> assertFailure ("expected TriggerInline, got " <> show other)
                other -> assertFailure ("expected 1 trigger def, got " <> show other)
        ]
    where
        isUnsupportedTriggerBarrier = \case
            TriggerBarrier b -> barrierReason b == UnsupportedTriggerBodyBarrier
            _ -> False

-- ---------------------------------------------------------------------------
-- 3. Sequences, Pure-Table Gating, Routine DDL, Deferred Calls
-- ---------------------------------------------------------------------------

sequenceAndPureTableTests :: TestTree
sequenceAndPureTableTests =
    testGroup
        "Sequences, pure-table gating, and deferred calls"
        [ testCase "PostgreSQL pg_catalog.nextval/setval/currval extract non-transactional sequence ops" do
            fNext <- parseSingleFacts PostgreSQL "SELECT pg_catalog.nextval('s');"
            assertEqual "no barriers" [] (factBarriers fNext)
            assertEqual "nextval write" [SequenceWrite (plainRef [Ident "s"]) False] (seqWrites fNext)

            fQuoted <- parseSingleFacts PostgreSQL "SELECT \"pg_catalog\".\"nextval\"('s');"
            assertEqual "quoted nextval no barriers" [] (factBarriers fQuoted)
            assertEqual "quoted nextval write" [SequenceWrite (plainRef [Ident "s"]) False] (seqWrites fQuoted)

            fCurr <- parseSingleFacts PostgreSQL "SELECT pg_catalog.currval('s');"
            assertEqual "currval no barriers" [] (factBarriers fCurr)
            assertEqual "currval read" [ReadFact (plainRef [Ident "s"]) ReadData [] False] (readFacts fCurr)

            fSet <- parseSingleFacts PostgreSQL "SELECT pg_catalog.setval('s', 42, true);"
            assertEqual "setval no barriers" [] (factBarriers fSet)
            assertEqual "setval write" [SequenceWrite (plainRef [Ident "s"]) False] (seqWrites fSet)
        , testCase "Aggregate and window modifiers require the matching built-in" do
            aggregate <-
                parseSingleFacts PostgreSQL "SELECT pg_catalog.sum(a) FILTER (WHERE b > 0) OVER () FROM t;"
            assertEqual "qualified filtered window" [] (factBarriers aggregate)
            assertEqual "argument and filter" [[Ident "a", Ident "b"]] (map readColumns (readFacts aggregate))
            window <- parseSingleFacts PostgreSQL "SELECT row_number() OVER () FROM t;"
            assertEqual "non-aggregate window" [] (factBarriers window)
            forM_
                [ "SELECT pg_catalog.abs(a) OVER () FROM t;"
                , "SELECT pg_catalog.nextval('s') OVER ();"
                , "SELECT pg_catalog.nextval(DISTINCT 's');"
                , "SELECT pg_catalog.nextval('s') FILTER (WHERE true);"
                ]
                \sql -> do
                    facts <- parseSingleFacts PostgreSQL sql
                    assertEqual "not a plain sequence write" [] (seqWrites facts)
                    assertBool
                        ("expected global barrier: " <> BSC.unpack sql)
                        ( any
                            (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownStatementBarrier)
                            (factBarriers facts)
                        )
        , testCase "unqualified nextval fences conservatively on PostgreSQL" do
            facts <- parseSingleFacts PostgreSQL "SELECT nextval('s');"
            assertEqual "no sequence writes" [] (seqWrites facts)
            assertBool
                "global unknown statement barrier"
                ( any
                    (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownStatementBarrier)
                    (factBarriers facts)
                )
        , testCase "CREATE SEQUENCE is transactional on PostgreSQL and non-transactional on MariaDB" do
            fPg <- parseSingleFacts PostgreSQL "CREATE SEQUENCE s1;"
            assertEqual
                "PG sequence def"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False True False False SequenceOwnerNone)]
                (factOps fPg)
            fOwned <- parseSingleFacts PostgreSQL "CREATE SEQUENCE s1 OWNED BY t.id;"
            assertEqual
                "PG OWNED BY sequence def"
                [ DefineSequenceOp
                    ( SequenceDef
                        (Name [Ident "s1"])
                        False
                        True
                        False
                        False
                        (SequenceOwnerColumn (plainRef [Ident "t"]) (Ident "id"))
                    )
                ]
                (factOps fOwned)
            fNone <- parseSingleFacts PostgreSQL "CREATE SEQUENCE s1 OWNED BY NONE;"
            assertEqual
                "PG OWNED BY NONE sequence def"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False True False False SequenceOwnerNone)]
                (factOps fNone)
            fUnknown <- parseSingleFacts PostgreSQL "CREATE SEQUENCE s1 OWNED BY \"NONE\";"
            assertEqual
                "PG quoted NONE is unknown owner"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False True False False SequenceOwnerUnknown)]
                (factOps fUnknown)
            fMaria <- parseSingleFacts MariaDB "CREATE SEQUENCE s1;"
            assertEqual
                "MariaDB sequence def"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False False False False SequenceOwnerNone)]
                (factOps fMaria)
        , testCase "DuckDB CREATE SEQUENCE distinguishes replacement from a skipped name" do
            skipped <- parseSingleFacts DuckDB "CREATE SEQUENCE IF NOT EXISTS s1;"
            replaced <- parseSingleFacts DuckDB "CREATE OR REPLACE SEQUENCE s1;"
            assertEqual
                "skip does not replace"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False True True False SequenceOwnerNone)]
                (factOps skipped)
            assertEqual
                "replacement is not a skip"
                [DefineSequenceOp (SequenceDef (Name [Ident "s1"]) False True False True SequenceOwnerNone)]
                (factOps replaced)
        , testCase "routine DDL disables COUNT(*) pure-table specialization across the script" do
            unitsClean <-
                parseUnits
                    PostgreSQL
                    ( BSC.unlines
                        [ "CREATE TABLE t (a INT);"
                        , "SELECT COUNT(*) FROM t;"
                        ]
                    )
            case map (fmap factSemantics . unitFacts) unitsClean of
                [Just _, Just fClean] -> do
                    assertEqual "COUNT(*) without routine DDL has no barrier" [] (factBarriers fClean)
                    assertEqual
                        "COUNT(*) without routine DDL uses ReadRowCount"
                        [ReadRowCount]
                        (map readMode (readFacts fClean))
                other -> assertFailure ("unexpected unit count: " <> show (length other))

            unitsWithRoutine <-
                parseUnits
                    PostgreSQL
                    ( BSC.unlines
                        [ "CREATE TABLE t (a INT);"
                        , "CREATE AGGREGATE count(int) (SFUNC = int4pl, STYPE = int);"
                        , "SELECT COUNT(*) FROM t;"
                        ]
                    )
            case map (fmap factSemantics . unitFacts) unitsWithRoutine of
                [Just _, Just _, Just fAfter] ->
                    assertBool "COUNT(*) with routine DDL is fenced" (not (null (factBarriers fAfter)))
                other -> assertFailure ("unexpected unit count: " <> show (length other))
        , testCase "DEFAULT CURRENT_TIMESTAMP fences deferred execution on SQLite, PostgreSQL, and MySQL" do
            mapM_
                ( \dialect -> do
                    facts <- parseSingleFacts dialect "CREATE TABLE t (x TIMESTAMP DEFAULT CURRENT_TIMESTAMP);"
                    assertBool
                        ("expected routine barrier for " <> show dialect)
                        ( any
                            (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownStatementBarrier)
                            (factBarriers facts)
                        )
                )
                [SQLite, PostgreSQL, MySQL]
        , testCase "plain EXPLAIN uses ReadSchema without executing; EXPLAIN ANALYZE executes" do
            fPlain <- parseSingleFacts PostgreSQL "EXPLAIN SELECT pg_catalog.nextval('s') FROM t;"
            assertEqual "plain EXPLAIN has no sequence writes" [] (seqWrites fPlain)
            assertEqual "plain EXPLAIN reads schema" [ReadSchema] (map readMode (readFacts fPlain))

            fAnalyze <- parseSingleFacts PostgreSQL "EXPLAIN ANALYZE SELECT pg_catalog.nextval('s') FROM t;"
            assertEqual
                "EXPLAIN ANALYZE executes nextval"
                [SequenceWrite (plainRef [Ident "s"]) False]
                (seqWrites fAnalyze)
        ]

-- ---------------------------------------------------------------------------
-- 4. MySQL & MariaDB Semantics
-- ---------------------------------------------------------------------------

mysqlFamilyWithPlacementTests :: TestTree
mysqlFamilyWithPlacementTests =
    testGroup
        "MySQL-family DML WITH placement"
        [ testCase "INSERT and REPLACE source CTEs preserve physical dependencies, not shadowed tables" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_ ["INSERT", "REPLACE"] $ \verb -> do
                    let sql =
                            BSC.unlines
                                [ "CREATE TABLE src (id INT PRIMARY KEY, v INT);"
                                , "INSERT INTO src VALUES (1,4);"
                                , "UPDATE src SET v=8 WHERE id=1;"
                                , "CREATE TABLE batch (id INT, v INT);"
                                , "INSERT INTO batch VALUES (1,99);"
                                , "CREATE TABLE sink (id INT PRIMARY KEY, v INT);"
                                , verb <> " INTO sink(id,v) WITH batch AS (SELECT id,v FROM src) SELECT id,v FROM batch;"
                                , "SELECT v FROM sink;"
                                ]
                    parsed <- either (assertFailure . show) pure (parseFrontend (defaultParseOptions dialect) sql)
                    let units = parsedUnits parsed
                    assertEqual "all statements parse" [] [err | unit <- units, Just err <- [unitParseError unit]]
                    let graph = analyzeStatements (parsedInitialSession parsed) units
                        deps = backwardSliceFast 8 graph
                    assertEqual
                        "keep the physical source and its change, not the shadowed table"
                        (IntSet.fromList [1, 2, 3, 6, 7, 8])
                        deps
        , testCase "leading UPDATE and DELETE retain the real CTE source, not a shadowed table" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ "UPDATE sink SET v=(SELECT v FROM batch WHERE batch.id=sink.id) WHERE id IN (SELECT id FROM batch);"
                    , "DELETE FROM sink WHERE id IN (SELECT id FROM batch);"
                    ]
                    $ \stmt -> do
                        let sql =
                                BSC.unlines
                                    [ "CREATE TABLE src (id INT PRIMARY KEY,v INT);"
                                    , "INSERT INTO src VALUES(1,1),(2,0);"
                                    , "UPDATE src SET v=9 WHERE id=2;"
                                    , "CREATE TABLE batch (id INT PRIMARY KEY,v INT);"
                                    , "INSERT INTO batch VALUES(1,99);"
                                    , "CREATE TABLE sink (id INT PRIMARY KEY,v INT);"
                                    , "INSERT INTO sink VALUES(1,0),(2,0);"
                                    , "WITH batch AS (SELECT id,v FROM src WHERE v>5) " <> stmt
                                    , "SELECT id,v FROM sink ORDER BY id;"
                                    ]
                        parsed <- either (assertFailure . show) pure (parseFrontend (defaultParseOptions dialect) sql)
                        let units = parsedUnits parsed
                        assertEqual "all statements parse" [] [err | unit <- units, Just err <- [unitParseError unit]]
                        let graph = analyzeStatements (parsedInitialSession parsed) units
                        assertEqual
                            "keep the source mutation but not the shadowed table"
                            (IntSet.fromList [1, 2, 3, 6, 7, 8, 9])
                            (backwardSliceFast 9 graph)
        ]

mysqlFamilyTransactionCompletionTests :: TestTree
mysqlFamilyTransactionCompletionTests =
    testGroup
        "MySQL-family transaction completion"
        [ testCase "explicit chain and no release retain precise commit and rollback effects" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ ("COMMIT AND NO CHAIN NO RELEASE;", [TxCommit False])
                    , ("COMMIT AND CHAIN NO RELEASE;", [TxCommit True])
                    , ("ROLLBACK AND NO CHAIN NO RELEASE;", [TxRollbackAll])
                    , ("ROLLBACK AND CHAIN NO RELEASE;", [TxRollbackAll, TxBegin BeginIgnore])
                    ]
                    $ \(sql, expected) -> do
                        facts <- parseSingleFacts dialect sql
                        assertEqual "transaction effects" expected (factPostTx facts)
                        assertEqual "no barrier" [] (factBarriers facts)
        , testCase "connection release and unresolved defaults do not claim ordinary completion" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                forM_
                    [ ("COMMIT RELEASE;", "RELEASE ends the current connection")
                    , ("ROLLBACK AND NO CHAIN RELEASE;", "RELEASE ends the current connection")
                    , ("COMMIT NO RELEASE;", "NO RELEASE without an explicit CHAIN mode depends on completion_type")
                    , ("ROLLBACK NO RELEASE;", "NO RELEASE without an explicit CHAIN mode depends on completion_type")
                    ]
                    $ \(sql, message) -> do
                        facts <- parseSingleFacts dialect sql
                        assertEqual "transaction is not guessed" [] (factPostTx facts)
                        assertEqual
                            "explicit conservative boundary"
                            [ScopedBarrier GlobalScope UnsupportedTransactionBarrier (Just message)]
                            (factBarriers facts)
        , testCase "chained COMMIT retains the previous write, not a rolled-back write or unrelated table" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(id INT PRIMARY KEY) ENGINE=InnoDB;"
                            , "CREATE TABLE noise(id INT);"
                            , "START TRANSACTION;"
                            , "INSERT INTO t VALUES(1);"
                            , "COMMIT AND CHAIN NO RELEASE;"
                            , "INSERT INTO t VALUES(2);"
                            , "ROLLBACK AND NO CHAIN NO RELEASE;"
                            , "SELECT id FROM t ORDER BY id;"
                            ]
                parsed <- either (assertFailure . show) pure (parseFrontend (defaultParseOptions dialect) sql)
                let units = parsedUnits parsed
                assertEqual "all statements parse" [] [e | u <- units, Just e <- [unitParseError u]]
                let graph = analyzeStatements (parsedInitialSession parsed) units
                    closure = backwardSliceFast 8 graph
                assertBool
                    "the committed write and chaining command are material"
                    (all (`IntSet.member` closure) [4, 5])
                assertBool "noise and rolled-back write are not needed" (all (`IntSet.notMember` closure) [2, 6])
        ]

mysqlAndMariaDbTests :: TestTree
mysqlAndMariaDbTests =
    testGroup
        "MySQL and MariaDB semantics"
        [ testCase "IGNORE leaves the ON DUPLICATE KEY UPDATE arm active" $
            forM_ [MySQL, MariaDB] $ \dialect -> do
                facts <- parseSingleFacts dialect "INSERT IGNORE t(p) VALUES(7) ON DUPLICATE KEY UPDATE p=7;"
                case writeFacts facts of
                    [ins, update] -> do
                        assertEqual "target" (plainRef [Ident "t"]) (dataWriteTarget ins)
                        assertEqual "insert with duplicate update" (InsertWrite ConflictUpdate) (dataWriteKind ins)
                        assertEqual "possible update" (UpdateWrite UpdateFilteredRows) (dataWriteKind update)
                    other -> assertFailure (show other)
        , testCase "user variables are scoped to UserVariableScope and excluded from table reads" do
            facts <- parseSingleFacts MySQL "SELECT @x := a FROM t WHERE b = @y;"
            assertEqual
                "user variable barriers"
                [ ScopedBarrier
                    (UserVariableScope (Ident "@x"))
                    UnsupportedExpressionBarrier
                    (Just "user variable @x")
                , ScopedBarrier
                    (UserVariableScope (Ident "@y"))
                    UnsupportedExpressionBarrier
                    (Just "user variable @y")
                ]
                (factBarriers facts)
            assertEqual
                "no global barriers"
                False
                (any (\b -> barrierScope b == GlobalScope) (factBarriers facts))
            assertEqual "reads only t" [plainRef [Ident "t"]] (map readSource (readFacts facts))
        , testCase "double-quoted SET string literal unquotes on MySQL" do
            facts <- parseSingleFacts MySQL "SET optimizer_switch=\"semijoin=off\";"
            assertEqual
                "unquoted session text"
                [SetSessionConfigKey "optimizer_switch" (SessionText "semijoin=off")]
                (factSession facts)
            assertEqual
                "only the named optimizer setting is scoped"
                [SessionConfigKeyScope "optimizer_switch"]
                (map barrierScope (factBarriers facts))
        , testCase "implicit commits fire on permanent DDL and not on CREATE TEMPORARY TABLE" do
            fPerm <- parseSingleFacts MySQL "CREATE TABLE t (a INT);"
            assertEqual "pre commit" [TxCommit False] (factPreTx fPerm)
            assertEqual "post commit" [TxCommit False] (factPostTx fPerm)

            fTemp <- parseSingleFacts MySQL "CREATE TEMPORARY TABLE t (a INT);"
            assertEqual "no pre commit on temp" [] (factPreTx fTemp)
            assertEqual "no post commit on temp" [] (factPostTx fTemp)
        , testCase "MySQL ON DUPLICATE KEY UPDATE lifts VALUES(col) marker and tracks stored reads" do
            facts <-
                parseSingleFacts
                    MySQL
                    "INSERT INTO t (id, v) VALUES (1, 2) ON DUPLICATE KEY UPDATE v = VALUES(v) + old_v;"
            assertEqual "no barriers" [] (factBarriers facts)
            case writeFacts facts of
                [w, update] -> do
                    assertEqual "target" (plainRef [Ident "t"]) (dataWriteTarget w)
                    assertEqual "insert list" [Ident "id", Ident "v"] (dataWriteColumns w)
                    assertEqual "possible duplicate update" (UpdateWrite UpdateFilteredRows) (dataWriteKind update)
                    assertEqual "only the assignment" [Ident "v"] (dataWriteColumns update)
                    assertEqual "no duplicated reads" [] (dataWriteReads update)
                    assertBool
                        "reads stored column old_v"
                        ( any
                            (\r -> readSource r == plainRef [Ident "t"] && Ident "old_v" `elem` readColumns r)
                            (dataWriteReads w)
                        )
                other -> assertFailure ("expected insert and possible duplicate update, got " <> show other)
        , testCase
            "MySQL and MariaDB multi-table UPDATE writes all assigned targets and records qualified column reads"
            do
                mapM_
                    ( \dialect -> do
                        facts <-
                            parseSingleFacts
                                dialect
                                "UPDATE t1 JOIN t2 ON t1.id = t2.id SET t1.a = 1, t2.b = 2;"
                        assertEqual "no barriers" [] (factBarriers facts)
                        assertEqual
                            "targets"
                            [plainRef [Ident "t1"], plainRef [Ident "t2"]]
                            (map dataWriteTarget (writeFacts facts))
                        case writeFacts facts of
                            w1 : _ ->
                                assertEqual
                                    "qualified join columns recorded"
                                    [[Ident "id"], [Ident "id"]]
                                    (map readColumns (dataWriteReads w1))
                            [] -> assertFailure "expected writes"
                    )
                    [MySQL, MariaDB]
        , testCase "MariaDB 13.1 UPDATE RETURNING records returned column dependencies" do
            facts <- parseSingleFacts MariaDB "UPDATE t SET v=v+1 WHERE id=1 RETURNING note;"
            assertEqual "no barriers" [] (factBarriers facts)
            case writeFacts facts of
                [w] -> do
                    assertEqual "output" DmlReturning (dataWriteOutput w)
                    assertEqual "no qualified assignments" [] (dataWriteColumns w)
                    assertEqual "unqualified assignment" [Ident "v"] (dataWriteUnqualifiedColumns w)
                    assertBool
                        "returning observes note"
                        ( any
                            (\r -> readSource r == plainRef [Ident "t"] && Ident "note" `elem` readColumns r)
                            (dataWriteReads w)
                        )
                other -> assertFailure ("expected one UPDATE write, got " <> show other)
            old <- parseSingleFacts MariaDB "UPDATE t SET v=v+1 WHERE id=1 RETURNING OLD_VALUE(v);"
            assertBool "not-yet-modeled OLD_VALUE remains conservative" (not (null (factBarriers old)))
        , testCase "PostgreSQL temporal key and PERIOD references retain typed ordered members" do
            let keys = TemporalColumns [Ident "id"] (Ident "valid_at")
            forM_
                [ ("PRIMARY KEY", PrimaryKeyConstraint)
                , ("UNIQUE", UniqueConstraint)
                ]
                $ \(keyword, constraint) -> do
                    facts <-
                        parseSingleFacts
                            PostgreSQL
                            ( "CREATE TABLE parent(id int4range, valid_at daterange, CONSTRAINT k "
                                <> keyword
                                <> "(id, valid_at WITHOUT OVERLAPS));"
                            )
                    case tableDefs facts of
                        [t] -> assertEqual "temporal terminal member" [constraint (Just (Ident "k")) keys] (tableConstraints t)
                        other -> assertFailure (show other)
            forM_ [("(id, PERIOD valid_at)", Just keys), ("", Nothing)] $ \(parentCols, expected) -> do
                facts <-
                    parseSingleFacts
                        PostgreSQL
                        ( "CREATE TABLE child(id int4range, valid_at daterange, FOREIGN KEY(id, PERIOD valid_at) REFERENCES parent"
                            <> parentCols
                            <> ");"
                        )
                case tableDefs facts of
                    [t] -> case tableConstraints t of
                        [ForeignKeyConstraint fk] -> do
                            assertEqual "child temporal key" keys (foreignKeyChildKey fk)
                            assertEqual "explicit versus primary-key selector" expected (foreignKeyParentKey fk)
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
            ordinary <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE TABLE t(period int, PRIMARY KEY(period), FOREIGN KEY(period) REFERENCES p(period));"
            case tableDefs ordinary of
                [t] -> case tableConstraints t of
                    [PrimaryKeyConstraint _ (EqualityColumns [Ident "period"]), ForeignKeyConstraint fk] ->
                        assertEqual
                            "bare PERIOD name is not a marker"
                            (EqualityColumns [Ident "period"])
                            (foreignKeyChildKey fk)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "PostgreSQL temporal grammar is dialect-gated and final-column only" do
            let rejected dialect sql = do
                    units <- parseUnits dialect sql
                    assertBool (show dialect <> " rejects " <> show sql) (any ((/= Nothing) . unitParseError) units)
            forM_ [SQLite, DuckDB, MySQL, MariaDB, ClickHouse] $ \dialect ->
                rejected dialect "CREATE TABLE t(id int, p int, PRIMARY KEY(id, p WITHOUT OVERLAPS));"
            forM_
                [ "CREATE TABLE t(id int4range, p daterange, UNIQUE(id WITHOUT OVERLAPS, p));"
                , "CREATE TABLE t(id int4range, p daterange, UNIQUE(id, (p) WITHOUT OVERLAPS));"
                , "CREATE TABLE t(id int4range, p daterange, FOREIGN KEY(PERIOD p) REFERENCES parent(PERIOD p));"
                , "CREATE TABLE t(id int4range, p daterange, FOREIGN KEY(PERIOD id, p) REFERENCES parent(id, PERIOD p));"
                , "CREATE TABLE t(id int4range, p daterange, FOREIGN KEY(id, PERIOD p) REFERENCES parent(id,p));"
                , "CREATE TABLE t(id int4range, p daterange, FOREIGN KEY(id, PERIOD p) REFERENCES parent(id, PERIOD p) ON DELETE CASCADE);"
                ]
                (rejected PostgreSQL)
        , testCase "MariaDB/MySQL inline KEY sets notNull+PK and named prefix INDEX lifts routine barrier" do
            fKey <- parseSingleFacts MariaDB "CREATE TABLE t (id INT KEY, a VARCHAR(16), INDEX sk (a(4)));"
            assertEqual "no barriers" [] (factBarriers fKey)
            case tableDefs fKey of
                [t] -> do
                    assertEqual "id is not null" [True, False] (map columnNotNull (tableColumns t))
                    assertEqual
                        "constraints include PK and named index"
                        [ PrimaryKeyConstraint Nothing (EqualityColumns [Ident "id"])
                        , IndexConstraint (Just (Ident "sk")) [Ident "a"] (IndexNonUnique PlainIndex)
                        ]
                        (tableConstraints t)
                other -> assertFailure ("expected 1 table def, got " <> show other)
        , testCase "MySQL MODIFY COLUMN AUTO_INCREMENT installs a counter" do
            facts <- parseSingleFacts MySQL "ALTER TABLE t MODIFY COLUMN a INT AUTO_INCREMENT;"
            assertEqual "no barriers" [] (factBarriers facts)
            case factOps facts of
                [ AlterTableOp
                        (AlterTable _ Nothing _ _ [AlterColumn (Ident "a") _ [] Nothing (ReplaceColumnDefinition def)] _)
                    ] ->
                        assertEqual "counter" AutoIncrementDefault (columnDefault def)
                other -> assertFailure (show other)
        , testCase "MariaDB and MySQL ALTER TABLE ALGORITHM=INPLACE scopes barrier to target relation" do
            mapM_
                ( \dialect -> do
                    facts <- parseSingleFacts dialect "ALTER TABLE t ADD d INT, ALGORITHM=INPLACE;"
                    assertEqual
                        "scoped relation barrier"
                        [ ScopedBarrier (RelationScope (plainRef [Ident "t"])) UnknownAlterBarrier (Just "ALGORITHM=INPLACE")
                        ]
                        (factBarriers facts)
                )
                [MariaDB, MySQL]
            -- End-to-end dependency check: ALGORITHM=INPLACE keeps INSERT on t, drops unrelated u.
            let script =
                    BSC.unlines
                        [ "CREATE TABLE u (x INT);"
                        , "INSERT INTO u VALUES (1);"
                        , "CREATE TABLE t (a BLOB) ENGINE=InnoDB;"
                        , "INSERT INTO t VALUES ('a');"
                        , "ALTER TABLE t ADD d INT, ALGORITHM=INPLACE;"
                        ]
            case parseFrontend (defaultParseOptions MariaDB) script of
                Left err -> assertFailure (show err)
                Right parsed -> do
                    let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                        deps = backwardSliceFast 5 graph
                    assertBool "retains CREATE TABLE t" (IntSet.member 3 deps)
                    assertBool "retains INSERT INTO t" (IntSet.member 4 deps)
                    assertBool "isolates unrelated CREATE TABLE u" (not (IntSet.member 1 deps))
                    assertBool "isolates unrelated INSERT INTO u" (not (IntSet.member 2 deps))
        ]

-- ---------------------------------------------------------------------------
-- 5. SQLite PRAGMAs & Virtual Tables
-- ---------------------------------------------------------------------------

sqlitePragmaAndVirtualTableTests :: TestTree
sqlitePragmaAndVirtualTableTests =
    testGroup
        "SQLite PRAGMAs and virtual tables"
        [ testCase "PRAGMA foreign_keys handles boolean spellings and bare reads" do
            fRead <- parseSingleFacts SQLite "PRAGMA foreign_keys;"
            assertEqual "bare read has no session effect" [] (factSession fRead)
            assertEqual "bare read has no barriers" [] (factBarriers fRead)

            fOn <- parseSingleFacts SQLite "PRAGMA foreign_keys = ON;"
            assertEqual "ON sets true" [SetSqliteForeignKeys True] (factSession fOn)
            assertEqual "ON no barriers" [] (factBarriers fOn)

            fOff <- parseSingleFacts SQLite "PRAGMA main.foreign_keys(Off);"
            assertEqual "Off sets false" [SetSqliteForeignKeys False] (factSession fOff)

            fIgnore <- parseSingleFacts SQLite "PRAGMA foreign_key_checks = 1;"
            assertEqual "foreign_key_checks ignored on SQLite" [] (factSession fIgnore)
            assertEqual "foreign_key_checks no barriers" [] (factBarriers fIgnore)
        , testCase "SQLite hidden state: temp_store assignments can clear the TEMP catalog" do
            readFacts' <- parseSingleFacts SQLite "PRAGMA temp_store;"
            assertEqual "bare temp_store read remains unfenced" [] (factBarriers readFacts')
            forM_ ["PRAGMA temp_store = MEMORY;", "PRAGMA temp_store(2);"] \sql -> do
                facts <- parseSingleFacts SQLite sql
                assertEqual "assignment does not claim a modeled storage effect" [] (factSession facts)
                assertEqual
                    "assignment globally protects both TEMP and permanent relations"
                    [GlobalScope]
                    (map barrierScope (factBarriers facts))
        , testCase "SQLite hidden state: unresolved PRAGMA qualifiers are not foreign_keys assignments" do
            facts <- parseSingleFacts SQLite "PRAGMA missing.foreign_keys = OFF;"
            assertEqual "no false SET effect" [] (factSession facts)
            assertEqual "unknown qualifier is fenced" [GlobalScope] (map barrierScope (factBarriers facts))
        , testCase "SQLite hidden state: direct sqlite_sequence access is fenced but CTEs are not" do
            forM_
                [ "SELECT seq FROM sqlite_sequence;"
                , "SELECT seq FROM main.\"SQLITE_SEQUENCE\";"
                , "DELETE FROM main.sqlite_sequence;"
                , "WITH w(x) AS (SELECT 't') DELETE FROM sqlite_sequence WHERE name IN (SELECT x FROM w);"
                ]
                \sql -> do
                    facts <- parseSingleFacts SQLite sql
                    assertEqual "protect sequence effects" [GlobalScope] (map barrierScope (factBarriers facts))
            cte <-
                parseSingleFacts SQLite "WITH sqlite_sequence AS (SELECT 1 AS seq) SELECT seq FROM sqlite_sequence;"
            assertEqual "a CTE of the same name is not the internal table" [] (factBarriers cte)
            postgres <- parseSingleFacts PostgreSQL "SELECT seq FROM sqlite_sequence;"
            assertEqual "the relation name is ordinary in other dialects" [] (factBarriers postgres)
        , testCase "inert storage PRAGMAs record without fence; effectful PRAGMAs stay fenced" do
            fInert <- parseSingleFacts SQLite "PRAGMA journal_mode = 'wal';"
            assertEqual
                "journal_mode recorded"
                [SetVariable ScopeSession (Name [Ident "journal_mode"]) (SessionText "wal")]
                (factSession fInert)
            assertEqual "no barrier" [] (factBarriers fInert)

            fEff <- parseSingleFacts SQLite "PRAGMA recursive_triggers = 1;"
            assertEqual
                "known recursive_triggers value"
                [SetSqliteRecursiveTriggers (Just True)]
                (factSession fEff)
            assertBool
                "recursive_triggers assignment fenced"
                ( any
                    (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownSessionEffectBarrier)
                    (factBarriers fEff)
                )
        , testCase
            "CREATE VIRTUAL TABLE emits FTS3/FTS5 shadow tables linked via partitionParent and isolates unrelated tables"
            do
                fFts3 <- parseSingleFacts SQLite "CREATE VIRTUAL TABLE f USING fts3(a,b);"
                let names = map tableName (tableDefs fFts3)
                assertEqual
                    "fts3 defines main + 5 shadow tables"
                    [ Name [Ident "f"]
                    , Name [Ident "f_content"]
                    , Name [Ident "f_segments"]
                    , Name [Ident "f_segdir"]
                    , Name [Ident "f_docsize"]
                    , Name [Ident "f_stat"]
                    ]
                    names
                assertEqual
                    "shadow tables link to parent f"
                    (replicate 5 (Just (plainRef [Ident "f"])))
                    (map tablePartitionParent (drop 1 (tableDefs fFts3)))
                assertEqual
                    "barrier scoped to relation f"
                    [ ScopedBarrier
                        (RelationScope (plainRef [Ident "f"]))
                        UnknownStatementBarrier
                        (Just "CREATE VIRTUAL TABLE f USING fts3(a,b)")
                    ]
                    (factBarriers fFts3)

                fDbstat <- parseSingleFacts SQLite "CREATE VIRTUAL TABLE vt_no_args USING dbstat;"
                assertEqual
                    "dbstat has no shadow tables"
                    [Name [Ident "vt_no_args"]]
                    (map tableName (tableDefs fDbstat))
        , testCase
            "FTS3 shadow-table dependency slice links INSERT INTO f_segdir to CREATE VIRTUAL TABLE f and INSERT INTO f"
            do
                let script =
                        BSC.unlines
                            [ "CREATE VIRTUAL TABLE other USING fts5(z);"
                            , "INSERT INTO other VALUES ('ignored');"
                            , "CREATE VIRTUAL TABLE f USING fts3(a,b);"
                            , "INSERT INTO f_segdir VALUES (28,0,0,0,'0 0',x'00');"
                            , "INSERT INTO f_segdir VALUES (0,241,0,0,'0 0',x'0001000030310000f1');"
                            , "INSERT INTO f VALUES (0,x'00');"
                            ]
                case parseFrontend (defaultParseOptions SQLite) script of
                    Left err -> assertFailure (show err)
                    Right parsed -> do
                        let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                            deps = backwardSliceFast 6 graph
                        assertBool "retains CREATE VIRTUAL TABLE f" (IntSet.member 3 deps)
                        assertBool "retains first INSERT INTO f_segdir" (IntSet.member 4 deps)
                        assertBool "retains second INSERT INTO f_segdir" (IntSet.member 5 deps)
                        assertBool "excludes unrelated virtual table other" (not (IntSet.member 1 deps))
                        assertBool "excludes unrelated insert into other" (not (IntSet.member 2 deps))
        ]

-- ---------------------------------------------------------------------------
-- 6. PostgreSQL Rules, Partitioning, ONLY, Writable CTEs, DEFAULT, Constraints
-- ---------------------------------------------------------------------------

postgresAssignmentTargetTests :: TestTree
postgresAssignmentTargetTests =
    testGroup
        "PostgreSQL assignment targets"
        [ testCase "a path writes the root column and reads the old value and bound" $ do
            facts <-
                parseSingleFacts PostgreSQL "UPDATE ONLY t AS u SET (t.a[(SELECT pos FROM cfg)], p.x) = ROW(7,8);"
            case writeFacts facts of
                [w] -> do
                    assertEqual "resolved update table" (plainRef [Ident "t"]) (dataWriteTarget w)
                    assertEqual "root columns, never field names" [Ident "t", Ident "p"] (dataWriteColumns w)
                    assertEqual "WHERE-free update still visits every row" (UpdateWrite UpdateAllRows) (dataWriteKind w)
                    assertBool "old values are read from the ONLY target" $
                        any
                            (\r -> readSource r == plainRef [Ident "t"] && readOnly r && readColumns r == [Ident "t", Ident "p"])
                            (dataWriteReads w)
                    assertRead w "cfg" "pos"
                other -> assertFailure (show other)
        , testCase "the UPDATE target is not rebound to a same-named FROM table" $ do
            facts <-
                parseSingleFacts PostgreSQL "UPDATE t SET a[1]=7 FROM other.t WHERE public.t.id=other.t.id;"
            case writeFacts facts of
                [w] -> do
                    assertEqual "actual UPDATE target" (plainRef [Ident "t"]) (dataWriteTarget w)
                    assertRead w "t" "a"
                    assertRead w "t" "id"
                other -> assertFailure (show other)
        , testCase "ON CONFLICT and MERGE retain old roots and bound expressions" $ do
            let cases =
                    [
                        ( "INSERT INTO t(id) VALUES(1) ON CONFLICT(id) DO UPDATE SET a[(SELECT pos FROM cfg)]=8;"
                        , [UpdateWrite UpdateFilteredRows]
                        )
                    , ("MERGE INTO t USING cfg ON t.id=cfg.id WHEN MATCHED THEN UPDATE SET a[cfg.pos]=8;", [])
                    ]
            forM_ cases $ \(sql, otherWrites) -> do
                facts <- parseSingleFacts PostgreSQL sql
                case writeFacts facts of
                    w : ws -> do
                        assertEqual "possible update after the insert" otherWrites (map dataWriteKind ws)
                        assertRead w "t" "a"
                        assertRead w "cfg" "pos"
                    other -> assertFailure (show other)
        , testCase "a same-named CTE does not hide UPDATE or MERGE predicate reads"
            $ forM_
                [ "WITH t AS (SELECT 1 AS pos) UPDATE t SET a[(SELECT pos FROM t)]=7 WHERE p;"
                , "WITH t AS (SELECT 99 AS ignored) MERGE INTO t AS dst USING (SELECT 1 AS id) AS src ON dst.id=src.id WHEN MATCHED AND dst.p THEN UPDATE SET a[1]=7;"
                ]
            $ \stmt -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(id INT,p BOOLEAN,a INT[]);"
                            , "INSERT INTO t VALUES(1,FALSE,ARRAY[1,2]);"
                            , "UPDATE t SET p=TRUE;"
                            , stmt
                            , "SELECT a FROM t;"
                            ]
                assertSliceStatements sql 5 [1, 2, 3, 4, 5]
        , testCase "conflict keys do not narrow a whole-row bound read" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT PRIMARY KEY,n INT,a INT[]);"
                        , "INSERT INTO t VALUES(1,1,ARRAY[1,2]);"
                        , "UPDATE t SET n=2 WHERE id=1;"
                        , "INSERT INTO t(id) VALUES(1) ON CONFLICT(id) DO UPDATE SET a[(SELECT x.n FROM (SELECT * FROM t WHERE id=1) x)]=7;"
                        , "SELECT a FROM t;"
                        ]
            assertSliceStatements sql 5 [1, 2, 3, 4, 5]
        , testCase "a conflict bound can read the aliased old composite row" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT PRIMARY KEY,n INT,a INT[]);"
                        , "INSERT INTO t VALUES(1,1,ARRAY[1,2]);"
                        , "UPDATE t SET n=2;"
                        , "WITH t AS (SELECT 1) INSERT INTO t AS dst(id) VALUES(1) ON CONFLICT(id) DO UPDATE SET a[(dst.*).n]=7;"
                        , "SELECT a FROM t;"
                        ]
            assertSliceStatements sql 5 [1, 2, 3, 4, 5]
        , testCase
            "bare composite assignment bounds read a relation field in UPDATE, MERGE and conflict UPDATE"
            $ forM_
                [ "UPDATE t AS dst SET a[(dst).n]=7;"
                , "MERGE INTO t AS dst USING (SELECT 1 AS id) src ON dst.id=src.id WHEN MATCHED THEN UPDATE SET a[((dst)).n]=7;"
                , "INSERT INTO t AS dst(id) VALUES(1) ON CONFLICT(id) DO UPDATE SET a[(dst).n]=7;"
                ]
            $ \stmt -> do
                let sql =
                        BSC.unlines
                            [ "CREATE TABLE t(id INT PRIMARY KEY,n INT,a INT[]);"
                            , "INSERT INTO t VALUES(1,1,ARRAY[1,2]);"
                            , "UPDATE t SET n=2;"
                            , "CREATE TABLE noise(x INT);"
                            , stmt
                            , "SELECT a FROM t;"
                            ]
                assertSliceStatements sql 6 [1, 2, 3, 5, 6]
        , testCase "bare composite assignment bounds also preserve a real column that shadows the alias" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TYPE pair AS (n INT);"
                        , "CREATE TABLE t(id INT PRIMARY KEY,n INT,dst pair,a INT[]);"
                        , "INSERT INTO t VALUES(1,1,ROW(1),ARRAY[1,2]);"
                        , "UPDATE t SET dst=ROW(2);"
                        , "UPDATE t AS dst SET a[(dst).n]=7;"
                        , "SELECT a FROM t;"
                        ]
            assertSliceStatements sql 6 [1, 2, 3, 4, 5, 6]
        , testCase "bare composite assignment bounds respect inner aliases" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT PRIMARY KEY,n INT,a INT[]);"
                        , "INSERT INTO t VALUES(1,1,ARRAY[1,2]);"
                        , "UPDATE t SET n=2;"
                        , "CREATE TABLE cfg(n INT);"
                        , "INSERT INTO cfg VALUES(1);"
                        , "UPDATE cfg SET n=2;"
                        , "UPDATE t AS dst SET a[(SELECT (dst).n FROM cfg AS dst)]=7;"
                        , "SELECT a FROM t;"
                        ]
            assertSliceStatements sql 8 [1, 2, 4, 5, 6, 7, 8]
        , testCase "an unconditional partial update keeps old values and source-bound writes" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE t(id INT PRIMARY KEY,a INT[]);"
                        , "INSERT INTO t VALUES(1,ARRAY[1,2]);"
                        , "UPDATE t SET a=ARRAY[7,8];"
                        , "CREATE TABLE cfg(pos INT);"
                        , "INSERT INTO cfg VALUES(1);"
                        , "UPDATE cfg SET pos=2;"
                        , "CREATE TABLE noise(x INT);"
                        , "INSERT INTO noise VALUES(100);"
                        , "UPDATE t SET a[(SELECT pos FROM cfg)]=9;"
                        , "SELECT a FROM t;"
                        ]
            assertSliceStatements sql 10 [1, 2, 3, 4, 5, 6, 9, 10]
        ]
    where
        assertSliceStatements sql target expected = do
            parsed <- either (assertFailure . show) pure (parseFrontend (defaultParseOptions PostgreSQL) sql)
            let units = parsedUnits parsed
            assertEqual "all statements parse" [] [e | u <- units, Just e <- [unitParseError u]]
            let graph = analyzeStatements (parsedInitialSession parsed) units
            assertEqual "material dependencies" (IntSet.fromList expected) (backwardSliceFast target graph)
        assertRead w table column =
            assertBool "column retained as a data read" $
                any
                    ( \r ->
                        readSource r == plainRef [Ident table]
                            && readMode r == ReadData
                            && Ident column `elem` readColumns r
                    )
                    (dataWriteReads w)

postgresRulePartitionAndOnlyTests :: TestTree
postgresRulePartitionAndOnlyTests =
    testGroup
        "PostgreSQL rules, partitioning, ONLY, writable CTEs, and constraints"
        [ testCase "CREATE OR REPLACE RULE scopes barrier to target table and isolates unrelated tables" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE OR REPLACE RULE v1 AS ON INSERT TO v0 DO INSTEAD NOTIFY COMPRESSION;"
            assertEqual
                "schema read on v0"
                [ReadFact (plainRef [Ident "v0"]) ReadSchema [] False]
                (readFacts facts)
            assertEqual
                "relation-scoped barrier on v0"
                [ScopedBarrier (RelationScope (plainRef [Ident "v0"])) UnknownDDLBarrier (Just "CREATE RULE on v0")]
                (factBarriers facts)

            let script =
                    BSC.unlines
                        [ "CREATE TABLE unrelated (x INT);"
                        , "INSERT INTO unrelated VALUES (1);"
                        , "CREATE TABLE v0 (v4 INT, v3 INT UNIQUE);"
                        , "CREATE OR REPLACE RULE v1 AS ON INSERT TO v0 DO INSTEAD NOTIFY COMPRESSION;"
                        , "WITH v2 AS (INSERT INTO v0 VALUES (0, 1)) DELETE FROM v0 WHERE v3 = 1;"
                        ]
            case parseFrontend (defaultParseOptions PostgreSQL) script of
                Left err -> assertFailure (show err)
                Right parsed -> do
                    let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                        deps = backwardSliceFast 5 graph
                    assertBool "retains CREATE TABLE v0" (IntSet.member 3 deps)
                    assertBool "retains CREATE OR REPLACE RULE v1" (IntSet.member 4 deps)
                    assertBool "excludes unrelated table" (not (IntSet.member 1 deps))
                    assertBool "excludes unrelated insert" (not (IntSet.member 2 deps))
        , testCase "CREATE RULE with cross-table DML action scopes barriers to both target and action table" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE RULE r AS ON INSERT TO t1 DO ALSO INSERT INTO t2 VALUES (1);"
            let scopes = map barrierScope (factBarriers facts)
            assertBool "scopes t1" (RelationScope (plainRef [Ident "t1"]) `elem` scopes)
            assertBool "scopes t2" (RelationScope (plainRef [Ident "t2"]) `elem` scopes)
            assertBool "no global barrier" (GlobalScope `notElem` scopes)
        , testCase "ONLY modifier sets readOnly and dataWriteOnly flags" do
            fSel <- parseSingleFacts PostgreSQL "SELECT a FROM ONLY t;"
            assertEqual "SELECT ONLY" [True] (map readOnly (readFacts fSel))

            fSelParen <- parseSingleFacts PostgreSQL "SELECT a FROM ONLY (t);"
            assertEqual "SELECT ONLY (t)" [True] (map readOnly (readFacts fSelParen))

            fTblOnly <- parseSingleFacts PostgreSQL "TABLE ONLY (t);"
            assertEqual "TABLE ONLY (t)" [True] (map readOnly (readFacts fTblOnly))

            fUpd <- parseSingleFacts PostgreSQL "UPDATE ONLY t SET a = 1;"
            assertEqual "UPDATE ONLY" [True] (map dataWriteOnly (writeFacts fUpd))

            fUpdParen <- parseSingleFacts PostgreSQL "UPDATE ONLY (t) SET a = 1;"
            assertEqual "UPDATE ONLY (t)" [True] (map dataWriteOnly (writeFacts fUpdParen))

            fDel <- parseSingleFacts PostgreSQL "DELETE FROM ONLY t WHERE a = 1;"
            assertEqual "DELETE ONLY" [True] (map dataWriteOnly (writeFacts fDel))

            fDelParen <- parseSingleFacts PostgreSQL "DELETE FROM ONLY (t) WHERE a = 1;"
            assertEqual "DELETE ONLY (t)" [True] (map dataWriteOnly (writeFacts fDelParen))

            fMrg <-
                parseSingleFacts
                    PostgreSQL
                    "MERGE INTO ONLY (t) m USING ONLY (u) s ON m.id = s.id WHEN MATCHED THEN DELETE;"
            assertEqual "MERGE target ONLY" [True] (map dataWriteOnly (writeFacts fMrg))
            assertEqual
                "MERGE target and USING ONLY (u) reads"
                [(plainRef [Ident "t"], True), (plainRef [Ident "u"], True)]
                [(readSource r, readOnly r) | w <- writeFacts fMrg, r <- dataWriteReads w]

            fTrunc <- parseSingleFacts PostgreSQL "TRUNCATE t1, ONLY (t2);"
            assertEqual "TRUNCATE mixed ONLY" [False, True] (map dataWriteOnly (writeFacts fTrunc))
        , testCase "writable CTE WITH ... DELETE emits CTE ops before outer DELETE" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "WITH v2 AS (INSERT INTO v0 VALUES (0)) DELETE FROM v0 WHERE v3 = 1;"
            assertEqual
                "op order"
                [InsertWrite ConflictError, DeleteWrite DeleteFilteredRows]
                (map dataWriteKind (writeFacts facts))
        , testCase "UPDATE SET col = DEFAULT does not emit phantom default column read" do
            facts <- parseSingleFacts PostgreSQL "UPDATE t0 SET c0 = DEFAULT WHERE c1 > 0;"
            case writeFacts facts of
                [w] ->
                    assertBool
                        "no phantom default column"
                        (all (\r -> Ident "default" `notElem` readColumns r) (dataWriteReads w))
                other -> assertFailure ("expected 1 write, got " <> show other)
        , testCase "inline CONSTRAINT name PRIMARY KEY preserves constraint name" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "CREATE TABLE t (id INT CONSTRAINT t_pk PRIMARY KEY, v TEXT NOT NULL);"
            case tableDefs facts of
                [t] ->
                    assertEqual
                        "named PK constraint"
                        [PrimaryKeyConstraint (Just (Ident "t_pk")) (EqualityColumns [Ident "id"])]
                        (tableConstraints t)
                other -> assertFailure ("expected 1 table def, got " <> show other)
        , testCase "GROUPING SETS with nested ROLLUP/CUBE emits no spurious routine barrier" do
            facts <-
                parseSingleFacts
                    PostgreSQL
                    "SELECT v1 FROM v0 GROUP BY ROLLUP (v1), GROUPING SETS (ROLLUP (v1), CUBE (v1));"
            assertEqual "no barriers" [] (factBarriers facts)
        ]

-- ---------------------------------------------------------------------------
-- 7. DuckDB Semantics
-- ---------------------------------------------------------------------------

duckdbSemanticsTests :: TestTree
duckdbSemanticsTests =
    testGroup
        "DuckDB semantics"
        [ testCase "file table functions extract file paths as ReadOp without barriers" do
            f1 <- parseSingleFacts DuckDB "SELECT * FROM read_parquet('data.parquet') AS p;"
            assertEqual "no barriers" [] (factBarriers f1)
            assertEqual "single file" [plainRef [Ident "data.parquet"]] (map readSource (readFacts f1))

            f2 <- parseSingleFacts DuckDB "SELECT * FROM read_csv(['f1.csv', 'f2.csv']);"
            assertEqual "no barriers" [] (factBarriers f2)
            assertEqual
                "multiple files"
                [plainRef [Ident "f1.csv"], plainRef [Ident "f2.csv"]]
                (map readSource (readFacts f2))

            f3 <- parseSingleFacts DuckDB "SELECT * FROM read_csv('data.csv', delim = '|', nullstr = 'NA');"
            assertEqual "no barriers" [] (factBarriers f3)
            assertEqual "named options file" [plainRef [Ident "data.csv"]] (map readSource (readFacts f3))
        , testCase "DuckDB implicit MERGE updates the derived source's effective names" do
            forM_
                [ ("(SELECT 7 AS j) s", ["j"])
                , ("(SELECT 7 AS old, 9 AS i) s(J)", ["j", "i"])
                , ("(SELECT 7 AS j, 9 AS j) s(i)", ["i", "j"])
                ]
                $ \(source, expected) -> do
                    facts <-
                        parseSingleFacts
                            DuckDB
                            ("MERGE INTO t USING " <> source <> " ON true WHEN MATCHED THEN UPDATE BY NAME;")
                    assertEqual "target columns" [map Ident expected] (map dataWriteColumns (writeFacts facts))
        , testCase "DuckDB MERGE USING reads the written keys on both inputs" do
            facts <-
                parseSingleFacts
                    DuckDB
                    "MERGE INTO dst d USING src s USING (id, k) WHEN MATCHED THEN UPDATE SET val=s.payload;"
            assertEqual "no barriers" [] (factBarriers facts)
            case writeFacts facts of
                [dw] ->
                    assertEqual
                        "target keys and order-sensitive source keys and payload"
                        [ ReadFact (plainRef [Ident "dst"]) ReadData [Ident "id", Ident "k"] False
                        , ReadFact (plainRef [Ident "src"]) ReadScanOrder [Ident "id", Ident "k", Ident "payload"] False
                        ]
                        [r {readColumns = sort (readColumns r)} | r <- dataWriteReads dw]
                other -> assertFailure (show other)
        , testCase "GROUP BY ALL does not emit a phantom column named all" do
            facts <- parseSingleFacts DuckDB "SELECT a FROM t GROUP BY ALL;"
            assertEqual "no barriers" [] (factBarriers facts)
            assertEqual
                "only column a can supply a stored representative"
                [ReadFact (plainRef [Ident "t"]) (ReadScanOrderIfStoragePeers [Ident "a"]) [Ident "a"] False]
                (readFacts facts)
        , testCase "USE catalog.schema emits two-part SetNamespace" do
            facts <- parseSingleFacts DuckDB "USE cat.sch;"
            assertEqual "no barriers" [] (factBarriers facts)
            assertEqual
                "SetNamespace"
                [SetNamespace ScopeSession [Ident "cat", Ident "sch"]]
                (factSession facts)
        , testCase "END commits and PRAGMA foreign_key_checks sets session FK checks declaratively" do
            fEnd <- parseSingleFacts DuckDB "END;"
            assertEqual "END post-tx commit" [TxCommit False] (factPostTx fEnd)

            fStart <- parseSingleFacts DuckDB "START TRANSACTION;"
            assertEqual "START TRANSACTION BeginError" [TxBegin BeginError] (factPreTx fStart)

            fFk <- parseSingleFacts DuckDB "PRAGMA foreign_key_checks = 1;"
            assertEqual
                "DuckDB SetForeignKeyChecks"
                [SetForeignKeyChecks ScopeSession True]
                (factSession fFk)
        ]

-- ---------------------------------------------------------------------------
-- 8. ClickHouse Semantics
-- ---------------------------------------------------------------------------

clickhouseOrderByAllReads :: TestTree
clickhouseOrderByAllReads =
    testCase "ClickHouse ORDER BY ALL keeps projection keys and possible physical all column"
        $ forM_
            [ ("label", "label,id", "")
            , ("`all`", "id", " SETTINGS enable_order_by_all=0")
            ]
        $ \(key, projection, settings) -> do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE words(id UInt8,label UInt8,`all` UInt8) ENGINE=MergeTree ORDER BY id;"
                        , "INSERT INTO words VALUES (1,2,2),(2,3,3);"
                        , "UPDATE words SET " <> key <> "=0 WHERE id=2;"
                        , "CREATE TABLE unrelated(x Int32) ENGINE=Memory;"
                        , "CREATE VIEW chosen AS SELECT "
                            <> projection
                            <> " FROM words ORDER BY ALL LIMIT 1"
                            <> settings
                            <> ";"
                        , "SELECT id FROM chosen;"
                        ]
            parsed <- either (assertFailure . show) pure (parseFrontend (defaultParseOptions ClickHouse) sql)
            let units = parsedUnits parsed
                graph = analyzeStatements (parsedInitialSession parsed) units
            assertEqual "all statements parse" [] [e | u <- units, Just e <- [unitParseError u]]
            assertEqual "material dependencies" (IntSet.fromList [1, 2, 3, 5, 6]) (backwardSliceFast 6 graph)

clickhouseSemanticsTests :: TestTree
clickhouseSemanticsTests =
    testGroup
        "ClickHouse semantics"
        [ testCase "OPTIMIZE TABLE ... FINAL and PARTITION ... FINAL scope barrier to target table" do
            f1 <- parseSingleFacts ClickHouse "OPTIMIZE TABLE dst FINAL;"
            assertEqual "reads dst" [ReadFact (plainRef [Ident "dst"]) ReadData [] False] (readFacts f1)
            assertEqual
                "relation-scoped barrier"
                [ScopedBarrier (RelationScope (plainRef [Ident "dst"])) UnknownAlterBarrier (Just "OPTIMIZE TABLE")]
                (factBarriers f1)

            f2 <- parseSingleFacts ClickHouse "OPTIMIZE TABLE dst PARTITION '2020' FINAL;"
            assertEqual
                "partition optimize reads dst"
                [ReadFact (plainRef [Ident "dst"]) ReadData [] False]
                (readFacts f2)
            assertEqual
                "partition optimize scoped barrier"
                [ScopedBarrier (RelationScope (plainRef [Ident "dst"])) UnknownAlterBarrier (Just "OPTIMIZE TABLE")]
                (factBarriers f2)
        , testCase "ARRAY JOIN reads array column from source table instead of phantom table" do
            facts <-
                parseSingleFacts
                    ClickHouse
                    "SELECT id, tag, score FROM events ARRAY JOIN tags AS tag PREWHERE score > 0 WHERE id > 0;"
            assertEqual "no barriers" [] (factBarriers facts)
            assertEqual "single source table" [plainRef [Ident "events"]] (map readSource (readFacts facts))
            case readFacts facts of
                [r] -> assertBool "tags recorded as column" (Ident "tags" `elem` readColumns r)
                other -> assertFailure ("expected 1 read fact, got " <> show other)
        , testCase "ORDER BY tuple() and two-argument CAST(x, 'Type') emit no spurious routine barriers" do
            f1 <-
                parseSingleFacts
                    ClickHouse
                    "CREATE TABLE t (k UInt64, x Nullable(UInt8)) ENGINE = MergeTree ORDER BY (k, CAST(x, 'UInt8'));"
            assertEqual "no barriers on 2-arg CAST in ORDER BY" [] (factBarriers f1)

            f2 <-
                parseSingleFacts
                    ClickHouse
                    "CREATE TABLE t (a Int32) ENGINE = MergeTree ORDER BY tuple();"
            assertEqual "no barriers on ORDER BY tuple()" [] (factBarriers f2)
        , testCase "ClickHouse BEGIN TRANSACTION/COMMIT/ROLLBACK emit empty tx effects declaratively" do
            fBeg <- parseSingleFacts ClickHouse "BEGIN TRANSACTION;"
            assertEqual "BEGIN TRANSACTION preTx empty" [] (factPreTx fBeg)
            fCom <- parseSingleFacts ClickHouse "COMMIT;"
            assertEqual "COMMIT postTx empty" [] (factPostTx fCom)
            fRol <- parseSingleFacts ClickHouse "ROLLBACK;"
            assertEqual "ROLLBACK postTx empty" [] (factPostTx fRol)
        ]

builtinFunctionSemanticsTests :: TestTree
builtinFunctionSemanticsTests =
    testGroup
        "Built-in semantics and barrier discipline"
        [ testCase
            "pure deterministic, volatile read-only, ClickHouse combinators, and keyword built-ins emit zero global barriers"
            do
                let checkNoBarrier dialect sql = do
                        facts <- parseSingleFacts dialect sql
                        assertEqual (show dialect <> " " <> BSC.unpack sql) [] (factBarriers facts)
                checkNoBarrier
                    PostgreSQL
                    "SELECT abs(a), CURRENT_TIMESTAMP, pg_stat_get_buf_alloc(0), EXTRACT(YEAR FROM d), XMLELEMENT(NAME r, a), JSON_OBJECT('k' VALUE a) FROM t;"
                checkNoBarrier
                    MySQL
                    "SELECT UPPER(s), NOW(), JSON_VALUE(doc, '$.a' RETURNING SIGNED DEFAULT 0 ON EMPTY), x FROM t, JSON_TABLE(doc, '$[*]' COLUMNS (x INT PATH '$.x')) AS jt;"
                checkNoBarrier
                    MariaDB
                    "SELECT SUBSTRING(s FROM 1 FOR 2), MEDIAN(x) WITHIN GROUP (ORDER BY x) OVER () FROM t;"
                checkNoBarrier SQLite "SELECT lower(s), CURRENT_TIMESTAMP, total(x) FROM t;"
                checkNoBarrier
                    DuckDB
                    "SELECT list_transform(xs, x -> x + 1), first_value(x IGNORE NULLS) OVER (), TODAY() FROM t;"
                checkNoBarrier ClickHouse "SELECT sumIf(x, p), quantileExactState(0.5)(x), now() FROM t;"
        , testCase "PostgreSQL vendor-only function names retain unknown effects" do
            forM_
                [ "SELECT median(x) FROM t;"
                , "SELECT log2(x) FROM t;"
                , "SELECT std(x) FROM t;"
                , "SELECT substring_index(s, '.', 1) FROM t;"
                , "SELECT substr_count(s, '.') FROM t;"
                , "SELECT isinf(x) FROM t;"
                , "SELECT isnan(x) FROM t;"
                , "SELECT group_concat(s) FROM t;"
                ]
                $ \sql -> do
                    facts <- parseSingleFacts PostgreSQL sql
                    assertEqual (BSC.unpack sql) [UnknownStatementBarrier] (map barrierReason (factBarriers facts))
            forM_
                [ "SELECT stddev(x), percentile_cont(0.5) WITHIN GROUP (ORDER BY x) FROM t;"
                , "SELECT log(2, x), log10(x), isfinite(d), split_part(s, '.', 1) FROM t;"
                ]
                $ \sql -> do
                    facts <- parseSingleFacts PostgreSQL sql
                    assertEqual (BSC.unpack sql) [] (factBarriers facts)
        , testCase "catalog lookups and SQL text arguments can read unmentioned objects" do
            forM_
                [ (DuckDB, "SELECT pg_get_viewdef(1);")
                , (DuckDB, "SELECT system.pg_get_constraintdef(1, true);")
                , (DuckDB, "SELECT format_type(1, -1);")
                , (DuckDB, "SELECT get_block_size('memory');")
                , (PostgreSQL, "SELECT to_regclass('t');")
                , (PostgreSQL, "SELECT pg_catalog.pg_get_viewdef('v'::regclass);")
                , (PostgreSQL, "SELECT pg_get_serial_sequence('t','a');")
                , (PostgreSQL, "SELECT pg_relation_size('t');")
                , (PostgreSQL, "SELECT pg_input_is_valid('ok','mood');")
                , (PostgreSQL, "SELECT * FROM ts_stat('SELECT v FROM docs');")
                , (PostgreSQL, "SELECT ts_rewrite('foo'::tsquery, 'SELECT a,b FROM rules');")
                ]
                \(dialect, sql) -> do
                    facts <- parseSingleFacts dialect sql
                    assertBool (BSC.unpack sql) (any ((== GlobalScope) . barrierScope) (factBarriers facts))
            forM_ [DuckDB, PostgreSQL] \dialect -> do
                facts <- parseSingleFacts dialect "SELECT pg_typeof(1), pg_size_pretty(CAST(1024 AS BIGINT));"
                assertEqual "ordinary scalar introspection stays precise" [] (factBarriers facts)
        , testCase "SQLite hidden state: connection counters retain an ordering barrier" do
            forM_ ["changes()", "total_changes()", "last_insert_rowid()"] \fn -> do
                facts <- parseSingleFacts SQLite ("SELECT " <> fn <> ";")
                assertEqual (BSC.unpack fn) [GlobalScope] (map barrierScope (factBarriers facts))
            randomFacts <- parseSingleFacts SQLite "SELECT random();"
            assertEqual "unrelated volatile scalar stays unfenced" [] (factBarriers randomFacts)
        , testCase "dialect-scoped niladic built-ins read columns in non-supporting dialects" do
            fSqlite <- parseSingleFacts SQLite "SELECT localtime, current_catalog FROM t;"
            assertEqual
                "SQLite treats localtime and current_catalog as columns"
                [ReadFact (plainRef [Ident "t"]) ReadData [Ident "localtime", Ident "current_catalog"] False]
                (readFacts fSqlite)
            assertEqual "SQLite reads emit no barriers" [] (factBarriers fSqlite)

            fPg <- parseSingleFacts PostgreSQL "SELECT LOCALTIME, CURRENT_CATALOG FROM t;"
            assertEqual
                "PostgreSQL recognizes LOCALTIME and CURRENT_CATALOG as niladic built-ins"
                [ReadFact (plainRef [Ident "t"]) ReadData [] False]
                (readFacts fPg)
            assertEqual "PG niladic built-ins emit no barriers" [] (factBarriers fPg)
        , testCase
            "routine DDL shadowing, ExternalIO, and SessionEffect built-ins stay conservatively fenced"
            do
                let assertHasUnknownBarrier facts label =
                        assertBool
                            ("expected UnknownStatementBarrier for " <> label)
                            ( any
                                (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownStatementBarrier)
                                (factBarriers facts)
                            )
                mapM_
                    ( \(d, sql) -> parseSingleFacts d sql >>= \f -> assertHasUnknownBarrier f (show d <> ": " <> BSC.unpack sql)
                    )
                    [ (PostgreSQL, "SELECT custom_udf(a) FROM t;")
                    , (PostgreSQL, "SELECT pg_read_file('/etc/passwd');")
                    , (PostgreSQL, "SELECT pg_sleep(1);")
                    , (PostgreSQL, "SELECT set_config('search_path', 'public', true);")
                    , (MySQL, "SELECT LOAD_FILE('/tmp/x');")
                    , (MySQL, "SELECT GET_LOCK('k', 1);")
                    , (SQLite, "SELECT load_extension('foo');")
                    , (SQLite, "SELECT usleep(10);")
                    , (DuckDB, "SELECT write_log('hi');")
                    , (DuckDB, "SELECT getenv('HOME');")
                    , (ClickHouse, "SELECT sleep(1);")
                    , (ClickHouse, "SELECT arrayJoin([1, 2]);")
                    ]

                fDynParquet <- parseSingleFacts DuckDB "SELECT * FROM read_parquet(dynamic_path_col);"
                assertBool
                    "dynamic read_parquet emits UnmodeledRelationSourceBarrier"
                    ( any
                        (\b -> barrierScope b == GlobalScope && barrierReason b == UnmodeledRelationSourceBarrier)
                        (factBarriers fDynParquet)
                    )

                units <-
                    parseUnits
                        PostgreSQL
                        ( BSC.unlines
                            [ "CREATE TABLE t (x INT);"
                            , "CREATE FUNCTION abs(INT) RETURNS INT AS 'SELECT 1;' LANGUAGE SQL;"
                            , "SELECT abs(x) FROM t;"
                            ]
                        )
                case map (fmap factSemantics . unitFacts) units of
                    [Just _, Just _, Just fAfterShadow] ->
                        assertHasUnknownBarrier fAfterShadow "CREATE FUNCTION shadowed abs()"
                    other -> assertFailure ("expected 3 units, got " <> show (length other))
        , testCase "PostgreSQL runtime timeouts and pg_catalog.set_config stay soundly scoped" do
            forM_ ["statement_timeout", "lock_timeout", "idle_in_transaction_session_timeout"] \key -> do
                facts <- parseSingleFacts PostgreSQL ("SET " <> BSC.pack key <> " = 0;")
                assertEqual
                    (key <> " emits SessionConfigKeyScope barrier")
                    [ ScopedBarrier
                        (SessionConfigKeyScope (fromString key))
                        UnknownSessionEffectBarrier
                        (Just (fromString key))
                    ]
                    (factBarriers facts)
                assertEqual
                    (key <> " records SetSessionConfigKey")
                    [SetSessionConfigKey (fromString key) (SessionInteger 0)]
                    (factSession facts)

            fEmptyPath <- parseSingleFacts PostgreSQL "SELECT pg_catalog.set_config('search_path', '', false);"
            assertEqual "empty set_config search_path has no barriers" [] (factBarriers fEmptyPath)
            assertEqual
                "empty set_config search_path clears session search_path"
                [SetSearchPath ScopeSession (SearchPathExplicit [])]
                (factSession fEmptyPath)

            fLocalPath <-
                parseSingleFacts PostgreSQL "SELECT pg_catalog.set_config('search_path', '$user, Public', true);"
            assertEqual "local plain set_config search_path has no barriers" [] (factBarriers fLocalPath)
            assertEqual
                "local plain set_config parses entries and folds ASCII case"
                [ SetSearchPath
                    ScopeLocal
                    (SearchPathExplicit [SearchPathCurrentUser, SearchPathName (Name [Ident "public"])])
                ]
                (factSession fLocalPath)

            fTimeoutFn <-
                parseSingleFacts PostgreSQL "SELECT pg_catalog.set_config('statement_timeout', '5000', false);"
            assertEqual
                "pg_catalog.set_config timeout uses SessionConfigKeyScope"
                [ ScopedBarrier
                    (SessionConfigKeyScope "statement_timeout")
                    UnknownSessionEffectBarrier
                    (Just "statement_timeout")
                ]
                (factBarriers fTimeoutFn)

            forM_
                [ "SELECT pg_catalog.set_config('client_encoding', 'UTF8', false);"
                , "SELECT pg_catalog.set_config('search_path', 'a, \"b,c\"', false);"
                , "SELECT pg_catalog.set_config('search_path', '', false) FROM t;"
                , "SELECT pg_catalog.set_config('statement_timeout', '0', true);"
                , "SELECT pg_catalog.set_config('search_path', col, false);"
                ]
                \sql -> do
                    f <- parseSingleFacts PostgreSQL sql
                    assertBool
                        ("expected GlobalScope barrier for " <> BSC.unpack sql)
                        ( any
                            (\b -> barrierScope b == GlobalScope && barrierReason b == UnknownStatementBarrier)
                            (factBarriers f)
                        )
        , testCase "MySQL and MariaDB optimizer_trace and sql_buffer_result use SessionConfigKeyScope" do
            forM_ [MySQL, MariaDB] \dialect ->
                forM_ ["optimizer_trace", "sql_buffer_result"] \key -> do
                    facts <- parseSingleFacts dialect ("SET " <> BSC.pack key <> " = 1;")
                    assertEqual
                        (show dialect <> " " <> key <> " emits SessionConfigKeyScope barrier")
                        [ ScopedBarrier
                            (SessionConfigKeyScope (fromString key))
                            UnknownSessionEffectBarrier
                            (Just (fromString key))
                        ]
                        (factBarriers facts)
                    assertEqual
                        (show dialect <> " " <> key <> " records SetSessionConfigKey")
                        [SetSessionConfigKey (fromString key) (SessionInteger 1)]
                        (factSession facts)
        ]

scopedBarrierSemanticsTests :: TestTree
scopedBarrierSemanticsTests =
    testGroup
        "Extended syntax semantics and scoped barriers"
        [ testCase "wildcard modifiers, list comprehensions, LIMIT BY, WITH TOTALS, and CH generated columns" do
            fWild <- parseSingleFacts DuckDB "SELECT * EXCLUDE (a) REPLACE (b + 1 AS b) FROM t;"
            assertEqual "wildcard modifier emits no barriers" [] (factBarriers fWild)
            assertEqual
                "wildcard modifier preserves whole-row read on t"
                [ReadFact (plainRef [Ident "t"]) ReadData [] False]
                (readFacts fWild)

            fWildJoin <-
                parseSingleFacts
                    DuckDB
                    "SELECT t.* EXCLUDE (a) REPLACE (u.x + 1 AS b) FROM t JOIN u ON t.id = u.id;"
            assertEqual "joined wildcard modifier emits no barriers" [] (factBarriers fWildJoin)
            assertEqual
                "joined wildcard modifier keeps whole-row on t and replacement reads on u"
                [ ReadFact (plainRef [Ident "t"]) ReadData [] False
                , ReadFact (plainRef [Ident "u"]) ReadData [Ident "x", Ident "id"] False
                ]
                (readFacts fWildJoin)

            fComp <- parseSingleFacts DuckDB "SELECT [x + 1 FOR x IN xs IF flag > 0] FROM t;"
            assertEqual "list comprehension emits no barriers" [] (factBarriers fComp)
            assertEqual
                "list comprehension collects body/list/predicate column reads"
                [ReadFact (plainRef [Ident "t"]) ReadData [Ident "x", Ident "xs", Ident "flag"] False]
                (readFacts fComp)

            fLimitPercent <- parseSingleFacts DuckDB "SELECT 1 FROM t LIMIT 5 PERCENT;"
            assertEqual
                "percentage LIMIT can truncate a nonempty input to zero"
                [ReadData]
                (map readMode (readFacts fLimitPercent))

            fLimitPercentValues <- parseSingleFacts DuckDB "SELECT a FROM t LIMIT 50 PERCENT;"
            assertEqual
                "a percentage page of source values can observe scan order"
                [ReadScanOrder]
                (map readMode (readFacts fLimitPercentValues))

            fLimBy <- parseSingleFacts ClickHouse "SELECT count(*) FROM t LIMIT 1 BY a;"
            assertEqual "LIMIT BY emits no barriers" [] (factBarriers fLimBy)
            assertEqual
                "LIMIT BY degrades ReadRowCount/ReadRowExistence to ReadData"
                [ReadFact (plainRef [Ident "t"]) ReadData [Ident "a"] False]
                (readFacts fLimBy)

            fTotals <- parseSingleFacts ClickHouse "SELECT count(*) FROM t GROUP BY a WITH TOTALS;"
            assertEqual "WITH TOTALS degrades to ReadData" [ReadData] (map readMode (readFacts fTotals))

            fChDdl <-
                parseSingleFacts
                    ClickHouse
                    "CREATE TABLE t (a Int32, b Int32 MATERIALIZED a + 1 CODEC(LZ4), c Int32 ALIAS a + b) ENGINE = MergeTree ORDER BY a;"
            assertEqual "CH generated columns emit no barriers" [] (factBarriers fChDdl)
            case tableDefs fChDdl of
                [td] ->
                    assertEqual
                        "MATERIALIZED and ALIAS supply a default and mark columnGenerated"
                        [(Ident "a", False, False), (Ident "b", True, True), (Ident "c", True, True)]
                        [(columnName c, columnDefault c /= NoColumnDefault, columnGenerated c) | c <- tableColumns td]
                other -> assertFailure ("expected 1 TableDef, got " <> show other)
        , testCase
            "optimizer metadata, COMMENT ON, POLICY/RULE, VACUUM, REINDEX, DESCRIBE, EXISTS, EXCHANGE, DO, and CALL obey invariant scopes"
            do
                let assertHasBarrier facts scope reason label =
                        assertBool
                            (label <> ": expected barrier " <> show (scope, reason) <> ", got " <> show (factBarriers facts))
                            (any (\b -> barrierScope b == scope && barrierReason b == reason) (factBarriers facts))
                    assertNoGlobal facts label =
                        assertBool
                            (label <> ": unexpected GlobalScope barrier in " <> show (factBarriers facts))
                            (all ((/= GlobalScope) . barrierScope) (factBarriers facts))

                -- COMMENT ON variants
                fCmtTbl <- parseSingleFacts PostgreSQL "COMMENT ON TABLE t IS 'doc';"
                assertNoGlobal fCmtTbl "COMMENT ON TABLE"
                assertEqual
                    "COMMENT ON TABLE reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fCmtTbl)
                assertHasBarrier fCmtTbl (RelationScope (plainRef [Ident "t"])) UnknownDDLBarrier "COMMENT ON TABLE"

                fCmtCol <- parseSingleFacts DuckDB "COMMENT ON COLUMN s.t.c IS NULL;"
                assertNoGlobal fCmtCol "COMMENT ON COLUMN"
                assertEqual
                    "COMMENT ON COLUMN reads s.t.c schema"
                    [ReadFact (plainRef [Ident "s", Ident "t"]) ReadSchema [Ident "c"] False]
                    (readFacts fCmtCol)
                assertHasBarrier
                    fCmtCol
                    (RelationScope (plainRef [Ident "s", Ident "t"]))
                    UnknownDDLBarrier
                    "COMMENT ON COLUMN"

                fCmtPol <- parseSingleFacts PostgreSQL "COMMENT ON POLICY p ON t IS 'rls';"
                assertNoGlobal fCmtPol "COMMENT ON POLICY"
                assertEqual
                    "COMMENT ON POLICY reads t schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fCmtPol)

                fCmtSch <- parseSingleFacts PostgreSQL "COMMENT ON SCHEMA s IS 'doc';"
                assertNoGlobal fCmtSch "COMMENT ON SCHEMA"
                assertHasBarrier fCmtSch (SchemaScope (Name [Ident "s"])) UnknownDDLBarrier "COMMENT ON SCHEMA"

                fCmtType <- parseSingleFacts PostgreSQL "COMMENT ON TYPE s.mood IS 'doc';"
                assertNoGlobal fCmtType "COMMENT ON TYPE"
                assertHasBarrier
                    fCmtType
                    (ObjectScope (ObjectType (Name [Ident "s", Ident "mood"])))
                    UnknownDDLBarrier
                    "COMMENT ON TYPE"

                fCmtDom <- parseSingleFacts PostgreSQL "COMMENT ON DOMAIN posint IS 'doc';"
                assertNoGlobal fCmtDom "COMMENT ON DOMAIN"
                assertHasBarrier
                    fCmtDom
                    (ObjectScope (ObjectDomain (Name [Ident "posint"])))
                    UnknownDDLBarrier
                    "COMMENT ON DOMAIN"

                fCmtSt <- parseSingleFacts PostgreSQL "COMMENT ON STATISTICS st IS 'doc';"
                assertNoGlobal fCmtSt "COMMENT ON STATISTICS"
                assertHasBarrier
                    fCmtSt
                    (ObjectScope (ObjectStatistics (Name [Ident "st"])))
                    UnknownDDLBarrier
                    "COMMENT ON STATISTICS"

                fCmtDb <- parseSingleFacts PostgreSQL "COMMENT ON DATABASE db IS 'doc';"
                assertHasBarrier fCmtDb GlobalScope UnknownStatementBarrier "COMMENT ON DATABASE"

                -- POLICY & RULE DDL
                fPol <- parseSingleFacts PostgreSQL "CREATE POLICY p ON t FOR SELECT USING (a > 0);"
                assertNoGlobal fPol "CREATE POLICY"
                assertEqual
                    "CREATE POLICY reads t schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [Ident "a"] False]
                    (readFacts fPol)
                assertHasBarrier fPol (RelationScope (plainRef [Ident "t"])) UnknownDDLBarrier "CREATE POLICY"

                fDropPol <- parseSingleFacts PostgreSQL "DROP POLICY p ON t;"
                assertNoGlobal fDropPol "DROP POLICY"
                assertEqual
                    "DROP POLICY reads t schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fDropPol)
                assertHasBarrier fDropPol (RelationScope (plainRef [Ident "t"])) UnknownDropBarrier "DROP POLICY"

                fDropRule <- parseSingleFacts PostgreSQL "DROP RULE r ON t;"
                assertNoGlobal fDropRule "DROP RULE"
                assertEqual
                    "DROP RULE reads t schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fDropRule)

                -- VACUUM & REINDEX
                fVac <- parseSingleFacts PostgreSQL "VACUUM t;"
                assertNoGlobal fVac "VACUUM t"
                assertEqual
                    "VACUUM t reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fVac)
                assertHasBarrier fVac (RelationScope (plainRef [Ident "t"])) UnknownDDLBarrier "VACUUM t"

                fVacAn <- parseSingleFacts PostgreSQL "VACUUM (ANALYZE) t (a);"
                assertNoGlobal fVacAn "VACUUM (ANALYZE) t (a)"
                assertEqual
                    "VACUUM ANALYZE reads data"
                    [ReadFact (plainRef [Ident "t"]) ReadData [Ident "a"] False]
                    (readFacts fVacAn)

                fVacGlobal <- parseSingleFacts PostgreSQL "VACUUM;"
                assertHasBarrier fVacGlobal GlobalScope UnknownStatementBarrier "bare VACUUM"

                fVacInto <- parseSingleFacts SQLite "VACUUM main INTO 'backup.db';"
                assertHasBarrier fVacInto GlobalScope UnknownStatementBarrier "VACUUM INTO"

                fRdxTbl <- parseSingleFacts PostgreSQL "REINDEX TABLE t;"
                assertNoGlobal fRdxTbl "REINDEX TABLE"
                assertEqual
                    "REINDEX TABLE reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fRdxTbl)
                assertHasBarrier fRdxTbl (RelationScope (plainRef [Ident "t"])) UnknownDDLBarrier "REINDEX TABLE"

                fRdxSch <- parseSingleFacts PostgreSQL "REINDEX SCHEMA s;"
                assertHasBarrier fRdxSch GlobalScope UnknownDDLBarrier "REINDEX SCHEMA"

                fRdxSq <- parseSingleFacts SQLite "REINDEX;"
                assertHasBarrier fRdxSq GlobalScope UnknownDDLBarrier "SQLite REINDEX"

                -- DESCRIBE / SUMMARIZE / EXISTS / EXCHANGE
                fDescRel <- parseSingleFacts DuckDB "DESCRIBE t;"
                assertEqual "DESCRIBE t has zero barriers" [] (factBarriers fDescRel)
                assertEqual
                    "DESCRIBE t reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fDescRel)

                fSumRel <- parseSingleFacts DuckDB "SUMMARIZE t;"
                assertEqual "SUMMARIZE t has zero barriers" [] (factBarriers fSumRel)
                assertEqual
                    "SUMMARIZE t reads data"
                    [ReadFact (plainRef [Ident "t"]) ReadData [] False]
                    (readFacts fSumRel)

                fDescCh <- parseSingleFacts ClickHouse "DESCRIBE numbers(5);"
                assertEqual "DESCRIBE numbers(5) has zero barriers" [] (factBarriers fDescCh)

                fDescQ <- parseSingleFacts DuckDB "DESCRIBE (SELECT abs(a) FROM t);"
                assertEqual "DESCRIBE query with pure builtin has zero barriers" [] (factBarriers fDescQ)
                assertEqual
                    "DESCRIBE query reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [Ident "a"] False]
                    (readFacts fDescQ)

                fDescBare <- parseSingleFacts DuckDB "DESCRIBE;"
                assertHasBarrier fDescBare GlobalScope UnknownStatementBarrier "bare DESCRIBE"

                fExTbl <- parseSingleFacts ClickHouse "EXISTS TABLE t;"
                assertEqual "EXISTS TABLE has zero barriers" [] (factBarriers fExTbl)
                assertEqual
                    "EXISTS TABLE reads schema"
                    [ReadFact (plainRef [Ident "t"]) ReadSchema [] False]
                    (readFacts fExTbl)

                fExDict <- parseSingleFacts ClickHouse "EXISTS DICTIONARY d;"
                assertHasBarrier fExDict GlobalScope UnknownStatementBarrier "EXISTS DICTIONARY"

                fExchTbl <- parseSingleFacts ClickHouse "EXCHANGE TABLES t1 AND t2;"
                assertNoGlobal fExchTbl "EXCHANGE TABLES"
                assertEqual
                    "EXCHANGE TABLES reads both schemas"
                    [ ReadFact (plainRef [Ident "t1"]) ReadSchema [] False
                    , ReadFact (plainRef [Ident "t2"]) ReadSchema [] False
                    ]
                    (readFacts fExchTbl)
                assertHasBarrier
                    fExchTbl
                    (RelationScope (plainRef [Ident "t1"]))
                    UnknownDDLBarrier
                    "EXCHANGE TABLES t1"
                assertHasBarrier
                    fExchTbl
                    (RelationScope (plainRef [Ident "t2"]))
                    UnknownDDLBarrier
                    "EXCHANGE TABLES t2"

                fExchDict <- parseSingleFacts ClickHouse "EXCHANGE DICTIONARIES d1 AND d2;"
                assertHasBarrier fExchDict GlobalScope UnknownStatementBarrier "EXCHANGE DICTIONARIES"

                -- DO / CALL / opaque session & extensions
                fDoPure <- parseSingleFacts MySQL "DO 1 + 1, (SELECT a FROM t);"
                assertEqual "MySQL pure DO has zero barriers" [] (factBarriers fDoPure)

                fDoSide <- parseSingleFacts MySQL "DO GET_LOCK('k', 1);"
                assertHasBarrier fDoSide GlobalScope UnknownStatementBarrier "MySQL DO GET_LOCK"

                fDoPg <- parseSingleFacts PostgreSQL "DO $$ BEGIN NULL; END $$;"
                assertHasBarrier fDoPg GlobalScope UnknownStatementBarrier "PG DO block"

                fCallMy <- parseSingleFacts MySQL "CALL p(1);"
                assertHasBarrier fCallMy GlobalScope UnknownStatementBarrier "MySQL CALL"

                fType <- parseSingleFacts PostgreSQL "CREATE TYPE mood AS ENUM ('a', 'b');"
                assertNoGlobal fType "CREATE TYPE ENUM"
                assertEqual "CREATE TYPE ENUM barriers" [] (factBarriers fType)
                assertEqual
                    "CREATE TYPE ENUM ops"
                    [DefineTypeOp (TypeDef (Name [Ident "mood"]) False False False [] Nothing [])]
                    (factOps fType)

                fTypeOpaque <- parseSingleFacts PostgreSQL "CREATE TYPE box (INPUT = box_in, OUTPUT = box_out);"
                assertNoGlobal fTypeOpaque "CREATE TYPE opaque"
                assertHasBarrier
                    fTypeOpaque
                    (ObjectScope (ObjectType (Name [Ident "box"])))
                    UnknownDDLBarrier
                    "CREATE TYPE opaque"

                fDom <- parseSingleFacts PostgreSQL "CREATE DOMAIN posint AS INT CHECK (VALUE > 0);"
                assertEqual "CREATE DOMAIN barriers" [] (factBarriers fDom)
                assertEqual
                    "CREATE DOMAIN ops"
                    [DefineDomainOp (DomainDef (Name [Ident "posint"]) (Name [Ident "int"]) [])]
                    (factOps fDom)

                fStat <- parseSingleFacts PostgreSQL "CREATE STATISTICS s0 ON a, b FROM t;"
                assertEqual "CREATE STATISTICS barriers" [] (factBarriers fStat)
                assertEqual
                    "CREATE STATISTICS ops"
                    [ DefineStatisticsOp
                        (StatisticsDef (Name [Ident "s0"]) (plainRef [Ident "t"]) [Ident "a", Ident "b"] False)
                    ]
                    (factOps fStat)

                fAltType <- parseSingleFacts PostgreSQL "ALTER TYPE s.comp ADD ATTRIBUTE z mood CASCADE;"
                assertEqual "ALTER TYPE barriers" [] (factBarriers fAltType)
                assertEqual
                    "ALTER TYPE ops"
                    [ AlterTypeOp
                        ( AlterTypeDef
                            (Name [Ident "s", Ident "comp"])
                            (AlterTypeAddAttribute (Ident "z") (Just (Name [Ident "mood"])))
                        )
                    ]
                    (factOps fAltType)

                fAltDom <-
                    parseSingleFacts PostgreSQL "ALTER DOMAIN posint DROP CONSTRAINT IF EXISTS pos_chk CASCADE;"
                assertEqual "ALTER DOMAIN barriers" [] (factBarriers fAltDom)
                assertEqual
                    "ALTER DOMAIN ops"
                    [ AlterDomainOp
                        ( AlterDomainDef
                            (Name [Ident "posint"])
                            (AlterDomainDropConstraint (Ident "pos_chk") DropCascade True)
                        )
                    ]
                    (factOps fAltDom)

                fAltStat <- parseSingleFacts PostgreSQL "ALTER STATISTICS IF EXISTS st SET STATISTICS 250;"
                assertEqual "ALTER STATISTICS barriers" [] (factBarriers fAltStat)
                assertEqual
                    "ALTER STATISTICS ops"
                    [ AlterStatisticsOp
                        (AlterStatisticsDef (Name [Ident "st"]) True (AlterStatisticsSetStatistics (Just 250)))
                    ]
                    (factOps fAltStat)

                fTblType <- parseSingleFacts PostgreSQL "CREATE TABLE t (x mood);"
                assertBool
                    "CREATE TABLE emits owned ReadTypeOp for column type"
                    ( ReadTypeOp
                        (TypeRefOp (Name [Ident "mood"]) (Just (plainRef [Ident "t"])) (Just (Ident "x")) False)
                        `elem` factOps fTblType
                    )

                fDropStat <- parseSingleFacts PostgreSQL "DROP STATISTICS s0;"
                assertEqual "DROP STATISTICS barriers" [] (factBarriers fDropStat)
                assertEqual
                    "DROP STATISTICS ops"
                    [DropCatalogOp (DropOp [DropStatistics (Name [Ident "s0"])] DropRestrict False False)]
                    (factOps fDropStat)
                fDropIf <- parseSingleFacts PostgreSQL "DROP TABLE IF EXISTS q.t;"
                assertEqual
                    "DROP IF EXISTS keeps the optional target"
                    [ DropCatalogOp
                        (DropOp [DropRelation (plainRef [Ident "q", Ident "t"]) TableRelation] DropRestrict False True)
                    ]
                    (factOps fDropIf)

                fDropFn <- parseSingleFacts PostgreSQL "DROP FUNCTION f(int);"
                assertHasBarrier fDropFn GlobalScope UnknownStatementBarrier "DROP FUNCTION"

                fSetUnk <- parseSingleFacts PostgreSQL "SET work_mem = '64MB';"
                assertHasBarrier fSetUnk GlobalScope UnknownSessionEffectBarrier "unmodeled SET"

                fRstUnk <- parseSingleFacts PostgreSQL "RESET work_mem;"
                assertHasBarrier fRstUnk GlobalScope UnknownSessionEffectBarrier "unmodeled RESET"
        , testCase "scoped metadata DDL isolates unrelated tables during backward slicing" do
            let script =
                    BSC.unlines
                        [ "CREATE TABLE u (x INT);"
                        , "INSERT INTO u VALUES (1);"
                        , "CREATE TABLE t (a INT);"
                        , "COMMENT ON TABLE t IS 'doc';"
                        , "CREATE POLICY p ON t FOR SELECT USING (a > 0);"
                        , "VACUUM t;"
                        , "REINDEX TABLE t;"
                        , "SELECT x FROM u;"
                        ]
            case parseFrontend (defaultParseOptions PostgreSQL) script of
                Left err -> assertFailure (show err)
                Right parsed -> do
                    let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                        deps = backwardSliceFast 8 graph
                    assertEqual
                        "slice of SELECT x FROM u keeps only statements 1, 2, 8"
                        (IntSet.fromList [1, 2, 8])
                        deps
        , testCase "VACUUM (ANALYZE 'off') reads schema only while VACUUM (ANALYZE 'on') reads data" do
            fOff <- parseSingleFacts PostgreSQL "VACUUM (ANALYZE 'off') t;"
            assertEqual
                "ANALYZE 'off' uses ReadSchema"
                [ReadOp (ReadFact (plainRef [Ident "t"]) ReadSchema [] False)]
                (factOps fOff)
            fOn <- parseSingleFacts PostgreSQL "VACUUM (ANALYZE 'on') t;"
            assertEqual
                "ANALYZE 'on' uses ReadData"
                [ReadOp (ReadFact (plainRef [Ident "t"]) ReadData [] False)]
                (factOps fOn)
        , testCase "Create and Explain extractors never duplicate pre-existing barriers" do
            forM_ [PostgreSQL, MySQL, SQLite] \d -> do
                ft <- parseSingleFacts d "CREATE TABLE t (x TIMESTAMP DEFAULT CURRENT_TIMESTAMP);"
                assertEqual (show d <> " CREATE TABLE barrier count") 1 (length (factBarriers ft))
            fi <- parseSingleFacts PostgreSQL "CREATE INDEX idx ON t (custom_fn(x));"
            assertEqual "CREATE INDEX barrier count" 1 (length (factBarriers fi))
            fv <- parseSingleFacts PostgreSQL "CREATE VIEW v AS SELECT custom_fn(1);"
            assertEqual "CREATE VIEW barrier count" 1 (length (factBarriers fv))
            fvt <- parseSingleFacts SQLite "CREATE VIRTUAL TABLE vt USING fts5(a);"
            assertEqual "CREATE VIRTUAL TABLE barrier count" 1 (length (factBarriers fvt))
            fr <- parseSingleFacts PostgreSQL "CREATE RULE r AS ON INSERT TO t DO ALSO SELECT custom_fn(1);"
            assertEqual "CREATE RULE barrier count" 2 (length (factBarriers fr))
            assertEqual
                "CREATE RULE UnknownStatementBarrier count"
                1
                (length [b | b <- factBarriers fr, barrierReason b == UnknownStatementBarrier])
            assertEqual
                "CREATE RULE UnknownDDLBarrier count"
                1
                (length [b | b <- factBarriers fr, barrierReason b == UnknownDDLBarrier])
            fp <- parseSingleFacts PostgreSQL "CREATE POLICY p ON t USING (custom_fn(a) > 0);"
            assertEqual "CREATE POLICY barrier count" 2 (length (factBarriers fp))
            assertEqual
                "CREATE POLICY UnknownStatementBarrier count"
                1
                (length [b | b <- factBarriers fp, barrierReason b == UnknownStatementBarrier])
            assertEqual
                "CREATE POLICY UnknownDDLBarrier count"
                1
                (length [b | b <- factBarriers fp, barrierReason b == UnknownDDLBarrier])
            fePlan <- parseSingleFacts PostgreSQL "EXPLAIN SELECT custom_fn(1) FROM t;"
            assertEqual "EXPLAIN barrier count" 0 (length (factBarriers fePlan))
            fe <- parseSingleFacts PostgreSQL "EXPLAIN ANALYZE SELECT custom_fn(1) FROM t;"
            assertEqual "EXPLAIN ANALYZE barrier count" 1 (length (factBarriers fe))
        , testCase "ALTER TABLE/VIEW OWNER TO and view options scope barriers to the target relation" do
            fTblOwn <- parseSingleFacts PostgreSQL "ALTER TABLE t OWNER TO u;"
            assertEqual
                "ALTER TABLE OWNER TO scopes to RelationScope t"
                [ScopedBarrier (RelationScope (plainRef [Ident "t"])) UnknownAlterBarrier (Just "OWNER TO u")]
                (factBarriers fTblOwn)
            fViewOwn <- parseSingleFacts PostgreSQL "ALTER VIEW v OWNER TO u;"
            assertEqual
                "ALTER VIEW OWNER TO scopes to RelationScope v"
                [ ScopedBarrier
                    (RelationScope (plainRef [Ident "v"]))
                    UnknownViewBarrier
                    (Just "ALTER VIEW v OWNER TO u")
                ]
                (factBarriers fViewOwn)
            fViewSet <- parseSingleFacts PostgreSQL "ALTER VIEW v SET (security_invoker = true);"
            assertEqual
                "ALTER VIEW SET scopes to RelationScope v"
                [ ScopedBarrier
                    (RelationScope (plainRef [Ident "v"]))
                    UnknownViewBarrier
                    (Just "ALTER VIEW v SET (security_invoker = true)")
                ]
                (factBarriers fViewSet)
        , testCase "GrammarProfile Native vs ParseOnly invariant holds across modeled and fenced constructs" do
            let isUnknownBarrier b =
                    barrierReason b
                        `elem` [ UnknownStatementBarrier
                               , UnknownDDLBarrier
                               , UnknownAlterBarrier
                               , UnknownViewBarrier
                               ]
                assertNativeNoUnknown dialect sql = do
                    f <- parseSingleFacts dialect sql
                    assertBool
                        ( show dialect
                            <> " Native construct emitted unknown barrier: "
                            <> show sql
                            <> " => "
                            <> show (factBarriers f)
                        )
                        (not (any isUnknownBarrier (factBarriers f)))
                assertParseOnlyFenced dialect sql = do
                    f <- parseSingleFacts dialect sql
                    assertBool
                        (show dialect <> " ParseOnly construct must emit at least one barrier: " <> show sql)
                        (not (null (factBarriers f)))

            -- Native constructs must never hit Unknown*Barrier.
            let pgG = dialectGrammar (dialectProfile PostgreSQL)
                duckG = dialectGrammar (dialectProfile DuckDB)
            assertEqual
                "PostgreSQL ObjSchema Create tier"
                Native
                (cosCreate (createSpecOf pgG ObjSchema))
            assertEqual
                "PostgreSQL ObjStatistics Create tier"
                Native
                (cosCreate (createSpecOf pgG ObjStatistics))
            assertEqual
                "PostgreSQL ObjStatistics Drop tier"
                Native
                (dosDrop (dropSpecOf pgG ObjStatistics))
            assertEqual
                "PostgreSQL ObjType Create tier"
                Native
                (cosCreate (createSpecOf pgG ObjType))
            assertEqual
                "PostgreSQL ObjType Drop tier"
                Native
                (dosDrop (dropSpecOf pgG ObjType))
            assertEqual
                "PostgreSQL ObjDomain Create tier"
                Native
                (cosCreate (createSpecOf pgG ObjDomain))
            assertEqual
                "PostgreSQL ObjDomain Drop tier"
                Native
                (dosDrop (dropSpecOf pgG ObjDomain))
            assertEqual "PostgreSQL alterType tier" Native (alterType (gramAlter pgG))
            assertEqual "PostgreSQL alterDomain tier" Native (alterDomain (gramAlter pgG))
            assertEqual "PostgreSQL alterStatistics tier" Native (alterStatistics (gramAlter pgG))
            assertEqual
                "DuckDB ObjType Create tier"
                Native
                (cosCreate (createSpecOf duckG ObjType))
            assertEqual
                "DuckDB ObjType Drop tier"
                Native
                (dosDrop (dropSpecOf duckG ObjType))
            assertNativeNoUnknown PostgreSQL "CREATE SCHEMA s;"
            assertNativeNoUnknown PostgreSQL "DROP SCHEMA s;"
            assertNativeNoUnknown PostgreSQL "CREATE SEQUENCE seq1;"
            assertNativeNoUnknown PostgreSQL "DROP SEQUENCE seq1;"
            assertNativeNoUnknown PostgreSQL "CREATE STATISTICS s ON a, b FROM t;"
            assertNativeNoUnknown PostgreSQL "ALTER STATISTICS s SET STATISTICS 100;"
            assertNativeNoUnknown PostgreSQL "DROP STATISTICS s;"
            assertNativeNoUnknown PostgreSQL "CREATE TYPE mood AS ENUM ('a', 'b');"
            assertNativeNoUnknown PostgreSQL "ALTER TYPE mood ADD VALUE 'c';"
            assertNativeNoUnknown PostgreSQL "DROP TYPE mood;"
            assertNativeNoUnknown PostgreSQL "CREATE DOMAIN posint AS INT CHECK (VALUE > 0);"
            assertNativeNoUnknown PostgreSQL "ALTER DOMAIN posint SET DEFAULT 1;"
            assertNativeNoUnknown PostgreSQL "DROP DOMAIN posint;"
            assertNativeNoUnknown DuckDB "CREATE TYPE mood AS ENUM ('a', 'b');"
            assertNativeNoUnknown DuckDB "DROP TYPE mood;"
            assertNativeNoUnknown PostgreSQL "REFRESH MATERIALIZED VIEW mv;"
            assertNativeNoUnknown PostgreSQL "TRUNCATE TABLE t;"
            assertNativeNoUnknown MySQL "CREATE DATABASE d1;"
            assertNativeNoUnknown MySQL "RENAME TABLE t1 TO t2;"
            assertNativeNoUnknown DuckDB "SUMMARIZE t;"
            assertNativeNoUnknown ClickHouse "EXISTS TABLE t;"

            -- Unmodeled DDL/Utility constructs must be declared ParseOnly (not Native) and fence conservatively.
            assertEqual
                "PostgreSQL ObjFunction Drop tier"
                ParseOnly
                (dosDrop (dropSpecOf pgG ObjFunction))
            assertEqual "PostgreSQL dropRoutineArgTypes tier" ParseOnly (dropRoutineArgTypes (gramDrop pgG))
            assertEqual "PostgreSQL utilShow tier" ParseOnly (utilShow (gramUtility pgG))
            assertEqual "PostgreSQL utilCommentOn tier" ParseOnly (utilCommentOn (gramUtility pgG))
            assertEqual "PostgreSQL utilAnalyze tier" ParseOnly (utilAnalyze (gramUtility pgG))
            assertParseOnlyFenced PostgreSQL "SHOW server_version;"
            assertParseOnlyFenced PostgreSQL "COMMENT ON TABLE t IS 'doc';"
            assertParseOnlyFenced PostgreSQL "DROP FUNCTION f(int);"
            assertParseOnlyFenced ClickHouse "OPTIMIZE TABLE t FINAL;"
            assertParseOnlyFenced ClickHouse "SHOW TABLES;"
            assertParseOnlyFenced DuckDB "INSTALL tpch;"
        ]
