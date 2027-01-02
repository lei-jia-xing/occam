module FrontendColumnsChecks (tests) where

import Control.Monad (forM_, zipWithM, (<=<))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import JoinContractFixtures qualified as Join
import Occam.Core (
    CatalogOp (ReadOp),
    Ident (..),
    Name (..),
    SemanticFacts (factOps, factPostTx, factPreTx),
 )
import Occam.Facts (
    ColumnSite (..),
    ColumnSiteKind (..),
    ColumnTarget (..),
    ParserEdit (..),
    ParserEditCategory (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.Columns (ColumnInput (..), PreParsedUnit (..), assembleColumnsWith)
import Occam.Frontend.Context (identifierRulesFor)
import Occam.Frontend.Parser (parseScriptUnits)
import Occam.Frontend.Span (Located (..))
import Occam.Frontend.Splitter (SplitUnit (splitUnitTokens))
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    ServerConfig (..),
    defaultParseOptions,
    defaultServerConfig,
    dialectProfile,
    parseSQL,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "Pure-Haskell frontend columns"
        [ columnEditsTests
        , assembleColumnsTests
        ]

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

parseAndAssemble :: SQLDialect -> ByteString -> IO ([StatementUnit], [ColumnTarget])
parseAndAssemble = parseAndAssembleWithSyntaxEdits True

parseAndAssembleWithSyntaxEdits ::
    Bool -> SQLDialect -> ByteString -> IO ([StatementUnit], [ColumnTarget])
parseAndAssembleWithSyntaxEdits syntaxEdits dialect sql = do
    let opts =
            (defaultParseOptions dialect)
                { parseColumnIR = True
                , parseColumnBundles = True
                , parseSyntaxEdits = syntaxEdits
                }
    res <- parseSQL opts sql
    case res of
        Left err -> assertFailure ("parseSQL failed: " <> show err)
        Right parsed -> pure (parsedUnits parsed, parsedColumns parsed)

findTarget :: [ColumnTarget] -> Text -> IO ColumnTarget
findTarget targets col = case find ((== Ident col) . targetColumn) targets of
    Just t -> pure t
    Nothing -> assertFailure ("missing target for column: " <> T.unpack col)

siteSlices :: ByteString -> ColumnTarget -> [ByteString]
siteSlices sql tgt =
    [ BSC.take (siteEnd s - siteStart s) (BSC.drop (siteStart s) sql)
    | s <- targetSites tgt
    ]

applySites :: ByteString -> ColumnTarget -> ByteString
applySites sql tgt = go 0 (targetSites tgt)
    where
        go cursor [] = BSC.drop cursor sql
        go cursor (s : rest) =
            BSC.take (siteStart s - cursor) (BSC.drop cursor sql) <> go (siteEnd s) rest

hsColumnEdits :: SQLDialect -> Bool -> ByteString -> IO [(Text, ByteString)]
hsColumnEdits dialect columnIr sql = do
    let opts =
            (defaultParseOptions dialect)
                { parseColumnIR = columnIr
                , parseSyntaxEdits = True
                }
    res <- parseSQL opts sql
    case res of
        Left err -> assertFailure ("parseSQL failed: " <> show err)
        Right parsed ->
            pure
                [ (parserEditLabel e, sliceEdit (parserEditStart e) (parserEditEnd e))
                | u <- parsedUnits parsed
                , Just f <- [unitFacts u]
                , e <- factEdits f
                , parserEditCategory e == EditColumn
                ]
    where
        sliceEdit s e = BSC.take (e - s) (BSC.drop s sql)

-- ---------------------------------------------------------------------------
-- columnEdits tests
-- ---------------------------------------------------------------------------

columnEditsTests :: TestTree
columnEditsTests =
    testGroup
        "columnEdits"
        [ testCase "gated off when parseColumnIR and parseColumnBundles are False" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);"
            edits <- hsColumnEdits SQLite False sql
            assertEqual "no EditColumn edits when gated off" [] edits
        , testCase "CREATE TABLE first, middle, last comma gating and singleton" do
            let sql = "CREATE TABLE t(a INT, b INT, c INT);\nCREATE TABLE s(x INT);"
            edits <- hsColumnEdits SQLite True sql
            assertEqual
                "create_def edits"
                [ ("remove-column_create_def", "a INT, ")
                , ("remove-column_create_def", ", b INT")
                , ("remove-column_create_def", ", c INT")
                ]
                edits
        , testCase "CREATE TABLE single column with table constraint emits edit" do
            let sql = "CREATE TABLE t(a INT, PRIMARY KEY(a));"
            edits <- hsColumnEdits SQLite True sql
            assertEqual
                "column before constraint gets trailing comma"
                [("remove-column_create_def", "a INT, ")]
                edits
        , testCase "CREATE TABLE preserves inline comments before comma" do
            let sql = "CREATE TABLE t(a INT /* keep */ , b INT);"
            edits <- hsColumnEdits SQLite True sql
            assertEqual
                "preceding whitespace only"
                [ ("remove-column_create_def", "a INT /* keep */ , ")
                , ("remove-column_create_def", " , b INT")
                ]
                edits
        , testCase "INSERT explicit column list and multi-row VALUES edits" do
            let sql = "INSERT INTO t(a, b, c) VALUES (1, 2, 3), (4, 5, 6);"
            edits <- hsColumnEdits SQLite True sql
            assertEqual
                "insert and values edits"
                [ ("remove-column_insert_item", "a, ")
                , ("remove-column_insert_item", ", b")
                , ("remove-column_insert_item", ", c")
                , ("remove-column_values_item", "1, ")
                , ("remove-column_values_item", ", 2")
                , ("remove-column_values_item", ", 3")
                , ("remove-column_values_item", "4, ")
                , ("remove-column_values_item", ", 5")
                , ("remove-column_values_item", ", 6")
                ]
                edits
        , testCase "singleton INSERT column list and singleton VALUES row emit no edits" do
            let sql = "INSERT INTO t(a) VALUES (1);"
            edits <- hsColumnEdits SQLite True sql
            assertEqual "no edits for singleton lists" [] edits
        , testCase
            "tainted INSERT (ON CONFLICT / RETURNING / OR IGNORE) keeps insert_item but drops values_item"
            do
                let sql1 = "INSERT INTO t(a, b) VALUES (1, 2) ON CONFLICT DO NOTHING;"
                    sql2 = "INSERT INTO t(a, b) VALUES (1, 2) RETURNING a;"
                    sql3 = "INSERT OR IGNORE INTO t(a, b) VALUES (1, 2);"
                forM_ [sql1, sql2, sql3] \sql -> do
                    edits <- hsColumnEdits SQLite True sql
                    assertEqual
                        "only insert_item edits survive taint"
                        [ ("remove-column_insert_item", "a, ")
                        , ("remove-column_insert_item", ", b")
                        ]
                        edits
        , testCase "MySQL VALUES ROW(...) emits values_item edits" do
            let sql = "INSERT INTO t(a, b) VALUES ROW(1, 2), ROW(3, 4);"
            edits <- hsColumnEdits MySQL True sql
            assertEqual
                "MySQL ROW() edits"
                [ ("remove-column_insert_item", "a, ")
                , ("remove-column_insert_item", ", b")
                , ("remove-column_values_item", "1, ")
                , ("remove-column_values_item", ", 2")
                , ("remove-column_values_item", "3, ")
                , ("remove-column_values_item", ", 4")
                ]
                edits
        , testCase "EXPLAIN ANALYZE unwraps inner CREATE/INSERT for columnEdits" do
            let sql = "EXPLAIN ANALYZE CREATE TABLE t(a INT, b INT);"
            edits <- hsColumnEdits PostgreSQL True sql
            assertEqual
                "EXPLAIN ANALYZE unwraps"
                [ ("remove-column_create_def", "a INT, ")
                , ("remove-column_create_def", ", b INT")
                ]
                edits
        , testCase "ClickHouse INSERT FORMAT suppresses column edits and SETTINGS taints values" do
            fmtEdits <- hsColumnEdits ClickHouse True "INSERT INTO t(a, b) FORMAT Values (1, 2);"
            assertEqual "FORMAT Values emits zero column edits" [] fmtEdits
            setEdits <-
                hsColumnEdits ClickHouse True "INSERT INTO t(a, b) SETTINGS async_insert = 1 VALUES (1, 2);"
            assertEqual
                "SETTINGS keeps insert_item but suppresses values_item"
                [ ("remove-column_insert_item", "a, ")
                , ("remove-column_insert_item", ", b")
                ]
                setEdits
        ]

-- ---------------------------------------------------------------------------
-- assembleColumns unit tests
-- ---------------------------------------------------------------------------

assembleColumnsTests :: TestTree
assembleColumnsTests =
    testGroup
        "assembleColumns"
        [ testCase "parse failure keeps its slot and fences subsequent table edits" $ do
            let sql =
                    "SELECT 1 + ;"
                        <> "CREATE TABLE t(a INT, b INT); INSERT INTO t VALUES (1,2); SELECT a FROM t;"
            (units, targets) <- parseAndAssemble SQLite sql
            assertEqual
                "the bad unit is retained"
                [True, False, False, False]
                (map (isJust . unitParseError) units)
            b <- findTarget targets "b"
            assertEqual "no speculative edits" (Just "column-unknown-source") (targetBlocked b)
            assertEqual "absolute CREATE position" [2] (map siteStmt (targetSites b))
            assertEqual "exact CREATE bytes" [", b INT"] (siteSlices sql b)
        , testCase "inferred CTAS names do not manufacture declaration spans" $ do
            let sql = "CREATE TABLE t AS SELECT 1 AS a, 2 AS b; INSERT INTO t VALUES (3,4); SELECT a FROM t;"
            (_, targets) <- parseAndAssemble SQLite sql
            b <- findTarget targets "b"
            assertEqual "no declaration" [] (targetSites b)
            assertEqual "not editable" (Just "column-span-incomplete") (targetBlocked b)
        , testCase "output-list geometry uses the configured identifier rules" $ do
            let sql = "SELECT 0; WITH v(Keep, Spare) AS (SELECT 1, 2) SELECT Keep FROM v;"
                opts =
                    (defaultParseOptions PostgreSQL)
                        { parseColumnBundles = True
                        , parseServerConfig = defaultServerConfig {serverColumnNamesCaseSensitive = Just True}
                        }
            parsed <- either (assertFailure . show) pure =<< parseSQL opts sql
            spare <- findTarget (parsedColumns parsed) "Spare"
            assertEqual "source offsets stay absolute" [2, 2] (map siteStmt (targetSites spare))
            assertEqual "alias and value" [", Spare", ", 2"] (siteSlices sql spare)
        , testCase "PostgreSQL assignment targets retain a bound query's star columns" $ do
            let sql =
                    "CREATE TABLE t(a INT[]); INSERT INTO t VALUES (ARRAY[1,2]); "
                        <> "CREATE TABLE cfg(p INT,spare INT); INSERT INTO cfg VALUES(1,99); "
                        <> "UPDATE t SET a[(SELECT q.p FROM (SELECT * FROM cfg) q)]=7; SELECT a FROM t;"
            (_, targets) <- parseAndAssemble PostgreSQL sql
            spare <- findTarget targets "spare"
            assertEqual
                "nested star stays visible to column editing"
                (Just "column-star-projection")
                (targetBlocked spare)
        , testCase "SQLite UPDATE OF keeps the subject's column geometry protected" $ do
            let setup =
                    "CREATE TABLE t(x INT,pad INT); INSERT INTO t VALUES(1,2); "
                        <> "CREATE TABLE other(noise INT,free INT); INSERT INTO other VALUES(3,4); "
                query = "SELECT x FROM t;"
                trigger = "CREATE TRIGGER tr AFTER UPDATE OF x,missing ON t BEGIN SELECT OLD.x; END; "
            (_, noTrigger) <- parseAndAssemble SQLite (setup <> query)
            assertEqual "padding is ordinarily removable" Nothing . targetBlocked =<< findTarget noTrigger "pad"
            (units, targets) <- parseAndAssemble SQLite (setup <> trigger <> query)
            assertEqual "no parse failures obscure this test" (replicate 6 Nothing) (map unitParseError units)
            assertEqual "trigger target keeps column geometry" (Just "column-dependent-object") . targetBlocked
                =<< findTarget targets "pad"
            assertEqual "unrelated table is still editable" Nothing . targetBlocked
                =<< findTarget targets "free"
        , testCase "middle column deletion owns only inline padding before the surviving comma" do
            let sql =
                    "CREATE TABLE t(a INT, b INT, c TEXT);\n"
                        <> "INSERT INTO t(a, b  , c) VALUES (1, 2\t , 'x  , y'), (4, 5  , 'z');\n"
                        <> "SELECT a,c FROM t;"
                expected =
                    "CREATE TABLE t(a INT, c TEXT);\n"
                        <> "INSERT INTO t(a, c) VALUES (1, 'x  , y'), (4, 'z');\n"
                        <> "SELECT a,c FROM t;"
            forM_ [True, False] \syntax -> do
                (_, targets) <- parseAndAssembleWithSyntaxEdits syntax SQLite sql
                target <- findTarget targets "b"
                assertEqual "joint edit" expected (applySites sql target)
        , testCase "column deletion does not swallow adjacent comments or comma-first layout" do
            let sql = "INSERT INTO t(a /* keep */, b  , c) VALUES (1, 2\r\n  , 3), (4, 5 /* keep */, 6);"
            edits <- hsColumnEdits SQLite True sql
            assertEqual
                "exact deletion spans"
                ["a /* keep */, ", ", b  ", "  , c", "1, ", ", 2", "\r\n  , 3", "4, ", ", 5", ", 6"]
                (map snd edits)
        , testCase "explicit bundle forms exact joint sites" do
            let sql =
                    "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 10), (3, 20);\nSELECT a FROM t ORDER BY a;"
            (_, targets) <- parseAndAssemble SQLite sql
            assertEqual "two targets" 2 (length targets)
            tgtA <- findTarget targets "a"
            tgtB <- findTarget targets "b"
            assertEqual "a blocked" (Just "column-read-elsewhere") (targetBlocked tgtA)
            assertEqual "b unblocked" Nothing (targetBlocked tgtB)
            assertEqual "b ordinal" 1 (targetOrdinal tgtB)
            assertEqual
                "b site kinds"
                [CreateDefSite, InsertListSite, ValuesItemSite, ValuesItemSite]
                (map siteKind (targetSites tgtB))
            assertEqual "b slices" [", b INT", ", b", ", 10", ", 20"] (siteSlices sql tgtB)
            assertEqual
                "b applied"
                "CREATE TABLE t(a INT);\nINSERT INTO t(a) VALUES (1), (3);\nSELECT a FROM t ORDER BY a;"
                (applySites sql tgtB)
        , testCase "implicit bundle binds by definition order" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t VALUES (1, 10), (3, 20);"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtB <- findTarget targets "b"
            assertEqual "b unblocked" Nothing (targetBlocked tgtB)
            assertEqual "b slices" [", b INT", ", 10", ", 20"] (siteSlices sql tgtB)
            assertEqual
                "b applied"
                "CREATE TABLE t(a INT);\nINSERT INTO t VALUES (1), (3);"
                (applySites sql tgtB)
        , testCase "constraint blocks only constrained column" do
            let sql = "CREATE TABLE t(a INT, b INT PRIMARY KEY);\nINSERT INTO t(a, b) VALUES (1, 2);"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtA <- findTarget targets "a"
            tgtB <- findTarget targets "b"
            assertEqual "a unblocked" Nothing (targetBlocked tgtA)
            assertEqual "b blocked" (Just "column-constraint-ref") (targetBlocked tgtB)
        , testCase "star projection blocks all columns" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nSELECT * FROM t;"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtA <- findTarget targets "a"
            tgtB <- findTarget targets "b"
            assertEqual "a star" (Just "column-star-projection") (targetBlocked tgtA)
            assertEqual "b star" (Just "column-star-projection") (targetBlocked tgtB)
        , testCase "DuckDB COLUMNS selectors protect the input shape even inside expressions" $ do
            let prefix = "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (1,2); "
                check query expected = do
                    (units, targets) <- parseAndAssemble DuckDB (prefix <> query)
                    assertEqual "fully parsed" (replicate 3 Nothing) (map unitParseError units)
                    assertEqual (BSC.unpack query) expected . targetBlocked =<< findTarget targets "b"
            check "SELECT a, COLUMNS(* RENAME (b AS z)) FROM t;" (Just "column-unknown-source")
            check "SELECT a, max(COLUMNS('^b$')) FROM t GROUP BY a;" (Just "column-unknown-source")
            check "SELECT a, count(*) FROM t GROUP BY a;" Nothing
            check "SELECT a, (t.*) FROM t;" (Just "column-star-projection")
            check "SELECT a, t.* ILIKE 'B' FROM t;" (Just "column-unknown-source")
            check "SELECT a FROM t WHERE * LIKE 'b';" (Just "column-unknown-source")
            check "SELECT a FROM t ORDER BY * LIKE 'b';" (Just "column-unknown-source")
            check "SELECT a FROM t WHERE (* GLOB 'b') AND true;" (Just "column-unknown-source")
            (_, structTargets) <-
                parseAndAssemble DuckDB "CREATE TABLE t(a INT,s STRUCT(b INT)); SELECT a,s.* FROM t;"
            assertEqual "STRUCT star" (Just "column-unknown-source") . targetBlocked
                =<< findTarget structTargets "s"
        , testCase "DuckDB dotted fields protect the STRUCT source but not the field name" $ do
            forM_ ["s.b", "q.s.b"] $ \field -> do
                (units, targets) <-
                    parseAndAssemble DuckDB $
                        "CREATE TABLE t(a INT,s STRUCT(b INT),b INT); INSERT INTO t VALUES (1,{'b':2},3); "
                            <> "SELECT a,"
                            <> field
                            <> " FROM t AS q;"
                assertEqual "fully parsed" (replicate 3 Nothing) (map unitParseError units)
                assertEqual "source" (Just "column-read-elsewhere") . targetBlocked =<< findTarget targets "s"
                assertEqual "unrelated scalar" Nothing . targetBlocked =<< findTarget targets "b"
        , testCase "DuckDB alias lists depend on row shape, not on comment bytes" $ do
            let setup = "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (1,2); "
                check suffix expected = do
                    (units, targets) <- parseAndAssemble DuckDB (setup <> suffix)
                    assertEqual "all statements parse" (replicate 3 Nothing) (map unitParseError units)
                    forM_ ["a", "b"] (assertEqual (BSC.unpack suffix) expected . targetBlocked <=< findTarget targets)
            forM_ ["", "/* ordinary comment */", "-- TABLE\n"] $ \comment -> do
                check ("SELECT q.x " <> comment <> " FROM t AS q(x,y);") (Just "column-star-projection")
                check ("SELECT 1 " <> comment <> " FROM t AS q;") Nothing
        , testCase "DuckDB grouped aliases keep the join's output shape" $ do
            let sql =
                    "CREATE TABLE a(x INT,y INT); CREATE TABLE b(i INT,j INT); "
                        <> "INSERT INTO a VALUES (1,2); INSERT INTO b VALUES (3,4); "
                        <> "SELECT z.x FROM (a JOIN b ON true) AS z;"
            (units, targets) <- parseAndAssemble DuckDB sql
            assertEqual "all statements parse" (replicate 5 Nothing) (map unitParseError units)
            forM_
                ["x", "y", "i", "j"]
                ( assertEqual "unresolved join output" (Just "column-unknown-source") . targetBlocked
                    <=< findTarget targets
                )
        , testCase "JOIN contract: wildcard exposes only the left input" do
            let sql =
                    Join.script Join.filteringSetup (Join.filteringQuery "SEMI")
            (_, targets) <- parseAndAssemble DuckDB sql
            lhs <- findTarget targets "a_value"
            rhs <- findTarget targets "b_value"
            assertEqual "left column is returned" (Just "column-star-projection") (targetBlocked lhs)
            assertEqual "right non-key column is not returned" Nothing (targetBlocked rhs)
        , testCase "MariaDB CYCLE RESTRICT disables positional key bundles only for the keyed CTE" $ do
            let sql clause =
                    "WITH RECURSIVE r(n,k) AS (SELECT 1,0 UNION ALL SELECT 2,0)"
                        <> clause
                        <> " SELECT n FROM r;"
                cteColumns = map targetColumn . filter ((== Name [Ident "r"]) . targetTable)
            (_, ordinary) <- parseAndAssemble MariaDB (sql "")
            assertEqual
                "ordinary set branches still offer the unused ordinal"
                [Ident "k"]
                (filter (== Ident "k") (cteColumns ordinary))
            (units, keyed) <- parseAndAssemble MariaDB (sql " CYCLE k RESTRICT")
            assertEqual "the keyed variant parses" [Nothing] (map unitParseError units)
            assertEqual "no positional bundle can delete the cycle key" [] (cteColumns keyed)
        , testCase "PostgreSQL ROWS FROM join keys cannot be removed as unrelated columns" $
            forM_ ["JOIN", "NATURAL JOIN"] $ \joinText -> do
                let sql =
                        "CREATE TABLE cfg(id int,payload int); INSERT INTO cfg VALUES (2,9);"
                            <> "SELECT c.payload FROM cfg c "
                            <> joinText
                            <> " ROWS FROM (generate_series(1,1)) AS r(id)"
                            <> (if joinText == "JOIN" then " USING (id);" else ";")
                (units, targets) <- parseAndAssemble PostgreSQL sql
                assertEqual "all statements parse" (replicate 3 Nothing) (map unitParseError units)
                let reason =
                        if joinText == "JOIN" then "column-read-elsewhere" else "column-unknown-source"
                assertEqual "the table's unprojected match key is protected" (Just reason)
                    . targetBlocked
                    =<< findTarget targets "id"
        , testCase "ClickHouse JOIN strictness wildcard retains both projected inputs" $ do
            let sql =
                    "CREATE TABLE a(id UInt8, a_value UInt8) ENGINE=Memory;"
                        <> "CREATE TABLE b(id UInt8, b_value UInt8) ENGINE=Memory;"
                        <> "INSERT INTO a VALUES (1,2); INSERT INTO b VALUES (1,3);"
                        <> "SELECT * FROM a RIGHT SEMI JOIN b USING(id);"
            (_, targets) <- parseAndAssemble ClickHouse sql
            forM_
                ["a_value", "b_value"]
                ( assertEqual "projected column is exposed" (Just "column-star-projection") . targetBlocked
                    <=< findTarget targets
                )
        , testCase "ClickHouse JOIN strictness keeps explicit physical columns under an alias list" $ do
            let sql =
                    "CREATE TABLE a(id UInt8, p UInt8, unused UInt8) ENGINE=Memory;"
                        <> "CREATE TABLE b(id UInt8, z UInt8) ENGINE=Memory;"
                        <> "INSERT INTO a VALUES (1,2,3); INSERT INTO b VALUES (1,4);"
                        <> "SELECT l.p FROM a AS l(id,p) ANY LEFT JOIN b ON l.id=b.id;"
            (_, targets) <- parseAndAssemble ClickHouse sql
            assertEqual "projected physical column cannot be deleted" (Just "column-read-elsewhere")
                . targetBlocked
                =<< findTarget targets "p"
            assertEqual "unreferenced column is still eligible" Nothing
                . targetBlocked
                =<< findTarget targets "unused"
        , mariaDBHistoryCutoffColumnsTests
        , testCase
            "ClickHouse OPTIMIZE DEDUPLICATE BY protects comparison and survivor columns only in its table"
            $ do
                let sql =
                        "CREATE TABLE t(k UInt8,g UInt8,payload UInt8) ENGINE=MergeTree ORDER BY k;"
                            <> "INSERT INTO t VALUES (1,2,3),(1,2,4);"
                            <> "CREATE TABLE noise(z UInt8, unused UInt8) ENGINE=Memory;"
                            <> "INSERT INTO noise VALUES (5,6);"
                            <> "OPTIMIZE TABLE t FINAL DEDUPLICATE BY k,g; SELECT count() FROM t;"
                (units, targets) <- parseAndAssemble ClickHouse sql
                assertEqual "all statements parse" (replicate (length units) Nothing) (map unitParseError units)
                forM_
                    ["g", "payload"]
                    ( assertEqual "scoped storage operation protects this column" (Just "column-unknown-source")
                        . targetBlocked
                        <=< findTarget targets
                    )
                assertEqual "unrelated table remains editable" Nothing . targetBlocked
                    =<< findTarget targets "unused"
        , testCase
            "ClickHouse OPTIMIZE DEDUPLICATE BY preserves the input columns of a partition query's star"
            $ do
                let sql =
                        "CREATE TABLE t(p UInt8,q UInt8,k UInt8,g UInt8) ENGINE=MergeTree PARTITION BY (p,q) ORDER BY k;"
                            <> "INSERT INTO t VALUES (1,2,1,3);"
                            <> "CREATE TABLE cfg(pick UInt8,next_pick UInt8,padding UInt8) ENGINE=Memory;"
                            <> "INSERT INTO cfg VALUES (2,1,3);"
                            <> "OPTIMIZE TABLE t PARTITION tuple(1,tupleElement((SELECT * FROM cfg),1)) FINAL DEDUPLICATE BY p,q,k,g;"
                (units, targets) <- parseAndAssemble ClickHouse sql
                assertEqual
                    "statement parsed with typed partition selector"
                    (replicate (length units) Nothing)
                    (map unitParseError units)
                assertEqual "star keeps its positional projection" (Just "column-star-projection")
                    . targetBlocked
                    =<< findTarget targets "pick"
        , testCase "ClickHouse OFFSET FETCH preserves source columns of a count subquery's star" $ do
            let sql =
                    "CREATE TABLE cfg(pad UInt8, n UInt8, extra UInt8) ENGINE=Memory;"
                        <> "INSERT INTO cfg VALUES (8,1,3);"
                        <> "SELECT number FROM numbers(4) ORDER BY number FETCH NEXT tupleElement((SELECT * FROM cfg),2) ROWS ONLY;"
            (units, targets) <- parseAndAssemble ClickHouse sql
            assertEqual "all statements parse" (replicate 3 Nothing) (map unitParseError units)
            assertEqual "the tuple's first position cannot disappear" (Just "column-star-projection")
                . targetBlocked
                =<< findTarget targets "pad"
        , testCase "DuckDB POSITIONAL JOIN protects both physical inputs from column removal" $ do
            let sql =
                    "CREATE TABLE a(k INT, a_unused INT);"
                        <> "CREATE TABLE b(z INT, b_rank INT);"
                        <> "INSERT INTO a VALUES (1,2); INSERT INTO b VALUES (3,4);"
                        <> "SELECT l.k,r.z FROM (SELECT k FROM a) l "
                        <> "POSITIONAL JOIN (SELECT z,b_rank FROM b ORDER BY 2) r;"
            (_, targets) <- parseAndAssemble DuckDB sql
            forM_
                ["a_unused", "b_rank"]
                ( assertEqual "positional source is fenced" (Just "column-dependent-object") . targetBlocked
                    <=< findTarget targets
                )
        , testCase "ClickHouse PASTE JOIN protects both physical inputs from column removal" $ do
            let sql =
                    "CREATE TABLE a(k UInt8, a_unused UInt8) ENGINE=Memory;"
                        <> "CREATE TABLE b(z UInt8, b_rank UInt8) ENGINE=Memory;"
                        <> "INSERT INTO a VALUES (1,2); INSERT INTO b VALUES (3,4);"
                        <> "SELECT l.k,r.z FROM (SELECT k FROM a) l "
                        <> "PASTE JOIN (SELECT z,b_rank FROM b ORDER BY 2) r;"
            (_, targets) <- parseAndAssemble ClickHouse sql
            forM_
                ["a_unused", "b_rank"]
                ( assertEqual "positional source is fenced" (Just "column-dependent-object") . targetBlocked
                    <=< findTarget targets
                )
        , testCase "ClickHouse PASTE JOIN disables local projection bundles that shift an ordinal sort" $ do
            let sql op =
                    "CREATE TABLE a(p UInt8) ENGINE=Memory;"
                        <> "CREATE TABLE b(pad UInt8,z UInt8,k UInt8) ENGINE=Memory;"
                        <> "INSERT INTO a VALUES (1); INSERT INTO b VALUES (2,3,4);"
                        <> "WITH r(pad,z,k) AS (SELECT pad,z,k FROM b ORDER BY 2) SELECT a.p,r.z FROM a "
                        <> op
                        <> " JOIN r;"
                aliases ts = [targetColumn t | t <- ts, targetTable t == Name [Ident "r"]]
            (_, ordinary) <- parseAndAssemble ClickHouse (sql "CROSS")
            (_, positional) <- parseAndAssemble ClickHouse (sql "PASTE")
            assertEqual
                "ordinary query has the CTE projection candidates"
                [Ident "pad", Ident "z", Ident "k"]
                (aliases ordinary)
            assertEqual "no ordinal-shifting bundle for PASTE" [] (aliases positional)
        , testCase "ClickHouse PASTE JOIN guards generator projection bundles with no read facts" $
            forM_ [True, False] $ \syntaxEdits -> do
                let assemble = parseAndAssembleWithSyntaxEdits syntaxEdits ClickHouse
                    ordinarySql = Join.generatorOrdinalQuery "CROSS" True
                (_, ordinary) <- assemble ordinarySql
                (units, positional) <- assemble (Join.generatorOrdinalQuery "PASTE" True)
                pad <- findTarget ordinary "pad"
                assertEqual "ordinary CROSS still offers the CTE column bundle" Nothing (targetBlocked pad)
                assertEqual
                    "the candidate rewrites both ordinal lists"
                    (Join.generatorOrdinalQuery "CROSS" False)
                    (applySites ordinarySql pad)
                assertEqual "the generator query really parsed" [Nothing] (map unitParseError units)
                assertEqual
                    "there are no physical relation reads"
                    []
                    [r | u <- units, Just f <- [unitFacts u], ReadOp r <- factOps (factSemantics f)]
                assertEqual "PASTE must not offer the same ordinal-shifting bundle" [] positional
        , testCase "PostgreSQL JSONB existence operator blocks edits to composite columns" $
            forM_
                [ "SELECT q.n, q.* ? 'x' FROM t AS q;"
                , "SELECT q.n FROM t AS q GROUP BY q.n, q.* ? 'x';"
                ]
                \query -> do
                    let sql = "CREATE TABLE t(n int,m int); INSERT INTO t VALUES (1,1); " <> query
                    (_, targets) <- parseAndAssemble PostgreSQL sql
                    assertEqual "m must remain available to the composite operand" (Just "column-unknown-source")
                        . targetBlocked
                        =<< findTarget targets "m"
        , testCase "mixed star and explicit read still blocks as star" do
            let sql =
                    "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nSELECT t1.*, t2.a FROM t AS t1 JOIN t AS t2 ON t1.a = t2.a;"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtA <- findTarget targets "a"
            tgtB <- findTarget targets "b"
            assertEqual "a star" (Just "column-star-projection") (targetBlocked tgtA)
            assertEqual "b star" (Just "column-star-projection") (targetBlocked tgtB)
        , testCase "parse error unit blocks everything" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nGARBAGE (((;"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtA <- findTarget targets "a"
            tgtB <- findTarget targets "b"
            assertEqual "a blocked" (Just "column-unknown-source") (targetBlocked tgtA)
            assertEqual "b blocked" (Just "column-unknown-source") (targetBlocked tgtB)
        , testCase "parent FK blocks referenced column only; implicit blocks whole parent" do
            let sql1 =
                    "CREATE TABLE t(a INT, b INT);\nCREATE TABLE u(x INT REFERENCES t(b));\nINSERT INTO t(a, b) VALUES (1, 2);"
            (_, t1) <- parseAndAssemble SQLite sql1
            assertEqual "a free" Nothing . targetBlocked =<< findTarget t1 "a"
            assertEqual "b dep" (Just "column-dependent-object") . targetBlocked =<< findTarget t1 "b"

            let sql2 =
                    "CREATE TABLE t(a INT, b INT);\nCREATE TABLE u(x INT, FOREIGN KEY (x) REFERENCES t);\nINSERT INTO t(a, b) VALUES (1, 2);"
            (_, t2) <- parseAndAssemble SQLite sql2
            assertEqual "a dep" (Just "column-dependent-object") . targetBlocked =<< findTarget t2 "a"
            assertEqual "b dep" (Just "column-dependent-object") . targetBlocked =<< findTarget t2 "b"
        , testCase "rename chain two hops binds each segment" do
            let sql =
                    "CREATE TABLE t(a INT, b INT);\n\
                    \INSERT INTO t(a, b) VALUES (1, 2);\n\
                    \ALTER TABLE t RENAME TO u;\n\
                    \INSERT INTO u(a, b) VALUES (3, 4);\n\
                    \ALTER TABLE u RENAME TO v;\n\
                    \INSERT INTO v(a, b) VALUES (5, 6);"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtB <- findTarget targets "b"
            assertEqual "b unblocked" Nothing (targetBlocked tgtB)
            assertEqual "7 sites" [1, 2, 2, 4, 4, 6, 6] (map siteStmt (targetSites tgtB))
            assertEqual
                "applied across renames"
                "CREATE TABLE t(a INT);\n\
                \INSERT INTO t(a) VALUES (1);\n\
                \ALTER TABLE t RENAME TO u;\n\
                \INSERT INTO u(a) VALUES (3);\n\
                \ALTER TABLE u RENAME TO v;\n\
                \INSERT INTO v(a) VALUES (5);"
                (applySites sql tgtB)
        , testCase "alter add/drop/rename column narrows to affected columns with explicit inserts" do
            let sql =
                    "CREATE TABLE t(a INT, b INT, c INT);\n\
                    \ALTER TABLE t RENAME COLUMN c TO d;\n\
                    \INSERT INTO t(a, b, d) VALUES (1, 2, 3);\n\
                    \SELECT a FROM t ORDER BY a;"
            (_, targets) <- parseAndAssemble SQLite sql
            assertEqual "b free" Nothing . targetBlocked =<< findTarget targets "b"
            assertEqual "c gen" (Just "column-generation-ambiguous") . targetBlocked =<< findTarget targets "c"
            assertEqual "a read" (Just "column-read-elsewhere") . targetBlocked =<< findTarget targets "a"
        , testCase "sibling qualification ambiguity blocks touched columns" do
            let sql1 = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nSELECT b FROM main.t;"
            (_, t1) <- parseAndAssemble SQLite sql1
            assertEqual "b amb" (Just "column-ambiguous-binding") . targetBlocked =<< findTarget t1 "b"
            assertEqual "a free" Nothing . targetBlocked =<< findTarget t1 "a"

            let sql2 =
                    "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nINSERT INTO main.t VALUES (3, 4);"
            (_, t2) <- parseAndAssemble SQLite sql2
            assertEqual "a amb" (Just "column-ambiguous-binding") . targetBlocked =<< findTarget t2 "a"
            assertEqual "b amb" (Just "column-ambiguous-binding") . targetBlocked =<< findTarget t2 "b"
        , testCase "arity mismatch and ragged rows block as span-incomplete" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t VALUES (1, 10), (3);"
            (_, targets) <- parseAndAssemble SQLite sql
            assertEqual "a span" (Just "column-span-incomplete") . targetBlocked =<< findTarget targets "a"
            assertEqual "b span" (Just "column-span-incomplete") . targetBlocked =<< findTarget targets "b"
        , testCase "writes without their own row geometry fence only their target" $ do
            let setup =
                    "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (1,2); "
                        <> "CREATE TABLE u(x INT,y INT); INSERT INTO u VALUES (5,6); "
                cte = "WITH p AS (INSERT INTO t VALUES (3,4) RETURNING a) "
                check query positions = do
                    (units, targets) <- parseAndAssemble PostgreSQL (setup <> query)
                    assertEqual "all statements parse" (replicate 5 Nothing) (map unitParseError units)
                    b <- findTarget targets "b"
                    assertEqual "unpaired write protects t" (Just "column-insert-shape") (targetBlocked b)
                    y <- findTarget targets "y"
                    assertEqual "u is still editable" Nothing (targetBlocked y)
                    assertEqual "only u spans" positions (map siteStmt (targetSites y))
            check (cte <> "SELECT a FROM p;") [3, 4]
            check (cte <> "INSERT INTO u VALUES (7,8);") [3, 4, 5]
            check (cte <> "INSERT INTO t VALUES (7,8);") [3, 4]
            check "COPY t FROM STDIN;" [3, 4]
        , testCase "a late shape fence retains only the ordered prefix of edit sites" $ do
            let prefix =
                    "CREATE TABLE t(a INT,b INT); INSERT INTO t(a,b) VALUES (1,2),(3,4); "
                        <> "SELECT 1; INSERT INTO t VALUES (5,6); "
                sql = prefix <> "INSERT INTO t VALUES (7,8) RETURNING a; INSERT INTO t VALUES (9,10);"
            (_, before) <- parseAndAssemble SQLite prefix
            (_, after) <- parseAndAssemble SQLite sql
            editable <- findTarget before "b"
            blocked <- findTarget after "b"
            assertEqual "earlier writes are editable" Nothing (targetBlocked editable)
            assertEqual "ordered sites across gaps" [1, 2, 2, 2, 4] (map siteStmt (targetSites editable))
            assertEqual "first uneditable write" (Just "column-insert-shape") (targetBlocked blocked)
            assertEqual "keep the same sites in the same order" (targetSites editable) (targetSites blocked)
        , testCase "returning blocks as insert-shape" do
            let sql = "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2) RETURNING a;"
            (_, targets) <- parseAndAssemble SQLite sql
            assertEqual "a shape" (Just "column-insert-shape") . targetBlocked =<< findTarget targets "a"
            assertEqual "b shape" (Just "column-insert-shape") . targetBlocked =<< findTarget targets "b"
        , testCase "explicit INSERT SELECT locks the target list and every branch to the table ordinal" do
            let sql =
                    "CREATE TABLE t(a INT, b INT);\nINSERT INTO t(b, a) SELECT 2, 1 UNION ALL SELECT 4, 3;\nSELECT a FROM t;"
            (_, targets) <- parseAndAssemble SQLite sql
            target <- findTarget targets "b"
            assertEqual "bundle is available" Nothing (targetBlocked target)
            assertEqual
                "both branch positions are removed"
                [CreateDefSite, InsertListSite, ProjectionItemSite, ProjectionItemSite]
                (map siteKind (targetSites target))
            assertEqual
                "reordered explicit list uses its own ordinal"
                "CREATE TABLE t(a INT);\nINSERT INTO t(a) SELECT 1 UNION ALL SELECT 3;\nSELECT a FROM t;"
                (applySites sql target)
        , testCase "set operations and explicit output aliases retain matching arity" do
            forM_
                [
                    ( "SELECT 1, 2 INTERSECT SELECT 1, 3 EXCEPT SELECT 0, 4;"
                    , "SELECT 1 INTERSECT SELECT 1 EXCEPT SELECT 0;"
                    )
                ,
                    ( "WITH c(a, b) AS (SELECT 1, 2 UNION SELECT 3, 4) SELECT a FROM c;"
                    , "WITH c(a) AS (SELECT 1 UNION SELECT 3) SELECT a FROM c;"
                    )
                , ("CREATE VIEW v(a, b) AS SELECT 1, 2;", "CREATE VIEW v(a) AS SELECT 1;")
                ]
                $ \(sql, expected) -> do
                    (_, targets) <- parseAndAssemble SQLite sql
                    case find ((== 1) . targetOrdinal) targets of
                        Nothing -> assertFailure "missing projection bundle"
                        Just target -> assertEqual "one ordinal removed in every participating list" expected (applySites sql target)
        , testCase "transaction on unrelated table does not block clean table" do
            let sql =
                    "BEGIN;\nCREATE TABLE other(x INT);\nINSERT INTO other VALUES (1);\nCOMMIT;\n\
                    \CREATE TABLE t(a INT, b INT);\nINSERT INTO t(a, b) VALUES (1, 2);\nSELECT a FROM t ORDER BY a;"
            (_, targets) <- parseAndAssemble SQLite sql
            tgtB <- findTarget targets "b"
            assertEqual "b free" Nothing (targetBlocked tgtB)
            assertEqual "3 sites" 3 (length (targetSites tgtB))
        , testCase "DuckDB positional MERGE protects the target width but not unrelated tables" $ do
            let sql =
                    "CREATE TABLE t(a INT, b INT); CREATE TABLE u(c INT, loose INT); INSERT INTO u(c, loose) VALUES (1, 2); MERGE INTO t USING (SELECT 3 AS x, 7 AS y) s ON false WHEN NOT MATCHED THEN INSERT BY POSITION;"
            (_, targets) <- parseAndAssemble DuckDB sql
            forM_ ["a", "b"] $ \name -> do
                target <- findTarget targets name
                assertBool "no unpaired target-width deletion" (isJust (targetBlocked target))
            assertEqual "an unrelated table stays editable" Nothing . targetBlocked
                =<< findTarget targets "loose"
        , testCase "PostgreSQL alter column USING and ROLLBACK AND CHAIN" do
            let sql1 =
                    "CREATE TABLE t(a INT, b INT, c INT);\nALTER TABLE t ALTER COLUMN a TYPE BIGINT USING (a + b);\nINSERT INTO t(a, b, c) VALUES (1, 2, 3);"
            (_, t1) <- parseAndAssemble PostgreSQL sql1
            assertEqual "a gen" (Just "column-generation-ambiguous") . targetBlocked =<< findTarget t1 "a"
            assertEqual "b gen" (Just "column-generation-ambiguous") . targetBlocked =<< findTarget t1 "b"
            assertEqual "c free" Nothing . targetBlocked =<< findTarget t1 "c"

            let sql2 =
                    "CREATE TABLE t(a INT, b INT);\nBEGIN;\nROLLBACK AND CHAIN;\nINSERT INTO t(a, b) VALUES (1, 2);\nCOMMIT;\nSELECT a FROM t ORDER BY a;"
            (_, t2) <- parseAndAssemble PostgreSQL sql2
            assertEqual "b tx opaque" (Just "column-unknown-source") . targetBlocked =<< findTarget t2 "b"
        ]

mariaDBHistoryCutoffColumnsTests :: TestTree
mariaDBHistoryCutoffColumnsTests =
    testGroup
        "MariaDB DELETE HISTORY cutoff column edits"
        [ testCase "cutoff preserves the source column while allowing padding edits" $ do
            targets <- isolateCutoff "SELECT cutoff FROM cfg"
            pad <- findTarget targets "padding"
            assertEqual "unrelated cutoff-table column is still editable" Nothing (targetBlocked pad)
            assertEqual
                "padding has atomically aligned CREATE and INSERT sites"
                [CreateDefSite, ValuesItemSite]
                (map siteKind (targetSites pad))
            assertEqual "the required cutoff column is not a deletion candidate" (Just "column-read-elsewhere")
                . targetBlocked
                =<< findTarget targets "cutoff"
        , testCase "cutoff preserves a nested star projection" $ do
            targets <- isolateCutoff "SELECT cutoff FROM (SELECT * FROM cfg) AS s"
            forM_
                ["cutoff", "padding"]
                ( assertEqual "nested star still protects every position" (Just "column-star-projection")
                    . targetBlocked
                    <=< findTarget targets
                )
        ]
    where
        isolateCutoff query = do
            let sql =
                    "CREATE TABLE h(i INT PRIMARY KEY) ENGINE=InnoDB WITH SYSTEM VERSIONING;"
                        <> "CREATE TABLE cfg(cutoff DATETIME(6),padding INT);"
                        <> "INSERT INTO cfg VALUES ('2025-01-01',7);"
                        <> "DELETE HISTORY FROM h BEFORE SYSTEM_TIME ("
                        <> query
                        <> ");"
                profile = dialectProfile MariaDB
                rules = identifierRulesFor MariaDB defaultServerConfig
            (units, guardedTargets) <- parseAndAssemble MariaDB sql
            assertEqual "typed history purge parses" (replicate 4 Nothing) (map unitParseError units)
            assertEqual
                "production still has the unrelated implicit-commit fence"
                (Just "column-unknown-source")
                . targetBlocked
                =<< findTarget guardedTargets "padding"
            -- At this layer isolate the read fence from the CREATE's independent
            -- implicit-commit fence. A TEMPORARY cfg has a generation fence instead.
            isolated <- case units of
                [h, cfg, ins, purge] ->
                    pure [h, cfg {unitFacts = omitImplicitCommit <$> unitFacts cfg}, ins, purge]
                other -> assertFailure (show other)
            script <- either (assertFailure . show) pure (parseScriptUnits profile sql)
            let input unit (split, stmt) = do
                    L _ ast <- either (assertFailure . show) pure stmt
                    facts <- maybe (assertFailure "missing semantic facts") pure (unitFacts unit)
                    let parsed = PreParsedUnit profile rules (splitUnitTokens split) False ast
                    pure (AnalyzedUnit (unitStatement unit) (factSemantics facts) parsed)
            assertEqual "one parse per unit" (length isolated) (length script)
            assembleColumnsWith sql <$> zipWithM input isolated script
        omitImplicitCommit facts =
            facts {factSemantics = (factSemantics facts) {factPreTx = [], factPostTx = []}}
