-- | Dialect-specific AST shape, regression, script, and corpus parser checks.
module ParserChecks.AstAndScriptChecks (
    dialectAstTests,
    reviewedRegressions,
    dialectProductionTests,
    scriptTests,
    realFuzzCorpusTests,
) where

import Control.Monad (forM_, (>=>))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.List (isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text.Encoding (encodeUtf8)
import FrontendAstInvariants (validateStatementInvariants)
import JoinContractFixtures qualified as Join
import Occam.Frontend.Parser
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Frontend.Splitter (countSQLStatements, splitSQL)
import Occam.Parser (ServerConfig (..), defaultServerConfig)
import Occam.Parser.Dialect (
    DialectProfile (..),
    clickhouseProfile,
    duckdbProfile,
    mariadbProfile,
    mysqlProfile,
    postgresqlProfile,
    sqliteProfile,
 )
import Occam.Parser.Grammar (
    ExprGrammar (..),
    GrammarProfile (..),
    InRhsStyle (..),
    QueryGrammar (..),
    SelectIntoMode (..),
 )
import ParserChecks.Support
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- ---------------------------------------------------------------------------
-- Dialect-specific AST shapes
-- ---------------------------------------------------------------------------

assertRejected :: DialectProfile -> BS.ByteString -> IO ()
assertRejected profile sql = case parseScript profile sql of
    Left _ -> pure ()
    Right other -> assertFailure ("expected a parse error for " <> show sql <> ", got " <> show other)

mysqlSymbolicOperators :: TestTree
mysqlSymbolicOperators =
    testGroup
        "MySQL-family symbolic logical operators"
        ( concatMap family [mysqlProfile, mariadbProfile]
            ++ [ testCase "PostgreSQL keeps concat and overlap" $ do
                    check postgresqlProfile "SELECT 1 || 2 + 3" OpConcat OpAdd "2 + 3"
                    L _ expr <- singleSelectExpr postgresqlProfile "SELECT a && b"
                    case expr of
                        ExprBinary OpOverlap _ _ -> pure ()
                        other -> assertFailure (show other)
               , testCase "MariaDB Oracle mode implies concat" $
                    check (configured "ORACLE" mariadbProfile) "SELECT 1 + 2 || 3" OpAdd OpConcat "2 || 3"
               ]
        )
    where
        configured modes = configureSqlMode defaultServerConfig {serverVariables = Map.singleton "sql_mode" modes}
        check profile sql root right rhs = do
            L sp expr <- singleSelectExpr profile sql
            assertSlice sql sp (BS.drop 7 sql)
            expectBinaryRight sql root right rhs expr
        expectBinaryRight sql root right rhs = \case
            ExprBinary op _ (L sp (ExprBinary nested _ _)) -> do
                assertEqual "outer operator" root op
                assertEqual "right operator" right nested
                assertSlice sql sp rhs
            other -> assertFailure ("unexpected expression: " <> show other)
        family profile =
            [ testCase (show (dialectId profile) <> " default || and && use logical precedence") $ do
                check profile "SELECT 1 || 0 AND 0" OpOr OpAnd "0 AND 0"
                check profile "SELECT 1 OR 0 && 0" OpOr OpAnd "0 && 0"
                check profile "SELECT 1 XOR 1 && 0" OpXor OpAnd "1 && 0"
            , testCase (show (dialectId profile) <> " configured concat binds above arithmetic/bitwise XOR") $ do
                let concatProfile = configured "pIpEs_As_CoNcAt, STRICT_TRANS_TABLES" profile
                check concatProfile "SELECT 1 + 2 || 3" OpAdd OpConcat "2 || 3"
                check concatProfile "SELECT 5 ^ 2 || 3" OpBitXor OpConcat "2 || 3"
                check concatProfile "SELECT 1 && 2 || 3" OpAnd OpConcat "2 || 3"
                check (configured "ANSI" profile) "SELECT 1 + 2 || 3" OpAdd OpConcat "2 || 3"
            , testCase (show (dialectId profile) <> " SET scopes and changes are ordered across units") $ do
                let sql =
                        "SET GLOBAL sql_mode='PIPES_AS_CONCAT'; SELECT 1 || 0 && 0;"
                            <> "SET @@local.`sql_mode`='PIPES_AS_CONCAT'; SELECT 1 + 2 || 3;"
                            <> "SET LOCAL sql_mode=''; SELECT 1 || 0 && 0;"
                parseStatements profile sql >>= \case
                    [_, before, _, concatEnabled, _, reset] -> do
                        expectBinaryRight sql OpOr OpAnd "0 && 0" . locValue =<< expectSelectSingleItemExpr before
                        expectBinaryRight sql OpAdd OpConcat "2 || 3" . locValue
                            =<< expectSelectSingleItemExpr concatEnabled
                        expectBinaryRight sql OpOr OpAnd "0 && 0" . locValue =<< expectSelectSingleItemExpr reset
                    other -> assertFailure (show other)
            , testCase (show (dialectId profile) <> " unknown mode does not guess a || expression AST") $ do
                let sql = "SET sql_mode=@m; SELECT 1 || 0; SELECT '||'; SELECT 1 && 0; SET sql_mode=''; SELECT 1 || 0;"
                parseStatements profile sql >>= \case
                    [_, L sp StatementOpaqueMySQLPipes, quoted, andQuery, _, reset] -> do
                        assertSlice sql sp "SELECT 1 || 0"
                        _ <- expectSelect quoted
                        expectOperator andQuery OpAnd
                        expectOperator reset OpOr
                    other -> assertFailure (show other)
                badCfg <- parseSingle (configured "@@global.sql_mode" profile) "SELECT 1 || 0"
                assertEqual "unknown configured state" StatementOpaqueMySQLPipes (locValue badCfg)
            , testCase (show (dialectId profile) <> " opaque code can change the mode") $ do
                let sql = "/*! SET sql_mode='PIPES_AS_CONCAT' */; SELECT 1 || 0;"
                stmts <- parseStatements profile sql
                assertEqual
                    "both opaque units remain visible"
                    [StatementOpaqueExecutableComment, StatementOpaqueMySQLPipes]
                    (map locValue stmts)
            ]
        expectOperator stmt wanted = do
            L _ expr <- expectSelectSingleItemExpr stmt
            case expr of
                ExprBinary actual _ _ -> assertEqual "binary operator" wanted actual
                other -> assertFailure (show other)

cteBodyTests :: TestTree
cteBodyTests =
    testGroup
        "CTE body dialect gates"
        [ testCase "check each write verb, with or without a local WITH" $
            forM_ ["", "WITH q AS (SELECT 1) "] $ \prefix ->
                forM_
                    [ ("INSERT", "INSERT INTO t VALUES (1) RETURNING a")
                    , ("UPDATE", "UPDATE t SET a=1")
                    , ("DELETE", "DELETE FROM t")
                    , ("MERGE", "MERGE INTO t USING u ON t.a=u.a WHEN MATCHED THEN DELETE")
                    ]
                    $ \(verb, body) -> do
                        let sql = "WITH p AS (" <> prefix <> body <> ") SELECT 3;"
                            (accept, reject) =
                                if verb == "MERGE"
                                    then ([postgresqlProfile], duckdbProfile : queryOnly)
                                    else ([postgresqlProfile, duckdbProfile], queryOnly)
                        forM_ accept $ \profile -> validateStatementInvariants sql =<< parseSingle profile sql
                        forM_ reject $ \profile -> case parseScript profile sql of
                            Left err -> do
                                assertEqual "dialect gate" ParseUnsupported (parseErrorKind err)
                                assertSlice sql (parseErrorSpan err) verb
                            Right stmt -> assertFailure (show (dialectId profile, stmt))
        , testCase "only PostgreSQL allows a modifying CTE alongside recursive bindings" do
            let sql =
                    "WITH RECURSIVE i AS (INSERT INTO u SELECT x FROM q RETURNING x), q AS (SELECT 7 AS x) SELECT * FROM i;"
            validateStatementInvariants sql =<< parseSingle postgresqlProfile sql
            case parseScript duckdbProfile sql of
                Left err -> assertEqual "recursive DML is unsupported" ParseUnsupported (parseErrorKind err)
                Right parsed -> assertFailure (show parsed)
        , testCase "MERGE can follow a CTE list even where it cannot be a CTE body" $
            forM_ [postgresqlProfile, duckdbProfile] $ \profile -> do
                let sql = "WITH p AS (SELECT 3 AS a) MERGE INTO t USING p ON t.a=p.a WHEN MATCHED THEN DELETE;"
                validateStatementInvariants sql =<< parseSingle profile sql
        , testCase "DuckDB ^@ is one infix operator above equality" $ do
            let sql = "SELECT true = 'hello' ^@ 'he'"
            L _ expr <- singleSelectExpr duckdbProfile sql
            case expr of
                ExprBinary OpEq _ (L sp (ExprBinary (OpCustom "^@") _ _)) ->
                    assertSlice sql sp "'hello' ^@ 'he'"
                other -> assertFailure (show other)
            _ <- singleSelectExpr duckdbProfile "SELECT 'hello'^@/* boundary */'he'"
            _ <- singleSelectExpr duckdbProfile "SELECT 'hello'^@-- boundary\n'he'"
            assertRejected duckdbProfile "SELECT 20^@-2"
            assertRejected duckdbProfile "SELECT 20^@>2"
            assertRejected duckdbProfile "SELECT 'hello' ^ @ 'he'"
            assertRejected sqliteProfile "SELECT 'hello' ^@ 'he'"
        , testCase "DuckDB fixed PIVOT keeps implicit group slots before IN labels" $ do
            let sql = "SELECT * FROM (SELECT 'a' AS k,1 AS v,4 AS z) s PIVOT(sum(v) FOR k IN ('a' AS x, 'b' AS y))"
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case locValue (tableRefSource ref) of
                TableSourceFixedPivot _ _ spec ->
                    assertEqual
                        "group then fixed keys"
                        (Just ["z", "x", "y"])
                        (fmap (map namePartRaw) (fixedPivotOutputs spec))
                other -> assertFailure (show other)
        , testCase "DuckDB standard UNPIVOT binds explicit input slots before outer aliases" $ do
            let source = "(VALUES (10,1,NULL),(20,2,3)) a(id,x,y) UNPIVOT INCLUDE NULLS (v FOR k IN (y AS why,x AS ex))"
                sql = "SELECT * FROM " <> source <> " u(i,label,num)"
            anonymous <-
                expectSingleFromRef
                    =<< parseSelect
                        duckdbProfile
                        "SELECT * FROM (VALUES (1,2),(3,4)) t(a,b) UNPIVOT (v FOR k IN (a AS aa, b AS bb))"
            assertEqual "no invented written alias" Nothing (tableRefAlias anonymous)
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case tableRefSource ref of
                L sp (TableSourceUnpivot _ _ spec) -> do
                    assertSlice sql sp source
                    assertBool "NULL members are included" (unpivotIncludeNulls spec)
                    assertEqual
                        "output is not the original source"
                        (Just ["i", "label", "num"])
                        (fmap (map namePartRaw) (unpivotOutputNames spec))
                    assertEqual
                        "written selection order"
                        ["y", "x"]
                        (map (namePartRaw . locValue . fst) (unpivotSelections spec))
                other -> assertFailure (show other)
            forM_
                [ "SELECT * FROM t UNPIVOT (v FOR k IN (x,y)) u"
                , "SELECT * FROM (VALUES (1,2,3)) a(id,x,y) UNPIVOT (v FOR k IN (x,y)) u(i)"
                , "SELECT * FROM (VALUES (1,2)) a(k,x) UNPIVOT (v FOR k IN (x)) u"
                , "SELECT * FROM (VALUES (1,2)) a(x,y) UNPIVOT (v FOR k IN (z)) u"
                ]
                ( \q -> do
                    bound <- expectSingleFromRef =<< parseSelect duckdbProfile q
                    case locValue (tableRefSource bound) of
                        TableSourceUnpivot _ _ spec -> assertEqual "unresolved names are never synthesized" Nothing (unpivotOutputNames spec)
                        other -> assertFailure (show other)
                )
            assertRejected sqliteProfile sql
        , testCase "DuckDB implicit MERGE defers unknown or uniquified outputs" $ do
            let merge src selector = "MERGE INTO t USING " <> src <> " ON true WHEN " <> selector <> " THEN UPDATE BY NAME"
            forM_ ["src", "(SELECT * FROM src) s"] $ \src ->
                parseSingle duckdbProfile (merge src "MATCHED")
                    >>= validateStatementInvariants (merge src "MATCHED")
            forM_ ["(SELECT 1 AS j, 2 AS J) s", "(SELECT 1 AS i, 2 AS j) s(j)"] $ \src ->
                case parseScript duckdbProfile (merge src "MATCHED") of
                    Left err -> assertEqual "unproven mapping, not invalid SQL" ParseUnsupported (parseErrorKind err)
                    Right parsed -> assertFailure (show parsed)
            forM_
                [ "MATCHED BY SOURCE"
                , "MATCHED BY TARGET"
                , "NOT MATCHED"
                , "NOT MATCHED BY SOURCE"
                , "NOT MATCHED BY TARGET"
                ]
                $ \selector ->
                    assertRejected duckdbProfile (merge "(SELECT 7 AS j) s" selector)
            assertRejected postgresqlProfile (merge "(SELECT 7 AS j) s" "MATCHED")
        , testCase "DuckDB implicit MERGE INSERT uses only a visible source" $ do
            let merge clause = "MERGE INTO t USING (SELECT 7 AS j) s ON true WHEN " <> clause <> " THEN INSERT BY NAME"
            forM_ ["MATCHED", "NOT MATCHED", "NOT MATCHED BY TARGET"] $ \clause -> do
                statement <- parseSingle duckdbProfile (merge clause)
                validateStatementInvariants (merge clause) statement
            forM_ ["MATCHED BY SOURCE", "MATCHED BY TARGET", "NOT MATCHED BY SOURCE"] $
                assertRejected duckdbProfile . merge
            assertRejected postgresqlProfile (merge "NOT MATCHED")
        , testCase "DuckDB MERGE USING keys have their own syntax and spans" $ do
            let prefix = "MERGE INTO t USING s AS src "
                suffix = " WHEN MATCHED THEN DELETE;"
                sql = prefix <> "USING (id,\"key\",'tag',)" <> suffix
            stmt <- parseSingle duckdbProfile sql
            validateStatementInvariants sql stmt
            case stmt of
                L _ (StatementMerge (L _ m)) -> case mergeMatch m of
                    MergeUsing keys -> do
                        assertEqual "three written keys" 3 (length keys)
                        mapM_ (uncurry (assertSlice sql)) (zip (map locSpan keys) ["id", "\"key\"", "'tag'"])
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
            forM_
                [ (postgresqlProfile, "USING (id)")
                , (duckdbProfile, "USING ()")
                , (duckdbProfile, "USING (t.id)")
                , (duckdbProfile, "USING id")
                , (duckdbProfile, "USING (id) ON t.id=src.id")
                ]
                $ \(profile, condition) -> case parseScript profile (prefix <> condition <> suffix) of
                    Left _ -> pure ()
                    Right parsed -> assertFailure (show parsed)
        , testCase "a nested query is still a query in all profiles" $
            forM_ (postgresqlProfile : duckdbProfile : queryOnly) $ \profile -> do
                let sql = "WITH p AS (WITH q AS (SELECT 3 AS a) SELECT a FROM q) SELECT a FROM p;"
                validateStatementInvariants sql =<< parseSingle profile sql
        , testCase "the statement dispatcher retains query forms other than SELECT"
            $ forM_
                [ (sqliteProfile, ["VALUES (3)"])
                , (duckdbProfile, ["FROM t", "TABLE t", "(SELECT 3)", "VALUES (3)"])
                , (postgresqlProfile, ["TABLE t", "(SELECT 3)", "VALUES (3)"])
                ]
            $ \(profile, bodies) ->
                forM_ bodies $ \body -> do
                    let sql = "WITH p AS (" <> body <> ") SELECT * FROM p;"
                    validateStatementInvariants sql =<< parseSingle profile sql
        , testCase "a CTE cannot contain a utility statement or SQLite REPLACE"
            $ forM_
                [ (postgresqlProfile, "CREATE TABLE t(a INT)")
                , (sqliteProfile, "WITH q AS (SELECT 1) REPLACE INTO t VALUES (1)")
                ]
            $ \(profile, body) -> case parseScript profile ("WITH p AS (" <> body <> ") SELECT 3;") of
                Left _ -> pure ()
                Right stmt -> assertFailure (show stmt)
        ]
    where
        queryOnly = [sqliteProfile, mysqlProfile, mariadbProfile, clickhouseProfile]

cteMaterializationTests :: TestTree
cteMaterializationTests =
    testGroup
        "CTE materialization hint dialect gates"
        ( [ testCase (show (dialectId profile) <> " plain CTE") $
                accepted profile "" Nothing
          | profile <-
                [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile, mysqlProfile, mariadbProfile]
          ]
            ++ [ testCase (show (dialectId profile) <> " " <> BSC.unpack hint) $
                    accepted profile hint (Just node)
               | profile <- [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile]
               , (hint, node) <- [("MATERIALIZED", Materialized), ("NOT MATERIALIZED", NotMaterialized)]
               , dialectId profile /= dialectId clickhouseProfile || node == Materialized
               ]
            ++ [ testCase (show (dialectId profile) <> " rejects " <> BSC.unpack hint) $
                    reject profile hint ParseUnsupported hint
               | (profile, hint) <-
                    (clickhouseProfile, "NOT MATERIALIZED")
                        : [ (profile, hint)
                          | profile <- [mysqlProfile, mariadbProfile]
                          , hint <- ["MATERIALIZED", "NOT MATERIALIZED"]
                          ]
               ]
            ++ [ testCase "NOT commits to the hint and locates the missing keyword" $
                    reject postgresqlProfile "NOT nope" ParseUnexpectedToken "nope"
               ]
        )
    where
        statement hint = "WITH c AS " <> hint <> " (SELECT 1 AS x) SELECT x FROM c;"
        accepted profile hint expected = do
            stmt <- parseSingle profile (statement hint)
            case locValue stmt of
                StatementQuery (L _ q) -> case queryWith q of
                    Just (L _ (WithClause False [L _ (WithCte cte)])) ->
                        assertEqual "CTE hint AST" expected (cteMaterialized cte)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        reject profile hint kind rejected = do
            let sql = statement hint
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) rejected
                Right parsed -> assertFailure ("expected a committed hint error, got " <> show parsed)

windowFrameGroupsTests :: TestTree
windowFrameGroupsTests =
    testGroup
        "GROUPS window frame dialect gate"
        ( [ testCase (show (dialectId profile) <> " preserves GROUPS and its frame bounds") $
                checkFrame profile "GROUPS" FrameGroups
          | profile <- [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile]
          ]
            ++ [ testCase (show (dialectId profile) <> " rejects GROUPS in inline and named windows") $ do
                    rejectGroups profile (sqlFor "GROUPS")
                    rejectGroups profile "SELECT sum(x) OVER w FROM t WINDOW w AS (ORDER BY x GROUPS 1 PRECEDING);"
                    checkFrame profile "ROWS" FrameRows
                    checkFrame profile "RANGE" FrameRange
                    named <-
                        singleSelectExpr profile "SELECT sum(x) OVER `groups` FROM t WINDOW `groups` AS (ORDER BY x);"
                    case locValue named of
                        ExprCall (L _ fn)
                            | Just (WindowRefName (L _ part)) <- functionOver fn ->
                                assertEqual "quoted name is not a frame keyword" "`groups`" (namePartRaw part)
                        other -> assertFailure ("expected a window name, got " <> show other)
               | profile <- [mysqlProfile, mariadbProfile]
               ]
        )
    where
        sqlFor unit = "SELECT sum(x) OVER (ORDER BY x " <> unit <> " BETWEEN 1 PRECEDING AND CURRENT ROW) FROM t;"
        checkFrame profile unit expected = do
            e <- singleSelectExpr profile (sqlFor unit)
            case locValue e of
                ExprCall (L _ fn)
                    | Just (WindowRefSpec spec) <- functionOver fn
                    , Just (WindowFrame actual (BoundPreceding preceding) (Just BoundCurrentRow) Nothing) <-
                        windowFrame spec -> do
                        assertEqual "frame unit" expected actual
                        assertNumberLiteral "1" preceding
                other -> assertFailure ("expected the window frame and both bounds, got " <> show other)
        rejectGroups profile sql =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" ParseUnsupported (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) "GROUPS"
                Right parsed -> assertFailure ("accepted unsupported GROUPS frame: " <> show parsed)

windowFrameExclusionTests :: TestTree
windowFrameExclusionTests =
    testGroup
        "window frame EXCLUDE AST and dialect gates"
        ( [ testCase (show (dialectId profile) <> " preserves all four explicit exclusions") $ do
                forM_ choices \(clause, expected) -> do
                    let sql = inline (" EXCLUDE " <> clause)
                    frame <- inlineFrame profile sql
                    assertEqual "frame unit" FrameRows (windowFrameUnit frame)
                    assertEqual "start bound" BoundUnboundedPreceding (windowFrameStart frame)
                    assertEqual "end bound" (Just BoundCurrentRow) (windowFrameEnd frame)
                    checkExclusion sql frame expected ("EXCLUDE " <> clause)
                plain <- inlineFrame profile (inline "")
                assertEqual "omission remains distinct from NO OTHERS" Nothing (windowFrameExclusion plain)
          | profile <- [postgresqlProfile, sqliteProfile, duckdbProfile]
          ]
            ++ [ testCase (show (dialectId profile) <> " rejects frame EXCLUDE itself") $
                    reject profile (inline " EXCLUDE NO OTHERS") ParseUnsupported "EXCLUDE"
               | profile <- [mysqlProfile, mariadbProfile, clickhouseProfile]
               ]
            ++ [ testCase "named window preserves a single-bound exclusion and its span" $ do
                    let sql = "SELECT sum(x) OVER w FROM t WINDOW w AS (ORDER BY x ROWS UNBOUNDED PRECEDING EXCLUDE TIES);"
                    core <- parseSelect postgresqlProfile sql
                    case selectWindows core of
                        [L _ def] -> do
                            frame <- expectJust "named frame" (windowFrame (windowDefSpec def))
                            assertEqual "single-bound frame" Nothing (windowFrameEnd frame)
                            checkExclusion sql frame ExcludeTies "EXCLUDE TIES"
                        other -> assertFailure ("expected one window definition, got " <> show other)
               , testCase "invalid EXCLUDE clause reports the first bad token" $ do
                    reject postgresqlProfile (inline " EXCLUDE CURRENT bogus") ParseUnexpectedToken "bogus"
                    reject sqliteProfile (inline " EXCLUDE NO bogus") ParseUnexpectedToken "bogus"
                    reject duckdbProfile (inline " EXCLUDE bogus") ParseUnexpectedToken "bogus"
               , testCase "EXCLUDE cannot appear without a frame" $
                    reject
                        sqliteProfile
                        "SELECT sum(x) OVER (ORDER BY x EXCLUDE NO OTHERS) FROM t;"
                        ParseUnexpectedToken
                        "EXCLUDE"
               ]
        )
    where
        choices =
            [ ("CURRENT ROW", ExcludeCurrentRow)
            , ("GROUP", ExcludeGroup)
            , ("TIES", ExcludeTies)
            , ("NO OTHERS", ExcludeNoOthers)
            ]
        inline tailSql =
            "SELECT sum(x) OVER (ORDER BY x ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW"
                <> tailSql
                <> ") FROM t;"
        inlineFrame profile sql = do
            e <- singleSelectExpr profile sql
            case locValue e of
                ExprCall (L _ fn)
                    | Just (WindowRefSpec spec) <- functionOver fn ->
                        expectJust "inline frame" (windowFrame spec)
                other -> assertFailure ("expected an inline window, got " <> show other)
        checkExclusion sql frame expected raw = do
            L sp actual <- expectJust "explicit frame exclusion" (windowFrameExclusion frame)
            assertEqual "AST exclusion rule" expected actual
            assertSlice sql sp raw
        reject profile sql kind raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpectedly accepted frame: " <> show parsed)

zeroColumnSelectTests :: TestTree
zeroColumnSelectTests =
    testGroup
        "PostgreSQL zero-column SELECT"
        ( [ testCase "empty AST target list at EOF or a legal next clause" $ do
                let cases =
                        [ ("SELECT", SelectDefault)
                        , ("SELECT ALL", SelectAll)
                        , ("SELECT FROM (VALUES (1)) AS v(x);", SelectDefault)
                        , ("SELECT ALL FROM (VALUES (1)) AS v(x);", SelectAll)
                        , ("SELECT WHERE false;", SelectDefault)
                        , ("SELECT INTO empty_columns;", SelectDefault)
                        , ("SELECT OFFSET 1;", SelectDefault)
                        ]
                forM_ cases \(sql, quantifier) -> do
                    core <- parseSelect postgresqlProfile sql
                    assertEqual "quantifier" quantifier (selectQuantifier core)
                    assertEqual "zero columns" [] (selectItems core)
          , testCase "parenthesized and set-operation forms retain empty projections" $ do
                paren <- rootBody "(SELECT)"
                case paren of
                    QueryBodyParen (L _ q) -> checkEmpty (queryBody q)
                    other -> assertFailure ("expected a parenthesized query: " <> show other)
                combined <- rootBody "SELECT UNION ALL SELECT"
                case combined of
                    QueryBodySet SetUnion SetAll lhs rhs -> checkEmpty lhs >> checkEmpty rhs
                    other -> assertFailure ("expected UNION ALL: " <> show other)
          , testCase "an enclosing CTAS or INSERT consumes its own trailing clause" $ do
                table <-
                    expectCreateTable =<< parseSingle postgresqlProfile "CREATE TABLE t AS SELECT WITH NO DATA;"
                assertEqual "CTAS still consumes WITH NO DATA" (Just False) (createTableWithData table)
                L _ q <- expectJust "CTAS query" (createTableAs table)
                checkEmpty (queryBody q)
                let sql = "INSERT INTO t SELECT ON CONFLICT DO NOTHING RETURNING 1;"
                parseSingle postgresqlProfile sql >>= \case
                    L _ (StatementInsert (L _ ins))
                        | InsertQuery (L _ query) <- insertSource ins -> do
                            checkEmpty (queryBody query)
                            assertEqual "ON CONFLICT remains attached to INSERT" 1 (length (insertOnConflict ins))
                            assertEqual "RETURNING remains attached to INSERT" 1 (length (insertReturning ins))
                    other -> assertFailure ("expected an INSERT with a zero-column source: " <> show other)
                reject postgresqlProfile "SELECT WITH NO DATA" "WITH"
          , testCase "DISTINCT cannot use an empty target list" $ do
                reject postgresqlProfile "SELECT DISTINCT FROM t" "FROM"
                reject postgresqlProfile "SELECT DISTINCT ON (x) FROM t" "FROM"
          , testCase "commas are not recovered as omitted targets" $ do
                reject postgresqlProfile "SELECT , FROM t" ","
                reject postgresqlProfile "SELECT 1, FROM t" "FROM"
          , testCase "a quoted clause word parses as a projection expression" $ do
                expr <- singleSelectExpr postgresqlProfile "SELECT \"from\" FROM t;"
                assertColumn "\"from\"" expr
          ]
            ++ [ testCase (show (dialectId profile) <> " still requires a projection") $
                    reject profile "SELECT FROM t" "FROM"
               | profile <- [mysqlProfile, mariadbProfile, sqliteProfile, duckdbProfile, clickhouseProfile]
               ]
        )
    where
        rootBody sql =
            parseSingle postgresqlProfile sql >>= \case
                L _ (StatementQuery (L _ q)) -> pure (locValue (queryBody q))
                other -> assertFailure ("expected a query: " <> show other)
        checkEmpty (L _ (QueryBodySelect core)) = assertEqual "zero columns" [] (selectItems core)
        checkEmpty other = assertFailure ("expected a SELECT: " <> show other)
        reject profile sql raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpectedly accepted projection: " <> show parsed)

groupByQuantifierTests :: TestTree
groupByQuantifierTests =
    testGroup
        "GROUP BY quantifiers and projection grouping"
        [ testCase "PostgreSQL keeps the quantifier span and both duplicate grouping sets" $ do
            forM_ [("ALL", GroupByKeepDuplicates), ("DISTINCT", GroupByDropDuplicates)] \(raw, expected) -> do
                let sql = "SELECT x FROM t GROUP BY " <> raw <> " GROUPING SETS ((x),(x));"
                core <- parseSelect postgresqlProfile sql
                case selectGrouping core of
                    Just
                        ( L
                                _
                                GroupByClause {groupByKeys = GroupByExpressions (Just (L sp q)) [L _ (GroupByGroupingSets sets)]}
                            ) -> do
                            assertEqual "grouping-sets quantifier" expected q
                            assertSlice sql sp raw
                            assertEqual "parser does not deduplicate grouping sets" 2 (length sets)
                    other -> assertFailure ("unexpected grouping clause: " <> show other)
            plain <- parseSelect postgresqlProfile "SELECT x FROM t GROUP BY x;"
            case selectGrouping plain of
                Just (L _ GroupByClause {groupByKeys = GroupByExpressions Nothing [_]}) -> pure ()
                other -> assertFailure ("expected no written quantifier: " <> show other)
        , testCase "a PostgreSQL quantifier requires an explicit grouping item" $ do
            invalid "SELECT x FROM t GROUP BY ALL;" ParseUnexpectedEnd
            let sql = "SELECT x FROM t GROUP BY DISTINCT ORDER BY x;"
            case parseScript postgresqlProfile sql of
                Left err -> do
                    assertEqual "no implicit grouping or fallback" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) "ORDER"
                Right parsed -> assertFailure ("unexpectedly accepted GROUP BY DISTINCT: " <> show parsed)
        , testCase "DuckDB and ClickHouse keep shorthand separate from an ALL column" $ do
            forM_ [duckdbProfile, clickhouseProfile] \profile -> do
                let sql = "SELECT x FROM t GROUP BY ALL;"
                core <- parseSelect profile sql
                case selectGrouping core of
                    Just (L sp GroupByClause {groupByKeys = GroupByAllProjection}) -> assertSlice sql sp "ALL"
                    other -> assertFailure ("expected projection grouping: " <> show other)
                assertEqual "no phantom ALL column" [] (selectGroupBy core)
                forM_ ["\"all\"", "t.\"all\""] \spelling -> do
                    quoted <- parseSelect profile ("SELECT x FROM t GROUP BY " <> spelling <> ";")
                    case selectGrouping quoted of
                        Just
                            (L _ GroupByClause {groupByKeys = GroupByExpressions Nothing [L _ (GroupByExpr (L _ ExprColumn {}))]}) -> pure ()
                        other -> assertFailure ("expected the explicit column: " <> show other)
                case parseScript profile "SELECT x FROM t GROUP BY ALL x;" of
                    Left _ -> pure ()
                    Right result -> assertFailure ("projection shorthand swallowed an item: " <> show result)
        ]
    where
        invalid sql kind =
            case parseScript postgresqlProfile sql of
                Left err -> assertEqual "error kind" kind (parseErrorKind err)
                Right parsed -> assertFailure ("unexpected implicit grouping: " <> show parsed)

insertDefaultValuesTests :: TestTree
insertDefaultValuesTests =
    testGroup
        "INSERT DEFAULT VALUES and empty rows by dialect"
        ( [ testCase (show (dialectId profile) <> " keeps DEFAULT VALUES as a distinct source") $ do
                stmt <- insert profile "INSERT INTO t DEFAULT VALUES;"
                assertEqual "default source" InsertDefaultValues (insertSource stmt)
                reject profile "INSERT INTO t DEFAULT bogus;" ParseUnexpectedToken "bogus"
                reject profile "INSERT INTO t VALUES ();" ParseUnexpectedToken ")"
          | profile <- [postgresqlProfile, sqliteProfile, duckdbProfile]
          ]
            ++ [ testCase (show (dialectId profile) <> " rejects DEFAULT VALUES at DEFAULT") $
                    reject profile "INSERT INTO t DEFAULT VALUES;" ParseUnsupported "DEFAULT"
               | profile <- [mysqlProfile, mariadbProfile, clickhouseProfile]
               ]
            ++ [ testCase (show (dialectId profile) <> " retains one empty VALUES row per pair of parentheses") $ do
                    forM_ ["INSERT INTO t () VALUES ();", "INSERT INTO t VALUES ();", "REPLACE INTO t () VALUES ();"] \sql -> do
                        stmt <- insert profile sql
                        assertEqual "empty target list" [] (insertColumns stmt)
                        checkRows "one row with no explicit values" [[]] stmt
                    stmt <- insert profile "INSERT INTO t () VALUES (), ();"
                    checkRows "two distinct empty rows" [[], []] stmt
                    ordinary <- insert profile "INSERT INTO t(v) VALUES (DEFAULT);"
                    case insertSource ordinary of
                        InsertValues _ [[L _ ExprDefault]] -> pure ()
                        other -> assertFailure ("DEFAULT expression changed: " <> show other)
               | profile <- [mysqlProfile, mariadbProfile]
               ]
            ++ [ testCase "MySQL ROW() remains a separate accepted VALUES spelling" $ do
                    stmt <- insert mysqlProfile "INSERT INTO t VALUES ROW();"
                    checkRows "empty ROW values" [[]] stmt
               ]
        )
    where
        checkRows label expected stmt = case insertSource stmt of
            InsertValues (L _ InsertValuesPlural) actual -> assertEqual label expected actual
            other -> assertFailure ("expected VALUES rows: " <> show other)
        insert profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementInsert (L _ ins)) -> pure ins
                other -> assertFailure ("expected insert AST: " <> show other)
        reject profile sql kind raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpectedly accepted insert: " <> show parsed)

mysqlInsertSourceTests :: TestTree
mysqlInsertSourceTests =
    testGroup
        "MySQL-family INSERT SET and singular VALUE"
        ( [ testCase (show (dialectId profile) <> " preserves source order, targets and spelling") $ do
                forM_ ["INSERT", "REPLACE"] \verb -> do
                    let setSql = verb <> " INTO t SET a=1, b=a+2;"
                    parseInsertSource profile setSql >>= \case
                        InsertSet [L firstSp first, L secondSp second] -> do
                            assertSlice setSql firstSp "a=1"
                            assertSlice setSql secondSp "b=a+2"
                            case (assignmentTargetNames first, assignmentTargetNames second, locValue (assignValue second)) of
                                ([L _ (Name [L _ a])], [L _ (Name [L _ b])], ExprBinary OpAdd left _) -> do
                                    assertEqual "first assignment" "a" (namePartRaw a)
                                    assertEqual "second assignment" "b" (namePartRaw b)
                                    assertColumn "a" left
                                other -> assertFailure (show other)
                        other -> assertFailure ("expected ordered SET assignments, got " <> show other)
                    let valueSql = verb <> " INTO t(a,b) VALUE (1,DEFAULT),(2,3);"
                    parseInsertSource profile valueSql >>= \case
                        InsertValues (L sp InsertValueSingular) [_, _] -> assertSlice valueSql sp "VALUE"
                        other -> assertFailure ("expected the written VALUE and two rows, got " <> show other)
                reject profile "INSERT INTO t(a) SET a=1;" ParseUnexpectedToken "SET"
                reject profile "INSERT INTO t() SET a=1;" ParseUnexpectedToken "SET"
          | profile <- [mysqlProfile, mariadbProfile]
          ]
            ++ [ testCase (show (dialectId profile) <> " does not accept these MySQL-family sources") $ do
                    reject profile "INSERT INTO t SET a=1;" ParseUnsupported "SET"
                    reject profile "INSERT INTO t(a) VALUE (1);" ParseUnsupported "VALUE"
               | profile <- [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile]
               ]
            ++ [ testCase "MySQL singular VALUE does not introduce the ROW constructor form" $
                    reject mysqlProfile "INSERT INTO t VALUE ROW(1,2);" ParseUnexpectedToken "ROW"
               , testCase "MySQL SET can name its proposed row for ON DUPLICATE KEY UPDATE" $ do
                    let sql = "INSERT INTO t SET a=1,b=6 AS incoming ON DUPLICATE KEY UPDATE b=incoming.b;"
                    parseSingle mysqlProfile sql >>= \case
                        L _ (StatementInsert (L _ ins))
                            | Just (L _ (Alias (L _ alias) [] Nothing)) <- insertValuesAlias ins
                            , Just [_] <- insertOnDuplicate ins ->
                                assertEqual "row alias" "incoming" (namePartRaw alias)
                        other -> assertFailure ("expected SET row alias and duplicate action, got " <> show other)
               ]
        )
    where
        parseInsertSource profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementInsert (L _ ins)) -> pure (insertSource ins)
                other -> assertFailure (show other)
        reject profile sql kind raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpectedly accepted INSERT: " <> show parsed)

mysqlUpdateTailTests :: TestTree
mysqlUpdateTailTests =
    testGroup
        "MySQL-family UPDATE tail syntax"
        [ testCase "MySQL rejects ORDER and LIMIT on actual multi-table targets" $
            forM_ cases \(sql, token) ->
                case parseScript mysqlProfile sql of
                    Left err -> do
                        assertEqual "error kind" ParseUnsupported (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) token
                    Right parsed -> assertFailure ("unexpected multi-table tail: " <> show parsed)
        , testCase "MySQL single-table UPDATE keeps ORDER and LIMIT, even with a RHS subquery" $
            forM_
                [ "UPDATE t AS x SET x.v=9 ORDER BY x.id DESC LIMIT 1;"
                , "UPDATE (t) SET v=9 ORDER BY id DESC LIMIT 1;"
                , "UPDATE t SET v=(SELECT MIN(id) FROM u) ORDER BY id DESC LIMIT 1;"
                ]
                (expectTail mysqlProfile)
        , testCase "MySQL multi-table UPDATE still accepts targets with no ORDER or LIMIT" $ do
            u <- update mysqlProfile "UPDATE t JOIN u ON t.id=u.id SET t.v=9;"
            assertEqual "ORDER absent" [] (updateOrderBy u)
            assertEqual "LIMIT absent" Nothing (updateLimit u)
        , testCase "MariaDB current profile still accepts a joined UPDATE with ORDER and LIMIT" $
            expectTail mariadbProfile "UPDATE t JOIN u ON t.id=u.id SET t.v=9 ORDER BY t.id LIMIT 1;"
        , testCase "MariaDB 13.1 single-table UPDATE RETURNING preserves the output AST"
            $ forM_
                [ "UPDATE t SET v=v+1 WHERE id=1 RETURNING id;"
                , "UPDATE t AS x SET x.v=x.v+1 ORDER BY x.id LIMIT 1 RETURNING x.v;"
                , "UPDATE (t) SET v=v+1 RETURNING *;"
                , "UPDATE t SET v=v+1 RETURNING OLD_VALUE(v);"
                , "UPDATE t SET v=v+1 RETURNING (SELECT MAX(v) FROM u);"
                ]
            $ \sql -> do
                u <- update mariadbProfile sql
                assertEqual "RETURNING item" 1 (length (updateReturning u))
        , testCase "MariaDB rejects multi-table UPDATE RETURNING and MySQL rejects any UPDATE RETURNING"
            $ forM_
                [ (mariadbProfile, "UPDATE t JOIN u USING(id) SET t.v=1 RETURNING t.id;")
                , (mariadbProfile, "UPDATE t,u SET t.v=1 WHERE t.id=u.id RETURNING t.id;")
                , (mysqlProfile, "UPDATE t SET v=1 RETURNING id;")
                ]
            $ \(profile, sql) ->
                case parseScript profile sql of
                    Left err -> assertEqual "unsupported returning" ParseUnsupported (parseErrorKind err)
                    Right parsed -> assertFailure ("unexpected UPDATE RETURNING: " <> show parsed)
        ]
    where
        cases =
            [ ("UPDATE t JOIN u ON t.id=u.id SET t.v=9 ORDER BY t.id;", "ORDER")
            , ("UPDATE t JOIN u ON t.id=u.id SET t.v=9 LIMIT 1;", "LIMIT")
            , ("UPDATE t,u SET t.v=9 WHERE t.id=u.id LIMIT 1;", "LIMIT")
            , ("UPDATE (t JOIN u ON t.id=u.id) SET t.v=9 ORDER BY t.id;", "ORDER")
            , ("UPDATE (t,u) SET t.v=9 WHERE t.id=u.id LIMIT 1;", "LIMIT")
            , ("UPDATE t JOIN (SELECT 1 AS id) AS u ON t.id=u.id SET t.v=9 ORDER BY t.id;", "ORDER")
            ]
        update profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementUpdate (L _ st)) -> pure st
                other -> assertFailure ("expected UPDATE AST: " <> show other)
        expectTail profile sql = do
            u <- update profile sql
            assertEqual "one ORDER item" 1 (length (updateOrderBy u))
            assertBool "LIMIT preserved" (isJust (updateLimit u))

postgresAssignmentTargetTests :: TestTree
postgresAssignmentTargetTests =
    testGroup
        "PostgreSQL assignment targets"
        [ testCase "a tuple retains each column root, field and slice span" $ do
            let sql = "UPDATE t AS u SET (t.a[lo:hi], \"b\"[:]) = ROW(ARRAY[2], ARRAY[3]);"
            parseSingle postgresqlProfile sql >>= \case
                L _ (StatementUpdate (L _ upd)) -> case updateAssignments upd of
                    [L _ a] -> case assignTarget a of
                        L sp (AssignRow [L _ (AssignPath root (field :| [slice])), L _ (AssignPath second (full :| []))]) -> do
                            assertSlice sql sp "(t.a[lo:hi], \"b\"[:])"
                            assertEqual "the first part is a column, not the update relation" "t" (namePartRaw (locValue root))
                            assertSlice sql (locSpan field) ".a"
                            assertSlice sql (locSpan slice) "[lo:hi]"
                            assertSlice sql (locSpan second) "\"b\""
                            assertSlice sql (locSpan full) "[:]"
                            case (locValue field, locValue slice, locValue full) of
                                (AssignField (L _ f), AssignSlice (Just lo) (Just hi), AssignSlice Nothing Nothing) -> do
                                    assertEqual "field name" "a" (namePartRaw f)
                                    assertColumn "lo" lo
                                    assertColumn "hi" hi
                                other -> assertFailure (show other)
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "a scalar target preserves endpoint omission and nonnumeric subscripts" $ do
            let sql = "UPDATE t SET a[1]=7, a[2:]=ARRAY[4], b[:3]=ARRAY[1], j['k']='2';"
            assignments <-
                parseSingle postgresqlProfile sql >>= \case
                    L _ (StatementUpdate (L _ upd)) -> pure (updateAssignments upd)
                    other -> assertFailure (show other)
            let paths =
                    [ (locSpan part, locValue part)
                    | L _ asgn <- assignments
                    , AssignColumn (L _ (AssignPath _ (part :| []))) <- [locValue (assignTarget asgn)]
                    ]
            case paths of
                [ (index, AssignSubscript e)
                    , (lo, AssignSlice (Just l) Nothing)
                    , (hi, AssignSlice Nothing (Just h))
                    , (key, AssignSubscript _)
                    ] -> do
                        assertSlice sql index "[1]"
                        assertSlice sql lo "[2:]"
                        assertSlice sql hi "[:3]"
                        assertSlice sql key "['k']"
                        assertNumberLiteral "1" e
                        assertNumberLiteral "2" l
                        assertNumberLiteral "3" h
                other -> assertFailure (show other)
        , testCase "unusable path syntax reports the offending token" $
            forM_ [("a[]", "]"), ("p.*", "*"), ("(p).x", "."), ("SELECT.x", "SELECT"), ("INNER.x", "INNER")] $ \(target, bad) -> do
                let sql = "UPDATE t SET " <> target <> " = 1;"
                case parseScript postgresqlProfile sql of
                    Left err -> do
                        assertEqual "syntax error" ParseUnexpectedToken (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) bad
                    Right actual -> assertFailure ("unexpected assignment target: " <> show actual)
        , testCase "keyword fields and quoted target roots remain valid" $ do
            let sql = "UPDATE t SET \"select\".x=1, p.select=2, integer.x=3;"
            parseSingle postgresqlProfile sql >>= \case
                L _ (StatementUpdate (L _ upd)) ->
                    assertEqual
                        "root and field spans"
                        [("\"select\"", ".x"), ("p", ".select"), ("integer", ".x")]
                        [ (BSC.take (spanEndByte - spanStartByte) (BSC.drop spanStartByte sql), labelRaw)
                        | L _ assignment <- updateAssignments upd
                        , AssignColumn
                            (L _ (AssignPath (L (ByteSpan spanStartByte spanEndByte) _) (L _ (AssignField (L _ part)) :| []))) <-
                            [locValue (assignTarget assignment)]
                        , let labelRaw = "." <> namePartRaw part
                        ]
                other -> assertFailure (show other)
        , testCase "MySQL keeps a qualified target, not a PostgreSQL path" $
            parseSingle mysqlProfile "UPDATE t AS p SET p.a=1;" >>= \case
                L _ (StatementUpdate (L _ upd)) -> case updateAssignments upd of
                    [L _ a] -> case locValue (assignTarget a) of
                        AssignColumn (L _ (AssignName (L _ (Name parts)))) ->
                            assertEqual "qualifier and column" ["p", "a"] (map (namePartRaw . locValue) parts)
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        ]

mysqlFamilyTransactionCompletionTests :: TestTree
mysqlFamilyTransactionCompletionTests =
    testGroup
        "MySQL-family transaction completion"
        [ testCase "CHAIN and RELEASE are independent located modifiers" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ [("COMMIT", TransactionCommit), ("ROLLBACK", TransactionRollback)] $ \(verb, command) ->
                    forM_
                        [ ("", Nothing, Nothing)
                        , (" WORK AND NO CHAIN NO RELEASE", Just (False, "AND NO CHAIN"), Just (False, "NO RELEASE"))
                        , (" AND CHAIN NO RELEASE", Just (True, "AND CHAIN"), Just (False, "NO RELEASE"))
                        , (" WORK AND NO CHAIN RELEASE", Just (False, "AND NO CHAIN"), Just (True, "RELEASE"))
                        , (" NO RELEASE", Nothing, Just (False, "NO RELEASE"))
                        , (" RELEASE", Nothing, Just (True, "RELEASE"))
                        ]
                        $ \(suffix, chain, release) -> do
                            let sql = verb <> suffix <> ";"
                            parseSingle profile sql >>= \case
                                L _ (StatementTransaction (L _ txn)) -> do
                                    assertEqual "command" command (transactionCommand txn)
                                    let completion = transactionCompletion txn
                                    checkModifier sql chain (transactionChain completion)
                                    checkModifier sql release (transactionRelease completion)
                                other -> assertFailure (show other)
        , testCase "invalid order, repeated modifiers and two positive modifiers are rejected" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["COMMIT", "ROLLBACK"] $ \verb ->
                    forM_
                        [ (" AND CHAIN RELEASE;", "RELEASE")
                        , (" NO RELEASE AND NO CHAIN;", "AND")
                        , (" AND NO CHAIN AND CHAIN;", "AND")
                        , (" NO RELEASE NO RELEASE;", "NO")
                        , (" NO CHAIN;", "CHAIN")
                        ]
                        $ \(tailSql, token) -> reject profile (verb <> tailSql) token
        , testCase "savepoint and other dialects retain their separate productions" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                parseSingle profile "ROLLBACK WORK TO SAVEPOINT p;" >>= \case
                    L _ (StatementTransaction (L _ txn)) -> do
                        assertEqual "rollback to savepoint" TransactionRollbackTo (transactionCommand txn)
                        assertEqual
                            "no completion modifiers"
                            (TransactionCompletion Nothing Nothing)
                            (transactionCompletion txn)
                    other -> assertFailure (show other)
                reject profile "ROLLBACK TO SAVEPOINT p NO RELEASE;" "NO"
            parseSingle postgresqlProfile "COMMIT AND NO CHAIN;" >>= \case
                L _ (StatementTransaction (L _ txn)) ->
                    checkModifier
                        "COMMIT AND NO CHAIN;"
                        (Just (False, "AND NO CHAIN"))
                        (transactionChain (transactionCompletion txn))
                other -> assertFailure (show other)
            forM_ [postgresqlProfile, sqliteProfile, duckdbProfile] $ \profile ->
                reject profile "COMMIT NO RELEASE;" "NO"
        ]
    where
        checkModifier _ Nothing Nothing = pure ()
        checkModifier sql (Just (enabled, raw)) (Just (L sp actual)) = do
            assertEqual "explicit polarity" enabled actual
            assertSlice sql sp raw
        checkModifier _ expected actual = assertFailure (show (expected, actual))
        reject profile sql token = case parseScript profile sql of
            Left err -> do
                assertEqual "syntax error" ParseUnexpectedToken (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right actual -> assertFailure (show actual)

mysqlFamilyWithPlacementTests :: TestTree
mysqlFamilyWithPlacementTests =
    testGroup
        "MySQL-family DML WITH placement"
        [ testCase "INSERT and REPLACE reject statement-leading WITH at their verb" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["iNsErT", "rEpLaCe"] $ \verb ->
                    rejectLeading profile verb " INTO t SELECT id FROM c;"
        , testCase "UPDATE and DELETE accept statement-leading WITH in both profiles" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                let updateSql = prefix <> "uPdAtE t SET id=(SELECT id FROM c);"
                    deleteSql = prefix <> "dElEtE FROM t WHERE id IN (SELECT id FROM c);"
                parseSingle profile updateSql >>= \case
                    L _ (StatementUpdate (L _ upd)) -> checkWith updateSql (updateWith upd)
                    other -> assertFailure (show other)
                parseSingle profile deleteSql >>= \case
                    L _ (StatementDelete (L _ del)) -> checkWith deleteSql (deleteWith del)
                    other -> assertFailure (show other)
        , testCase "WITH after the target belongs to the INSERT or REPLACE source query" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ [("INSERT", False), ("REPLACE", True)] $ \(verb, replace) -> do
                    let selectSql = prefix <> "SELECT id FROM c"
                    forM_
                        [ (verb <> " INTO t(id) " <> selectSql <> ";", False, 1)
                        , (verb <> " INTO t(id) (" <> selectSql <> ");", True, 1)
                        , (verb <> " INTO t (" <> selectSql <> ");", True, 0)
                        ]
                        $ \(sql, parenthesized, columns) ->
                            parseSingle profile sql >>= \case
                                L _ (StatementInsert (L _ stmt)) -> do
                                    assertEqual "not a statement CTE" Nothing (insertWith stmt)
                                    assertEqual "statement verb" replace (insertReplace stmt)
                                    assertEqual "explicit target columns" columns (length (insertColumns stmt))
                                    case (parenthesized, insertSource stmt) of
                                        (False, InsertQuery (L _ q)) -> checkWith sql (queryWith q)
                                        (True, InsertQuery (L _ q)) -> do
                                            assertEqual "not an outer query CTE" Nothing (queryWith q)
                                            case locValue (queryBody q) of
                                                QueryBodyParen (L _ inner) -> checkWith sql (queryWith inner)
                                                other -> assertFailure (show other)
                                        other -> assertFailure (show other)
                                other -> assertFailure (show other)
        , testCase "ordinary WITH SELECT remains available in both profiles" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                let sql = prefix <> "SELECT id FROM c;"
                parseSingle profile sql >>= \case
                    L _ (StatementQuery (L _ q)) -> checkWith sql (queryWith q)
                    other -> assertFailure (show other)
        , testCase "the source query cannot dispatch to a DML statement" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                let sql = "INSERT INTO t " <> prefix <> "UPDATE t SET id=4;"
                case parseScript profile sql of
                    Left err -> do
                        assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) "UPDATE"
                    Right actual -> assertFailure ("unexpected DML in the source query: " <> show actual)
        , testCase "other profiles keep leading WITH before INSERT and SQLite REPLACE"
            $ forM_
                [(postgresqlProfile, "INSERT"), (sqliteProfile, "REPLACE"), (duckdbProfile, "INSERT")]
            $ \(profile, verb) -> do
                let sql = prefix <> verb <> " INTO t SELECT id FROM c;"
                parseSingle profile sql >>= \case
                    L _ (StatementInsert (L _ stmt)) -> checkWith sql (insertWith stmt)
                    other -> assertFailure (show other)
        ]
    where
        withSql = "WiTh c AS (SELECT 1 AS id)"
        prefix = withSql <> " /* between CTE and statement */ "
        checkWith sql cte = do
            L sp clause <- expectJust "missing WITH" cte
            assertSlice sql sp withSql
            assertEqual "one named CTE" 1 (length (withCtes clause))
        rejectLeading profile verb tailSql = do
            let sql = prefix <> verb <> tailSql
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" ParseUnsupported (parseErrorKind err)
                    assertEqual
                        "statement head span"
                        (ByteSpan (BS.length prefix) (BS.length prefix + BS.length verb))
                        (parseErrorSpan err)
                    assertSlice sql (parseErrorSpan err) verb
                Right actual -> assertFailure ("unexpected leading WITH: " <> show actual)

mysqlFamilyDmlLimitTests :: TestTree
mysqlFamilyDmlLimitTests =
    testGroup
        "MySQL-family DML LIMIT counts"
        [ testCase "UPDATE and DELETE reject both offset spellings at the delimiter" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["UPDATE t SET v=1", "DELETE FROM t"] $ \prefix ->
                    forM_ [("1 /* comment */, 2", ","), ("? oFfSeT 1", "oFfSeT")] $ \(tailSql, token) ->
                        reject profile (prefix <> " LIMIT " <> tailSql <> ";") ParseUnexpectedToken token
        , testCase "one unsigned count or positional parameter keeps its AST and span" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["UPDATE t SET v=1", "DELETE FROM t"] $ \prefix ->
                    forM_ ["0", "18446744073709551615", "?"] $ \operand -> do
                        let sql = prefix <> " WHERE id>0 ORDER BY id DESC LIMIT " <> operand <> ";"
                        checkCount profile sql operand >>= \actual ->
                            assertEqual
                                "count expression"
                                (if operand == "?" then ExprParam ParamPositional "?" else ExprLiteral (Literal LitNumber operand))
                                actual
        , testCase "a count is not a general SQL expression" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_
                    [ ("-1", "-")
                    , ("+1", "+")
                    , ("0x10", "0x10")
                    , ("1.5", "1.5")
                    , ("1e2", "1e2")
                    , ("18446744073709551616", "18446744073709551616")
                    , ("(1)", "(")
                    , ("CAST(1 AS UNSIGNED)", "(")
                    , ("1 + 2", "+")
                    , ("?1", "1")
                    , ("@n", "@n")
                    , ("NULL", "NULL")
                    ]
                    $ \(operand, token) ->
                        reject profile ("DELETE FROM t LIMIT " <> operand <> ";") ParseUnexpectedToken token
        , testCase "routine variable spellings retain names, with row fields only in MariaDB" $ do
            forM_
                [ (mysqlProfile, "offset", 1)
                , (mysqlProfile, "returning", 1)
                , (mysqlProfile, "cast", 1)
                , (mysqlProfile, "`desc`", 1)
                , (mariadbProfile, "`returning`", 1)
                , (mariadbProfile, "cast", 1)
                , (mariadbProfile, "bounds.n", 2)
                ]
                $ \(profile, operand, nParts) -> do
                    let sql = "UPDATE t SET v=1 LIMIT " <> operand <> ";"
                    checkCount profile sql operand >>= \case
                        ExprColumn (L _ (Name parts)) -> assertEqual "name parts" nParts (length parts)
                        other -> assertFailure (show other)
            reject mysqlProfile "DELETE FROM t LIMIT bounds.n;" ParseUnexpectedToken "."
        , testCase "bare clause keywords are not mistaken for a count" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["SELECT", "ASC", "DESC"] $ \token ->
                    reject profile ("DELETE FROM t LIMIT " <> token <> ";") ParseUnexpectedToken token
            reject mariadbProfile "DELETE FROM t LIMIT RETURNING id;" ParseUnexpectedToken "RETURNING"
            reject mariadbProfile "DELETE FROM t LIMIT OFFSET;" ParseUnexpectedToken "OFFSET"
        , testCase "MariaDB keeps joined UPDATE and single DELETE RETURNING, not multi-table DELETE LIMIT" $ do
            let sql = "DELETE FROM t ORDER BY id LIMIT ? RETURNING id;"
            parseSingle mariadbProfile sql >>= \case
                L _ (StatementDelete (L _ d)) -> assertEqual "RETURNING survives the count" 1 (length (deleteReturning d))
                other -> assertFailure (show other)
            _ <- checkCount mariadbProfile sql "?"
            _ <- checkCount mariadbProfile "UPDATE t JOIN u USING (id) SET t.v=1 LIMIT ?;" "?"
            reject mariadbProfile "UPDATE t JOIN u USING (id) SET t.v=1 LIMIT 1,2;" ParseUnexpectedToken ","
            reject mysqlProfile "UPDATE t JOIN u USING (id) SET t.v=1 LIMIT 1,2;" ParseUnsupported "LIMIT"
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["DELETE t FROM t JOIN u USING (id)", "DELETE FROM t USING t JOIN u USING (id)"] $
                    \prefix -> reject profile (prefix <> " LIMIT 1;") ParseUnsupported "LIMIT"
        , testCase "SELECT pagination and SQLite DML comma limits keep their separate ASTs" $ do
            forM_ [mysqlProfile, mariadbProfile, sqliteProfile, clickhouseProfile] $ \profile ->
                forM_ [("1, 2", True), ("2 OFFSET 1", False)] $ \(clause, comma) -> do
                    let sql = "SELECT id FROM t LIMIT " <> clause <> ";"
                    parseSingle profile sql >>= \case
                        L _ (StatementQuery (L _ q)) -> do
                            L _ lim <- expectJust "query LIMIT" (queryLimit q)
                            assertEqual "query comma form" comma (limitCommaForm lim)
                            assertEqual "query OFFSET keyword" (not comma) (isJust (queryOffset q))
                        other -> assertFailure (show other)
            let sqlite = "DELETE FROM t LIMIT 1, 2;"
            L sp lim <- dmlLimit sqliteProfile sqlite
            assertEqual "SQLite DML comma form" True (limitCommaForm lim)
            assertSlice sqlite sp "1, 2"
        ]
    where
        dmlLimit profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementUpdate (L _ st)) -> expectJust "UPDATE LIMIT" (updateLimit st)
                L _ (StatementDelete (L _ st)) -> expectJust "DELETE LIMIT" (deleteLimit st)
                other -> assertFailure (show other)
        checkCount profile sql operand = do
            L sp lim <- dmlLimit profile sql
            assertEqual "rows only" LimitRows (limitMode lim)
            assertEqual "no comma" False (limitCommaForm lim)
            assertEqual "only one operand" Nothing (limitSecond lim)
            assertSlice sql sp operand
            assertSlice sql (locSpan (limitFirst lim)) operand
            pure (locValue (limitFirst lim))
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure ("unexpectedly accepted LIMIT: " <> show parsed)

shareModeLockTests :: TestTree
shareModeLockTests =
    testGroup
        "MySQL-family LOCK IN SHARE MODE"
        [ testCase "MySQL preserves the legacy form after ORDER and LIMIT" $ do
            let sql = "SELECT a FROM t ORDER BY a LIMIT 1 LOCK IN SHARE MODE;"
            L sp clause <- lock mysqlProfile sql
            assertEqual "legacy is not FOR SHARE" LockInShareMode (forStrength clause)
            assertEqual "legacy form is unqualified" [] (forTables clause)
            assertEqual "legacy form has no wait option" Nothing (forWait clause)
            assertSlice sql sp "LOCK IN SHARE MODE"
        , testCase "MySQL still accepts FOR SHARE table selection and wait options" $ do
            L _ clause <- lock mysqlProfile "SELECT a FROM t FOR SHARE OF t NOWAIT;"
            assertEqual "standard form" ForShare (forStrength clause)
            assertEqual "one table" 1 (length (forTables clause))
            assertEqual "NOWAIT" (Just LockNoWait) (locValue <$> forWait clause)
        , testCase "MySQL legacy form commits to its own syntax and rejects modifiers" $ do
            forM_ ["OF t", "WAIT 1", "NOWAIT", "SKIP LOCKED"] \tailSql ->
                reject
                    mysqlProfile
                    ("SELECT a FROM t LOCK IN SHARE MODE " <> tailSql <> ";")
                    (BSC.takeWhile (/= ' ') tailSql)
            reject mysqlProfile "SELECT a FROM t LOCK IN SHARE bogus;" "bogus"
        , testCase "MariaDB legacy form preserves numeric, NOWAIT and SKIP LOCKED options" $ do
            let sql = "SELECT a FROM t LOCK IN SHARE MODE WAIT 5;"
            L _ clause <- lock mariadbProfile sql
            case forWait clause of
                Just (L sp (LockWaitSeconds (L nSp "5"))) -> do
                    assertSlice sql sp "WAIT 5"
                    assertSlice sql nSp "5"
                other -> assertFailure ("expected numeric WAIT: " <> show other)
            forM_ [("NOWAIT", LockNoWait), ("SKIP LOCKED", LockSkipLocked)] \(tailSql, expected) -> do
                L _ cl <- lock mariadbProfile ("SELECT a FROM t LOCK IN SHARE MODE " <> tailSql <> ";")
                assertEqual "legacy lock" LockInShareMode (forStrength cl)
                assertEqual "wait mode" (Just expected) (locValue <$> forWait cl)
            reject mariadbProfile "SELECT a FROM t LOCK IN SHARE MODE WAIT 1.5;" "1.5"
            reject mariadbProfile "SELECT a FROM t LOCK IN SHARE MODE OF t;" "OF"
        , testCase "other profiles do not gain the legacy form" $
            forM_ [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile] \profile ->
                case parseScript profile "SELECT a FROM t LOCK IN SHARE MODE;" of
                    Left _ -> pure ()
                    Right parsed -> assertFailure ("unexpected legacy lock: " <> show parsed)
        , testCase "quoted LOCK parses as a table alias" $ do
            core <- parseSelect mysqlProfile "SELECT a FROM t AS `lock`;"
            ref <- expectSingleFromRef core
            case tableRefAlias ref of
                Just (L _ (Alias (L _ part) [] Nothing)) -> assertEqual "quoted table alias" "`lock`" (namePartRaw part)
                other -> assertFailure ("expected a table alias: " <> show other)
        ]
    where
        lock profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementQuery (L _ q)) -> case queryFor q of
                    [clause] -> pure clause
                    other -> assertFailure ("expected one query lock: " <> show other)
                other -> assertFailure ("expected SELECT: " <> show other)
        reject profile sql raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpected locking syntax: " <> show parsed)

mysqlSelectModifierTests :: TestTree
mysqlSelectModifierTests =
    testGroup
        "MySQL-family SELECT modifiers"
        (map family [mysqlProfile, mariadbProfile] ++ [otherDialects])
    where
        family profile =
            testGroup
                (show (dialectId profile))
                [ testCase "both orders and repeated keywords retain their spelling and spans" $ do
                    check
                        profile
                        "SELECT DiStInCtRoW STRAIGHT_JOIN 1;"
                        SelectDistinct
                        [("DiStInCtRoW", MySQLSelectDistinctRow), ("STRAIGHT_JOIN", MySQLSelectStraightJoin)]
                    check
                        profile
                        "SELECT STRAIGHT_JOIN DISTINCT DISTINCTROW STRAIGHT_JOIN 1;"
                        SelectDistinct
                        [ ("STRAIGHT_JOIN", MySQLSelectStraightJoin)
                        , ("DISTINCT", MySQLSelectDistinct)
                        , ("DISTINCTROW", MySQLSelectDistinctRow)
                        , ("STRAIGHT_JOIN", MySQLSelectStraightJoin)
                        ]
                    check
                        profile
                        "SELECT STRAIGHT_JOIN ALL 1;"
                        SelectAll
                        [("STRAIGHT_JOIN", MySQLSelectStraightJoin), ("ALL", MySQLSelectAll)]
                , testCase "quoted and qualified identifiers stay in the projection" $ do
                    core <- parseSelect profile "SELECT `DISTINCTROW`, t.straight_join FROM t;"
                    assertEqual "no options" [] (selectMySQLModifiers core)
                    assertEqual "two identifiers" 2 (length (selectItems core))
                , testCase "reject incompatible quantifiers and absent targets at the conflicting token" $ do
                    reject profile "SELECT ALL STRAIGHT_JOIN DISTINCTROW 1;" "DISTINCTROW"
                    reject profile "SELECT DISTINCTROW ALL 1;" "ALL"
                    reject profile "SELECT STRAIGHT_JOIN FROM t;" "FROM"
                    case parseScript profile "SELECT STRAIGHT_JOIN DISTINCTROW ON (a) b FROM t;" of
                        Left err -> do
                            assertEqual "not PostgreSQL DISTINCT ON" ParseUnsupported (parseErrorKind err)
                            assertSlice "SELECT STRAIGHT_JOIN DISTINCTROW ON (a) b FROM t;" (parseErrorSpan err) "ON"
                        Right parsed -> assertFailure ("unexpected DISTINCT ON: " <> show parsed)
                ]
        otherDialects =
            testCase "keyword spellings remain valid ordinary projections elsewhere" $
                forM_ [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile] \profile -> do
                    core <- parseSelect profile "SELECT distinctrow, straight_join FROM t;"
                    assertEqual "no options" [] (selectMySQLModifiers core)
                    assertEqual "two identifiers" 2 (length (selectItems core))
        check profile sql policy written = do
            core <- parseSelect profile sql
            assertEqual "duplicate policy" policy (selectQuantifier core)
            assertEqual "source order" (map snd written) (map locValue (selectMySQLModifiers core))
            forM_ (zip written (selectMySQLModifiers core)) \((raw, _), L sp _) -> assertSlice sql sp raw
        reject profile sql raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpected SELECT modifiers: " <> show parsed)

mysqlStraightJoinTests :: TestTree
mysqlStraightJoinTests =
    testGroup
        "MySQL-family infix STRAIGHT_JOIN"
        [ testCase "ON, USING and conditionless joins retain the kind, right table and span" $
            forM_ [mysqlProfile, mariadbProfile] \profile ->
                forM_ [("", Nothing), (" ON a.i=b.i", Just True), (" USING (i)", Just False)] \(suffix, expected) -> do
                    let clause = "sTrAiGhT_jOiN b" <> suffix
                        sql = "SELECT 1 FROM a " <> clause <> " WHERE 1;"
                    j <- check profile sql clause
                    assertEqual "not the SELECT prefix" False (joinNatural j)
                    case (expected, joinConstraint j) of
                        (Nothing, Nothing) -> pure ()
                        (Just True, Just (JoinOn (L sp _))) -> assertSlice sql sp "a.i=b.i"
                        (Just False, Just (JoinUsing [L sp _])) -> assertSlice sql sp "i"
                        other -> assertFailure (show other)
        , testCase "a parenthesized right side does not consume the outer ON" $ do
            let clause = "STRAIGHT_JOIN (b JOIN c ON b.i=c.i) ON a.i=b.i"
                sql = "SELECT a.i FROM a " <> clause <> ";"
            j <- check mysqlProfile sql clause
            case (joinTarget j, joinConstraint j) of
                (JoinTargetTable (L _ rhs), Just (JoinOn (L sp _))) -> do
                    assertSlice sql sp "a.i=b.i"
                    case locValue (tableRefSource rhs) of
                        TableSourceParens (FromClause [L _ tr]) ->
                            assertEqual "right nested join" [JoinInner] (map (joinKind . locValue) (tableRefJoins tr))
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "MariaDB accepts NATURAL STRAIGHT_JOIN; MySQL rejects at STRAIGHT_JOIN" $ do
            let clause = "NATURAL STRAIGHT_JOIN b"
                sql = "SELECT a.i FROM a " <> clause <> ";"
            j <- check mariadbProfile sql clause
            assertBool "natural" (joinNatural j)
            assertEqual "implicit condition" Nothing (joinConstraint j)
            reject mysqlProfile sql ParseUnsupported "STRAIGHT_JOIN"
            reject
                mariadbProfile
                "SELECT a.i FROM a NATURAL STRAIGHT_JOIN b USING (i);"
                ParseUnsupported
                "USING"
        , testCase "a straight spelling is not a generic alias or an INNER/LEFT option" $ do
            reject mysqlProfile "SELECT a.i FROM a INNER STRAIGHT_JOIN b;" ParseUnexpectedToken "STRAIGHT_JOIN"
            reject mysqlProfile "SELECT a.i FROM a LEFT STRAIGHT_JOIN b;" ParseUnexpectedToken "STRAIGHT_JOIN"
            reject mysqlProfile "SELECT a.i FROM a STRAIGHT_JOIN 1;" ParseUnexpectedToken "1"
            core <- parseSelect mysqlProfile "SELECT 1 FROM t `STRAIGHT_JOIN`;"
            assertEqual "quoted alias" [] . tableRefJoins =<< expectSingleFromRef core
            pg <- parseSelect postgresqlProfile "SELECT 1 FROM t STRAIGHT_JOIN;"
            assertEqual "ordinary alias in PostgreSQL" [] . tableRefJoins =<< expectSingleFromRef pg
        ]
    where
        check profile sql raw = do
            core <- parseSelect profile sql
            assertEqual "no SELECT prefix modifiers" [] (selectMySQLModifiers core)
            tr <- expectSingleFromRef core
            case tableRefJoins tr of
                [L sp j] -> do
                    assertEqual "join kind" JoinStraight (joinKind j)
                    assertSlice sql sp raw
                    pure j
                other -> assertFailure (show other)
        reject profile sql kind raw =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) raw
                Right parsed -> assertFailure ("unexpected join: " <> show parsed)

postgresMergeActionTests :: TestTree
postgresMergeActionTests =
    testGroup
        "PostgreSQL MERGE selector/action matrix"
        [ testCase "MATCHED and BY SOURCE allow UPDATE/DELETE/DO NOTHING" $
            forM_ [("MATCHED", True, False), ("NOT MATCHED BY SOURCE", False, True)] \(selector, matched, bySource) -> do
                forM_ [("UPDATE SET v = 9", "UPDATE"), ("DELETE", "DELETE"), ("DO NOTHING", "NOTHING")] $
                    uncurry (accept selector matched bySource)
                forM_ ["INSERT DEFAULT VALUES", "INSERT (id) VALUES (s.id)", "INSERT invalid payload"] \body ->
                    reject selector body "INSERT"
        , testCase "bare NOT MATCHED and BY TARGET allow INSERT/DO NOTHING" $
            forM_ ["NOT MATCHED", "NOT MATCHED BY TARGET"] \selector -> do
                accept selector False False "INSERT (id) VALUES (s.id)" "INSERT"
                accept selector False False "INSERT DEFAULT VALUES" "DEFAULT"
                accept selector False False "DO NOTHING" "NOTHING"
                reject selector "UPDATE SET v = 9" "UPDATE"
                reject selector "DELETE" "DELETE"
        , testCase "BY SOURCE/TARGET are not suffixes of MATCHED" $ do
            reject "MATCHED BY SOURCE" "DO NOTHING" "BY"
            reject "MATCHED BY TARGET" "DO NOTHING" "BY"
        ]
    where
        prefix = "MERGE INTO t USING s ON t.id=s.id "
        accept selector matched bySource body tag = do
            let clause = "WHEN " <> selector <> " AND true THEN " <> body
                sql = prefix <> clause <> " RETURNING *;"
            parseSingle postgresqlProfile sql >>= \case
                L _ (StatementMerge (L _ merge)) -> case mergeClauses merge of
                    [L sp parsed] -> do
                        assertSlice sql sp clause
                        assertEqual "matched" matched (mergeClauseMatched parsed)
                        assertEqual "by source" bySource (mergeClauseBySource parsed)
                        assertEqual "action" tag (actionTag (mergeClauseAction parsed))
                        assertBool "predicate retained" (isJust (mergeClauseCondition parsed))
                        assertEqual "RETURNING retained" 1 (length (mergeReturning merge))
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        reject selector body token = do
            let sql = prefix <> "WHEN " <> selector <> " THEN " <> body <> ";"
            case parseScript postgresqlProfile sql of
                Left err -> do
                    assertEqual "invalid selector/action" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) token
                Right parsed -> assertFailure ("unexpected MERGE: " <> show parsed)
        actionTag :: MergeAction -> String
        actionTag = \case
            MergeUpdate _ -> "UPDATE"
            MergeUpdateByName _ -> "UPDATE BY NAME"
            MergeUpdateFrom _ -> "UPDATE FROM"
            MergeInsertFrom _ -> "INSERT FROM"
            MergeInsertByName _ -> "INSERT BY NAME"
            MergeUpdateByPosition _ -> "UPDATE BY POSITION"
            MergeInsertByPosition _ -> "INSERT BY POSITION"
            MergeDelete -> "DELETE"
            MergeInsert _ _ -> "INSERT"
            MergeInsertDefaultValues -> "DEFAULT"
            MergeDoNothing -> "NOTHING"

tableFunctionOrdinalityTests :: TestTree
tableFunctionOrdinalityTests =
    testGroup
        "table function WITH ORDINALITY"
        [ testCase "PostgreSQL records the suffix before the alias and its output names" $
            check
                postgresqlProfile
                "SELECT * FROM unnest(ARRAY[1]) WiTh /*keep*/ OrDiNaLiTy AS u(v,n);"
                "WiTh /*keep*/ OrDiNaLiTy"
                True
        , testCase "DuckDB supports optional aliases and LATERAL table functions" $ do
            check duckdbProfile "SELECT * FROM range(3) WITH ORDINALITY;" "WITH ORDINALITY" False
            check duckdbProfile "SELECT * FROM LATERAL range(3) WITH ORDINALITY u(v,n);" "WITH ORDINALITY" True
        , testCase "gate the whole suffix and reject named or derived relations" $ do
            reject sqliteProfile "SELECT * FROM generate_series(1,3) WITH ORDINALITY;" ParseUnsupported
            reject postgresqlProfile "SELECT * FROM t WITH ORDINALITY;" ParseUnexpectedToken
            reject duckdbProfile "SELECT * FROM (SELECT 1) WITH ORDINALITY;" ParseUnexpectedToken
        ]
    where
        check profile sql raw aliased = do
            tr <- expectSingleFromRef =<< parseSelect profile sql
            sp <- expectJust "ordinality span" (tableRefOrdinality tr)
            assertSlice sql sp raw
            assertEqual "alias present" aliased (isJust (tableRefAlias tr))
            forM_ (tableRefAlias tr) \(L _ a) ->
                assertEqual
                    "ordinality column can be renamed"
                    ["v", "n"]
                    (map (namePartRaw . locValue) (aliasColumns a))
        reject profile sql kind =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error category" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) "WITH ORDINALITY"
                Right parsed -> assertFailure ("unexpected WITH ORDINALITY: " <> show parsed)

sqliteAlterTableTests :: TestTree
sqliteAlterTableTests =
    testGroup
        "SQLite ALTER TABLE action boundaries"
        [ testCase "one supported action with or without COLUMN" $ do
            forM_
                [ ("ALTER TABLE main.t ALTER COLUMN v SET NOT NULL;", AlterSetNotNull)
                , ("ALTER TABLE t ALTER v DROP NOT NULL;", AlterDropNotNull)
                ]
                $ \(sql, expected) -> do
                    L (ByteSpan start _) action <- singleAction sql
                    case action of
                        AlterAlterColumn (L colSpan _) actual -> do
                            assertEqual "nullability action" expected actual
                            assertSlice sql colSpan "v"
                            let ByteSpan columnStart _ = colSpan
                            assertBool "includes ALTER keyword" (start < columnStart)
                        other -> assertFailure (show other)
            forM_
                [ "ALTER TABLE t ADD v INTEGER DEFAULT 3;"
                , "ALTER TABLE t DROP COLUMN v;"
                , "ALTER TABLE t RENAME v TO w;"
                , "ALTER TABLE t RENAME TO \"new.t\";"
                ]
                $ \sql -> do
                    _ <- singleAction sql
                    pure ()
        , testCase "reject non-SQLite actions at their distinguishing token"
            $ forM_
                [ ("ALTER TABLE IF EXISTS t ADD COLUMN v INT;", "IF")
                , ("ALTER TABLE t ADD COLUMN IF NOT EXISTS v INT;", "IF")
                , ("ALTER TABLE t DROP COLUMN IF EXISTS v;", "IF")
                , ("ALTER TABLE t ADD (v INT);", "(")
                , ("ALTER TABLE t ADD v INT, ADD w INT;", ",")
                , ("ALTER TABLE t ALTER COLUMN v SET DEFAULT 1;", "DEFAULT")
                , ("ALTER TABLE t ALTER COLUMN v TYPE TEXT;", "TYPE")
                , ("ALTER TABLE t DROP COLUMN v CASCADE;", "CASCADE")
                , ("ALTER TABLE t SET SCHEMA s;", "SET")
                , ("ALTER VIEW t RENAME TO u;", "VIEW")
                ]
            $ \(sql, token) -> reject sql ParseUnexpectedToken token
        , testCase "SQLite 3.54 constraints and NOT NULL conflict clauses" $ do
            forM_ ["ROLLBACK", "ABORT", "FAIL", "IGNORE", "REPLACE"] $ \policy ->
                singleAction ("ALTER TABLE t ALTER v SET NOT NULL ON CONFLICT " <> policy <> ";") >>= \case
                    L _ (AlterAlterColumn _ (AlterSetNotNullOnConflict _)) -> pure ()
                    other -> assertFailure (show other)
            forM_ ["ADD CHECK(v>0)", "ADD CONSTRAINT c CHECK(v>0)", "DROP CONSTRAINT c"] $ \change -> do
                _ <- singleAction ("ALTER TABLE t " <> change <> ";")
                pure ()
            forM_
                [ ("ADD FOREIGN KEY(v) REFERENCES p(id)", "FOREIGN")
                , ("ADD UNIQUE(v)", "UNIQUE")
                , ("ADD CONSTRAINT c FOREIGN KEY(v) REFERENCES p(id)", "FOREIGN")
                , ("ADD CHECK(v>0) NOT VALID", "NOT")
                , ("DROP CHECK(v>0)", "CHECK")
                , ("ADD CONSTRAINT CHECK(v>0)", "CHECK")
                , ("DROP CONSTRAINT IF EXISTS c", "IF")
                , ("ALTER v SET NOT NULL ON CONFLICT NOPE", "NOPE")
                ]
                $ \(change, token) -> reject ("ALTER TABLE t " <> change <> ";") ParseUnexpectedToken token
            _ <- parseSingle postgresqlProfile "ALTER TABLE IF EXISTS t ALTER v SET DEFAULT 1, ADD w INT;"
            pure ()
        ]
    where
        singleAction sql =
            parseSingle sqliteProfile sql >>= \case
                L _ (StatementAlter (L _ alter)) -> case alterActions alter of
                    [action] -> pure action
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        reject sql kind token = case parseScript sqliteProfile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure ("unexpected ALTER: " <> show parsed)

clickhouseScalarWithTests :: TestTree
clickhouseScalarWithTests =
    testGroup
        "ClickHouse scalar WITH expressions"
        [ testCase "accepts all three issue #723 forms with typed WithScalar / WithCte items" $ do
            let case1 = "WITH 2 AS n SELECT n+1;"
                case2 = "WITH a+1 AS k SELECT sum(k) FROM t;"
                case3 = "WITH 2 AS n, q AS (SELECT n+1 AS k) SELECT k FROM q;"
            parseSingle clickhouseProfile case1 >>= \stmt -> case locValue stmt of
                StatementQuery (L _ q) -> case queryWith q of
                    Just (L _ wc@(WithClause False [L _ (WithScalar expr alias)])) -> do
                        assertEqual "withCtes excludes scalar item" [] (withCtes wc)
                        assertSlice case1 (locSpan expr) "2"
                        assertSlice case1 (locSpan alias) "n"
                    other -> assertFailure ("expected single WithScalar, got " <> show other)
                other -> assertFailure ("expected Query, got " <> show other)
            parseSingle clickhouseProfile case2 >>= \stmt -> case locValue stmt of
                StatementQuery (L _ q) -> case queryWith q of
                    Just (L _ wc@(WithClause False [L _ (WithScalar expr alias)])) -> do
                        assertEqual "withCtes excludes scalar item" [] (withCtes wc)
                        assertSlice case2 (locSpan expr) "a+1"
                        assertSlice case2 (locSpan alias) "k"
                    other -> assertFailure ("expected single WithScalar, got " <> show other)
                other -> assertFailure ("expected Query, got " <> show other)
            parseSingle clickhouseProfile case3 >>= \stmt -> case locValue stmt of
                StatementQuery (L _ q) -> case queryWith q of
                    Just (L _ wc@(WithClause False [L _ (WithScalar expr alias), L _ (WithCte cte)])) -> do
                        assertEqual "withCtes returns only relation CTE" 1 (length (withCtes wc))
                        assertSlice case3 (locSpan expr) "2"
                        assertSlice case3 (locSpan alias) "n"
                        assertSlice case3 (locSpan (cteName cte)) "q"
                    other -> assertFailure ("expected WithScalar then WithCte, got " <> show other)
                other -> assertFailure ("expected Query, got " <> show other)
        , testCase "disambiguates scalar expressions from relation CTEs in ClickHouse" $ do
            forM_
                [ "WITH sum(a) AS k SELECT k FROM t;"
                , "WITH a AS b SELECT b FROM t;"
                , "WITH (SELECT max(a) FROM t) AS m SELECT m + 1;"
                , "WITH x -> x * 2 AS f SELECT f(3);"
                , "WITH 2 AS \"n\" SELECT \"n\" + 1;"
                ]
                $ \sql ->
                    parseSingle clickhouseProfile sql >>= \stmt -> case locValue stmt of
                        StatementQuery (L _ q) -> case queryWith q of
                            Just (L _ wc) -> do
                                assertEqual (BSC.unpack sql) 1 (length (withItems wc))
                                assertEqual ("not a CTE: " <> BSC.unpack sql) [] (withCtes wc)
                            Nothing -> assertFailure ("expected WITH clause for " <> BSC.unpack sql)
                        other -> assertFailure ("expected Query, got " <> show other)
            forM_
                [ "WITH q(x) AS (SELECT 1) SELECT x FROM q;"
                , "WITH q AS MATERIALIZED (SELECT 1 AS x) SELECT x FROM q;"
                , "WITH \"q\" AS (SELECT 1 AS x) SELECT x FROM \"q\";"
                ]
                $ \sql ->
                    parseSingle clickhouseProfile sql >>= \stmt -> case locValue stmt of
                        StatementQuery (L _ q) -> case queryWith q of
                            Just (L _ wc) ->
                                assertEqual ("should parse as CTE: " <> BSC.unpack sql) 1 (length (withCtes wc))
                            Nothing -> assertFailure ("expected WITH clause for " <> BSC.unpack sql)
                        other -> assertFailure ("expected Query, got " <> show other)
        , testCase "rejects malformed ClickHouse scalar WITH items" $ do
            assertRejected clickhouseProfile "WITH a + 1 SELECT a;"
            assertRejected clickhouseProfile "WITH 2 AS 3 SELECT 1;"
        , testCase "non-ClickHouse dialects still reject scalar WITH expressions" $
            forM_
                [postgresqlProfile, mysqlProfile, mariadbProfile, sqliteProfile, duckdbProfile]
                ( forM_
                    [ "WITH 2 AS n SELECT n+1;"
                    , "WITH a+1 AS k SELECT sum(k) FROM t;"
                    , "WITH 2 AS n, q AS (SELECT n+1 AS k) SELECT k FROM q;"
                    ]
                    . assertRejected
                )
        ]

clickhouseTypedParameterTests :: TestTree
clickhouseTypedParameterTests =
    testGroup
        "ClickHouse typed query parameters"
        [ testCase "the brace atom, bare name, and nested types have independent spans" $ do
            let sql = "SELECT {arg$ /* name */ : Map(String, Array(Nullable(UInt8)))}::String;"
            L _ expr <- singleSelectExpr clickhouseProfile sql
            case expr of
                ExprCast CastDoubleColon (L whole (ExprTypedQueryParam (L ns "arg$") (L ts ty))) _ -> do
                    assertSlice sql whole "{arg$ /* name */ : Map(String, Array(Nullable(UInt8)))}"
                    assertSlice sql ns "arg$"
                    assertSlice sql ts "Map(String, Array(Nullable(UInt8)))"
                    case ty of
                        TypeName
                            [L _ (NamePart "Map" False)]
                            [L _ (TypeArgType str), L _ (TypeArgType arr)]
                            []
                            0 -> do
                                assertSlice sql (locSpan str) "String"
                                assertSlice sql (locSpan arr) "Array(Nullable(UInt8))"
                                case locValue arr of
                                    TypeName _ [L _ (TypeArgType nullable)] [] 0 ->
                                        assertSlice sql (locSpan nullable) "Nullable(UInt8)"
                                    other -> assertFailure (show other)
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "named tuple fields, quoted type names and literal type arguments stay typed" $ do
            let sql = "SELECT {p:Tuple(i `UInt8`, label FixedString(3))};"
            L _ expr <- singleSelectExpr clickhouseProfile sql
            case expr of
                ExprTypedQueryParam
                    _
                    ( L
                            _
                            ( TypeName
                                    _
                                    [ L
                                            _
                                            (TypeArgField (L _ (NamePart "i" False)) (L tick (TypeName [L _ (NamePart "`UInt8`" True)] [] [] 0)))
                                        , L
                                            _
                                            ( TypeArgField
                                                    _
                                                    (L _ (TypeName _ [L _ (TypeArgExpr (L num (ExprLiteral (Literal LitNumber "3"))))] [] 0))
                                                )
                                        ]
                                    []
                                    0
                                )
                        ) -> do
                        assertSlice sql tick "`UInt8`"
                        assertSlice sql num "3"
                other -> assertFailure (show other)
        , testCase "malformed placeholders report the offending syntax and never retry as structs"
            $ forM_
                [ ("SELECT {\"x\":UInt8}", "\"x\"")
                , ("SELECT {`x`:UInt8}", "`x`")
                , ("SELECT {x UInt8}", "UInt8")
                , ("SELECT {x:UInt8[]}", "[")
                , ("SELECT {x:NULL}", "NULL")
                , ("SELECT {x:`NULL`}", "`NULL`")
                , ("SELECT {x:Tuple(UInt8)}.1", ".1")
                , ("SELECT {x:Tuple(UInt8)} .1", ".1")
                , ("SELECT {x:UInt8(7,)}", ")")
                , ("SELECT {x:Decimal32(1+2)}", "+")
                , ("SELECT {x:DateTime((SELECT 1))}", "(")
                , ("SELECT {x:UInt8)", ")")
                ]
            $ uncurry (rejected clickhouseProfile ParseUnexpectedToken)
        , testCase "parentheses or spacing preserve the tuple index; named fields are unaffected" $ do
            forM_ ["SELECT ({x:Tuple(UInt8)}).1", "SELECT {x:Tuple(UInt8)}. 1"] $ \sql -> do
                L _ expr <- singleSelectExpr clickhouseProfile sql
                case expr of
                    ExprFieldIndex _ (L sp "1") -> assertSlice sql sp "1"
                    other -> assertFailure (show other)
            L _ expr <- singleSelectExpr clickhouseProfile "SELECT {x:Tuple(i UInt8)}.i"
            case expr of
                ExprField (L _ ExprTypedQueryParam {}) (L _ (NamePart "i" False)) -> pure ()
                other -> assertFailure (show other)
        , testCase "dynamic relation, alias and column bindings are explicitly unsupported"
            $ forM_
                [ "SELECT {key:Identifier} FROM t"
                , "SELECT t.{key:Identifier} FROM t"
                , "SELECT 1 FROM {key:Identifier}"
                , "SELECT 1 FROM db.{key:Identifier}"
                , "SELECT 1 AS {key:Identifier}"
                , "SELECT 1 FROM t {key:Identifier}"
                , "UPDATE {key:Identifier} SET n=1 WHERE n=0"
                ]
            $ \sql -> rejected clickhouseProfile ParseUnsupported sql "{key:Identifier}"
        , testCase "DuckDB structs and other dialects keep their brace alternatives" $ do
            L _ expr <- singleSelectExpr duckdbProfile "SELECT {'k': 7}"
            case expr of
                ExprKeyValues StructLiteral [_] -> pure ()
                other -> assertFailure (show other)
            forM_ [postgresqlProfile, mysqlProfile, mariadbProfile, sqliteProfile] $ \profile ->
                rejected profile ParseUnsupported "SELECT {x:UInt8}" "{"
        ]
    where
        rejected profile kind sql offending =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) offending
                Right result -> assertFailure (show result)

clickhouseOptimizeDedupTests :: TestTree
clickhouseOptimizeDedupTests =
    testGroup
        "ClickHouse OPTIMIZE DEDUPLICATE BY"
        [ testCase "typed selectors and partition ID retain their respective source spans" $ do
            let body = "BY p, COLUMNS('^(k|g)$') EXCEPT STRICT k, * EXCEPT (payload) EXCEPT $$^ignored$$"
                sql = "OPTIMIZE TABLE db.t PARTITION ID '1' FINAL DEDUPLICATE " <> body <> ";"
            opt <- optimizeStatement clickhouseProfile sql
            assertBool "FINAL is preserved" (optimizeFinal opt)
            L idSpan partition <- expectJust "located partition ID" (optimizePartition opt)
            assertSlice sql idSpan "ID '1'"
            case partition of
                PartitionId (L sp (Literal LitString _)) -> assertSlice sql sp "'1'"
                other -> assertFailure (show other)
            case optimizeDeduplicate opt of
                OptimizeDeduplicateBy
                    ( L
                            bySpan
                            ( L pSp (OptimizeColumn p)
                                    :| [ L cSp (OptimizeExpandedColumns (OptimizeColumns (OptimizeColumnRegex regex)) [L eSp exceptStrict])
                                        , L wSp (OptimizeExpandedColumns OptimizeStar [L nSp exceptions, L reSp exceptRegex])
                                        ]
                                )
                        ) -> do
                        assertSlice sql bySpan body
                        assertSlice sql pSp "p"
                        assertSlice sql (locSpan p) "p"
                        assertSlice sql cSp "COLUMNS('^(k|g)$') EXCEPT STRICT k"
                        assertEqual "regex is not a column" (Literal LitString "'^(k|g)$'") (locValue regex)
                        assertSlice sql eSp "EXCEPT STRICT k"
                        assertBool "STRICT is preserved" (optimizeExceptStrict exceptStrict)
                        assertSlice sql wSp "* EXCEPT (payload) EXCEPT $$^ignored$$"
                        assertSlice sql nSp "EXCEPT (payload)"
                        assertSlice sql reSp "EXCEPT $$^ignored$$"
                        case (optimizeExceptColumns exceptions, optimizeExceptColumns exceptRegex) of
                            (OptimizeColumnNames (L sp _ :| []), OptimizeColumnRegex (L patSp (Literal LitDollarString _))) -> do
                                assertSlice sql sp "payload"
                                assertSlice sql patSp "$$^ignored$$"
                            other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "a COLUMNS name list and columns named COLUMNS are distinct" $ do
            let sql = "OPTIMIZE TABLE t DEDUPLICATE BY columns, `COLUMNS`, COLUMNS(t.k,g);"
            opt <- optimizeStatement clickhouseProfile sql
            case optimizeDeduplicate opt of
                OptimizeDeduplicateBy
                    ( L
                            _
                            ( L bare (OptimizeColumn (L _ (NamePart "columns" False)))
                                    :| [ L quoted (OptimizeColumn (L _ (NamePart "`COLUMNS`" True)))
                                        , L
                                            _
                                            (OptimizeExpandedColumns (OptimizeColumns (OptimizeColumnNames (L qualified _ :| [L plain _]))) [])
                                        ]
                                )
                        ) -> do
                        assertSlice sql bare "columns"
                        assertSlice sql quoted "`COLUMNS`"
                        assertSlice sql qualified "t.k"
                        assertSlice sql plain "g"
                other -> assertFailure (show other)
        , testCase "ordinary expressions and unsupported options stop at the offending token"
            $ forM_
                [ ("OPTIMIZE TABLE t FINAL BY k", ParseUnexpectedToken, "BY")
                , ("OPTIMIZE TABLE t FINAL DEDUPLICATE BY", ParseUnexpectedEnd, "")
                , ("OPTIMIZE TABLE t FINAL DEDUPLICATE BY k,", ParseUnexpectedEnd, "")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY k+1", ParseUnexpectedToken, "+")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY f(k)", ParseUnexpectedToken, "(")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY (k)", ParseUnexpectedToken, "(")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY t.k", ParseUnexpectedToken, ".")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY 123", ParseUnexpectedToken, "123")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY k AS a", ParseUnexpectedToken, "AS")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY COLUMNS()", ParseUnexpectedToken, ")")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY COLUMNS(k+1)", ParseUnexpectedToken, "+")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * EXCEPT ()", ParseUnexpectedToken, ")")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * EXCEPT (t.k)", ParseUnexpectedToken, ".")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * APPLY f", ParseUnexpectedToken, "APPLY")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * REPLACE (1 AS k)", ParseUnexpectedToken, "REPLACE")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY k BY p", ParseUnexpectedToken, "BY")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY k DEDUPLICATE", ParseUnexpectedToken, "DEDUPLICATE")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY k CLEANUP", ParseUnexpectedToken, "CLEANUP")
                , ("OPTIMIZE TABLE t FINAL DEDUPLICATE CLEANUP BY k", ParseUnexpectedToken, "CLEANUP")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * LIKE 'x%'", ParseUnsupported, "LIKE")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * ILIKE 'x%'", ParseUnsupported, "ILIKE")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY COLUMNS(X'GG')", ParseUnsupported, "X'GG'")
                , ("OPTIMIZE TABLE t DEDUPLICATE BY * EXCEPT B'2'", ParseUnsupported, "B'2'")
                , ("OPTIMIZE TABLE t ON CLUSTER sample_cluster FINAL DEDUPLICATE BY k", ParseUnsupported, "ON")
                ]
            $ \(sql, kind, at) -> reject clickhouseProfile sql kind at
        , testCase "existing OPTIMIZE without BY and MySQL-family profiles keep their paths" $ do
            plain <- optimizeStatement clickhouseProfile "OPTIMIZE TABLE t;"
            allColumns <-
                optimizeStatement clickhouseProfile "OPTIMIZE TABLE t ON CLUSTER sample_cluster FINAL DEDUPLICATE;"
            assertEqual "not a deduplicating request" OptimizeNoDeduplication (optimizeDeduplicate plain)
            assertEqual "legacy DEDUPLICATE form" OptimizeDeduplicateAll (optimizeDeduplicate allColumns)
            assertEqual
                "legacy locality is part of the AST"
                (Just (NamePart "sample_cluster" False))
                (locValue <$> optimizeOnCluster allColumns)
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                existing <- optimizeStatement profile "OPTIMIZE TABLE t;"
                assertEqual "ordinary optimize" OptimizeNoDeduplication (optimizeDeduplicate existing)
                reject profile "OPTIMIZE TABLE t DEDUPLICATE BY x" ParseUnsupported "BY"
        ]
    where
        optimizeStatement profile sql = do
            stmt <- parseSingle profile sql
            validateStatementInvariants sql stmt
            case locValue stmt of
                StatementOptimize (L _ opt) -> pure opt
                other -> assertFailure (show other)
        reject profile sql kind at = case parseScript profile sql of
            Left err -> do
                assertEqual ("error category in " <> BSC.unpack sql) kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) at
            Right parsed -> assertFailure (show parsed)

clickhouseOrderCollationTests :: TestTree
clickhouseOrderCollationTests =
    testGroup
        "ClickHouse ORDER BY COLLATE"
        [ testCase "ClickHouse bare ALL has a distinct sort form, but neighbors and quoting make column keys" $ do
            let ordering suffix = do
                    let sql = "SELECT s FROM t ORDER BY " <> suffix
                    L _ stmt <- parseSingle clickhouseProfile sql
                    case stmt of
                        StatementQuery (L _ q) -> locValue <$> expectJust "ordering" (queryOrderBy q)
                        other -> assertFailure (show other)
            ordering "AlL DESCENDING NULLS FIRST LIMIT 1" >>= \case
                OrderByClickHouseAll (L sp name) (Just SortDescending) (Just NullsFirst) -> do
                    assertEqual "original spelling" (NamePart "AlL" False) name
                    assertSlice "SELECT s FROM t ORDER BY AlL DESCENDING NULLS FIRST LIMIT 1" sp "AlL"
                other -> assertFailure (show other)
            forM_
                ["all DESCENDING NULLS FIRST, s", "s, ALL", "`all`", "(all)"]
                ( ordering >=> \case
                    OrderByExpressions {} -> pure ()
                    other -> assertFailure ("expected ordinary term: " <> show other)
                )
        , testCase "locale is a located string after direction and nulls, not part of the sort expression" $ do
            let sql =
                    "SELECT label, n FROM t ORDER BY label DESCENDING NULLS FIRST COLLATE /* locale */ $loc$sv$loc$, n ASC WITH FILL FROM 0 TO 5 STEP 1;"
            stmt <- parseSingle clickhouseProfile sql
            validateStatementInvariants sql stmt
            case locValue stmt of
                StatementQuery (L _ q) -> do
                    assertEqual "only two keys and three bounds are expressions" 5 (length (queryOrderExpressions q))
                    case queryOrderingItems q of
                        [L kSp collated, L _ filled] -> do
                            let L sortSp key = queryOrderKey collated
                            assertColumn "label" (orderExpr key)
                            assertSlice sql sortSp "label DESCENDING NULLS FIRST"
                            assertEqual "direction" (Just SortDescending) (orderDirection key)
                            assertEqual "null placement" (Just NullsFirst) (orderNulls key)
                            L localeSp literal <- expectJust "located locale" (queryOrderLocale collated)
                            assertEqual "dollar string is preserved" (Literal LitDollarString "$loc$sv$loc$") literal
                            assertSlice sql localeSp "$loc$sv$loc$"
                            assertSlice sql kSp "label DESCENDING NULLS FIRST COLLATE /* locale */ $loc$sv$loc$"
                            assertEqual "no FILL on the first key" Nothing (queryOrderFill collated)
                            assertEqual "no locale inherited by the next key" Nothing (queryOrderLocale filled)
                            L fillSp _ <- expectJust "FILL on second key only" (queryOrderFill filled)
                            assertSlice sql fillSp "WITH FILL FROM 0 TO 5 STEP 1"
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "single quoted locales are preserved; quoted ALL is a sort column" $ do
            let sql = "SELECT \"ALL\" FROM t ORDER BY \"ALL\" ASCENDING COLLATE 'zz_BAD';"
            stmt <- parseSingle clickhouseProfile sql
            case locValue stmt of
                StatementQuery (L _ q) -> case queryOrderingItems q of
                    [L _ item] -> do
                        assertColumn "\"ALL\"" (orderExpr (locValue (queryOrderKey item)))
                        L sp literal <- expectJust "locale validation belongs to the engine" (queryOrderLocale item)
                        assertEqual "single quoted literal" (Literal LitString "'zz_BAD'") literal
                        assertSlice sql sp "'zz_BAD'"
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "wrong locale token, tail position, and query context are not reinterpreted"
            $ forM_
                [ ("SELECT s FROM t ORDER BY s COLLATE sv", "sv")
                , ("SELECT s FROM t ORDER BY s COLLATE \"sv\"", "\"sv\"")
                , ("SELECT s FROM t ORDER BY s COLLATE 42", "42")
                , ("SELECT s FROM t ORDER BY s COLLATE ('sv')", "(")
                , ("SELECT s FROM t ORDER BY s COLLATE 'sv' DESC", "DESC")
                , ("SELECT s FROM t ORDER BY s COLLATE 'sv' NULLS FIRST", "NULLS")
                , ("SELECT s FROM t ORDER BY s COLLATE 'sv' COLLATE 'de'", "COLLATE")
                , ("SELECT s FROM t ORDER BY s WITH FILL FROM 1 COLLATE 'sv'", "COLLATE")
                , ("SELECT s FROM t ORDER BY ALL COLLATE 'sv'", "COLLATE")
                , ("SELECT s FROM t ORDER BY ALL.s COLLATE 'sv'", ".")
                , ("SELECT s FROM t ORDER BY ALL || 'x' COLLATE 'sv'", "||")
                , ("SELECT (s COLLATE sv) FROM t", "COLLATE")
                , ("SELECT row_number() OVER (ORDER BY s COLLATE 'sv') FROM t", "COLLATE")
                ]
            $ \(sql, at) -> case parseScript clickhouseProfile sql of
                Left err -> do
                    assertEqual "error category" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) at
                Right parsed -> assertFailure (show parsed)
        , testCase "aggregate ordering and opaque storage ordering keep their existing paths" $ do
            let agg = "SELECT f(s ORDER BY s COLLATE 'sv') FROM t"
            case parseScript clickhouseProfile agg of
                Left err -> do
                    assertEqual "aggregate ORDER BY remains unsupported" ParseUnsupported (parseErrorKind err)
                    assertSlice agg (parseErrorSpan err) "ORDER"
                Right parsed -> assertFailure (show parsed)
            let storage = "CREATE TABLE t(s String) ENGINE=MergeTree ORDER BY s COLLATE 'sv'"
            table <- expectCreateTable =<< parseSingle clickhouseProfile storage
            case createTableEngine table of
                Just (TableEngineClause _ (OpaqueBody sp OpaqueEngineExpression)) ->
                    assertSlice storage sp "MergeTree ORDER BY s COLLATE 'sv'"
                other -> assertFailure (show other)
            assertEqual "this is not a structured query ORDER BY" Nothing (createTableAs table)
        , testCase "ClickHouse byte string locale is explicitly unsupported" $
            forM_ ["X'656e'", "B'0110010101101110'"] $ \locale -> do
                let sql = "SELECT s FROM t ORDER BY s COLLATE " <> locale <> ";"
                case parseScript clickhouseProfile sql of
                    Left err -> do
                        assertEqual "error category" ParseUnsupported (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) locale
                    Right parsed -> assertFailure (show parsed)
        , testCase "other dialects retain their ordinary named COLLATE expression" $
            forM_ [postgresqlProfile, sqliteProfile, mysqlProfile, mariadbProfile, duckdbProfile] $ \profile -> do
                let sql = "SELECT s FROM t ORDER BY s COLLATE en DESC;"
                stmt <- parseSingle profile sql
                case locValue stmt of
                    StatementQuery (L _ q) -> case queryOrderingItems q of
                        [L _ item] -> do
                            assertEqual "not a query locale" Nothing (queryOrderLocale item)
                            case locValue (orderExpr (locValue (queryOrderKey item))) of
                                ExprCollate key (L sp _) -> assertColumn "s" key >> assertSlice sql sp "en"
                                other -> assertFailure (show other)
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
        ]

clickhouseLightweightDmlTests :: TestTree
clickhouseLightweightDmlTests =
    testGroup
        "ClickHouse lightweight DML"
        [ testCase "UPDATE distinguishes assignment IN from a located partition clause" $ do
            let rhs = "id=1 OR NOT id IN (7)"
                partition = "IN /* gap */ PARTITION tuple(1, 2)"
                sql = "UPDATE db.t SET z=1, v=" <> rhs <> " " <> partition <> " WHERE id>0 SETTINGS max_threads=1;"
            stmt <- parseSingle clickhouseProfile sql
            validateStatementInvariants sql stmt
            case locValue stmt of
                StatementUpdate (L _ upd) -> do
                    case map (assignValue . locValue) (updateAssignments upd) of
                        [_, L rhsSp (ExprBinary OpOr _ (L _ (ExprUnary UnaryNot (L _ (ExprInList False _ [_])))))] ->
                            assertSlice sql rhsSp rhs
                        other -> assertFailure (show other)
                    case updateFilter upd of
                        DmlLightweightFilter
                            (Just (L psp (PartitionValue (L vsp (ExprCall _)))))
                            predicate
                            (Just (L ssp [_])) -> do
                                assertSlice sql psp partition
                                assertSlice sql vsp "tuple(1, 2)"
                                assertSlice sql (locSpan predicate) "id>0"
                                assertSlice sql ssp "SETTINGS max_threads=1"
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "DELETE keeps partition ID and predicate separately located" $ do
            let sql = "DELETE FROM db.t IN PARTITION ID '2' WHERE id IN (1,2);"
            stmt <- parseSingle clickhouseProfile sql
            validateStatementInvariants sql stmt
            case locValue stmt of
                StatementDelete (L _ del) -> case deleteFilter del of
                    DmlLightweightFilter (Just (L psp (PartitionId partitionId))) predicate Nothing -> do
                        assertSlice sql psp "IN PARTITION ID '2'"
                        assertEqual "literal partition ID" (Literal LitString "'2'") (locValue partitionId)
                        assertSlice sql (locSpan partitionId) "'2'"
                        case predicate of
                            L wsp (ExprInList False _ [_, _]) -> assertSlice sql wsp "id IN (1,2)"
                            other -> assertFailure (show other)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "partition values admit tuples and a single cast but not arbitrary outer expressions" $ do
            forM_ ["2", "(1,)", "(1,2,)", "(1,2)", "`tuple`(1)", "CAST(1 AS UInt8)", "1::UInt8", "'202611'"] $ \value -> do
                let sql = "UPDATE t SET v=1 IN PARTITION " <> value <> " WHERE 1"
                stmt <- parseSingle clickhouseProfile sql
                validateStatementInvariants sql stmt
            forM_
                [ ("1+2", ParseUnexpectedToken, "1+2")
                , ("(SELECT k FROM cfg)", ParseUnexpectedToken, "(SELECT k FROM cfg)")
                , ("toUInt8(1)", ParseUnexpectedToken, "toUInt8(1)")
                , ("TUPLE(1)", ParseUnexpectedToken, "TUPLE(1)")
                , ("CAST(CAST(1 AS UInt8) AS UInt16)", ParseUnexpectedToken, "CAST(CAST(1 AS UInt8) AS UInt16)")
                , ("ID name", ParseUnexpectedToken, "name")
                , ("ID {p:String}", ParseUnsupported, "{")
                , ("{p:UInt8}", ParseUnsupported, "{")
                , ("ALL", ParseUnsupported, "ALL")
                , ("1,2", ParseUnsupported, ",")
                ]
                $ \(value, kind, at) -> reject ("DELETE FROM t IN PARTITION " <> value <> " WHERE 1") kind at
        , testCase "missing WHERE, wrong tail order, and distributed commands fail at their boundary" $ do
            forM_ ["UPDATE t SET v=1", "DELETE FROM t", "DELETE FROM t IN PARTITION 1"] $ \sql ->
                reject sql ParseUnexpectedEnd ""
            forM_
                [ ("UPDATE t IN PARTITION 1 SET v=1 WHERE 1", ParseUnexpectedToken, "IN")
                , ("UPDATE t SET v=1 WHERE 1 IN PARTITION 1", ParseUnexpectedToken, "IN")
                , ("UPDATE t AS x SET v=1 WHERE 1", ParseUnexpectedToken, "AS")
                , ("UPDATE t SET t.v=1 WHERE 1", ParseUnexpectedToken, ".")
                , ("DELETE FROM t USING u WHERE 1", ParseUnexpectedToken, "USING")
                , ("DELETE FROM t WHERE 1 RETURNING v", ParseUnexpectedToken, "RETURNING")
                , ("DELETE FROM t WHERE 1 LIMIT 1", ParseUnexpectedToken, "LIMIT")
                , ("DELETE FROM t ON CLUSTER 'srv' WHERE 1", ParseUnsupported, "ON")
                , ("UPDATE t ON CLUSTER srv SET v=1 WHERE 1", ParseUnsupported, "ON")
                ]
                $ \(sql, kind, at) -> reject sql kind at
        , testCase "lightweight SETTINGS accepts literals and DEFAULT, not general expressions" $ do
            forM_ ["DEFAULT", "2", "+2", "-2", "TRUE", "'auto'"] $ \value -> do
                let sql = "DELETE FROM t WHERE 0 SETTINGS settings_name=" <> value
                stmt <- parseSingle clickhouseProfile sql
                validateStatementInvariants sql stmt
            forM_
                [ ("1+1", ParseUnexpectedToken, "+")
                , ("auto", ParseUnexpectedToken, "auto")
                , ("(SELECT 1)", ParseUnexpectedToken, "(")
                , ("{v:UInt8}", ParseUnsupported, "{")
                ]
                $ \(value, kind, at) -> reject ("DELETE FROM t WHERE 0 SETTINGS max_threads=" <> value) kind at
        , testCase "ordinary optional filters and ClickHouse ALTER mutation grammar are unchanged" $ do
            forM_ [postgresqlProfile, duckdbProfile, sqliteProfile, mysqlProfile, mariadbProfile] $ \profile ->
                parseStatements profile "UPDATE t SET v=1; DELETE FROM t;" >>= \case
                    [L _ (StatementUpdate (L _ upd)), L _ (StatementDelete (L _ del))] -> do
                        assertEqual "ordinary UPDATE has an optional filter" (DmlOptionalWhere Nothing) (updateFilter upd)
                        assertEqual "ordinary DELETE has an optional filter" (DmlOptionalWhere Nothing) (deleteFilter del)
                    other -> assertFailure (show other)
            forM_
                ["ALTER TABLE t UPDATE v=1 WHERE id=2 SETTINGS mutations_sync=2", "ALTER TABLE t DELETE WHERE id=2"]
                ( parseSingle clickhouseProfile >=> \case
                    L _ (StatementAlter _) -> pure ()
                    other -> assertFailure (show other)
                )
        ]
    where
        reject sql kind at = case parseScript clickhouseProfile sql of
            Left err -> do
                assertEqual "error category" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) at
            Right parsed -> assertFailure (show parsed)

clickhousePasteJoinTests :: TestTree
clickhousePasteJoinTests =
    testGroup
        "ClickHouse PASTE JOIN"
        [ testCase "positional pairing has a right output, not a CROSS or DuckDB positional kind" $
            forM_ ["", "GLOBAL "] $ \locality -> do
                let clause = locality <> "PASTE JOIN b AS rr"
                    sql = "SELECT paste.p,rr.z FROM a AS paste " <> clause <> " ORDER BY paste.p;"
                tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
                case tableRefJoins tr of
                    [L sp j] -> do
                        assertSlice sql sp clause
                        assertEqual "ClickHouse positional kind" JoinPaste (joinKind j)
                        assertEqual "GLOBAL is preserved" (locality == "GLOBAL ") (joinGlobal j)
                        assertEqual "no predicate" Nothing (joinConstraint j)
                        assertEqual "no matching strictness" Nothing (joinStrictness j)
                        case joinRightInput j of
                            JoinOutputTable _ -> pure ()
                            other -> assertFailure (show other)
                    other -> assertFailure (show other)
        , testCase "PASTE rejects predicates, strictness, and unsupported locality at the offending token"
            $ forM_
                [ ("PASTE JOIN b ON a.id=b.id", ParseUnsupported, "ON")
                , ("PASTE JOIN b USING(id)", ParseUnsupported, "USING")
                , ("LOCAL PASTE JOIN b", ParseUnsupported, "LOCAL")
                , ("NATURAL PASTE JOIN b", ParseUnexpectedToken, "NATURAL")
                , ("ANY PASTE JOIN b", ParseUnexpectedToken, "ANY")
                , ("PASTE ALL JOIN b", ParseUnexpectedToken, "ALL")
                , ("PASTE OUTER JOIN b", ParseUnexpectedToken, "OUTER")
                , ("LEFT PASTE JOIN b", ParseUnexpectedToken, "PASTE")
                ]
            $ \(clause, kind, at) -> do
                let sql = "SELECT * FROM a " <> clause <> ";"
                case parseScript clickhouseProfile sql of
                    Left err -> do
                        assertEqual "error category" kind (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) at
                    Right parsed -> assertFailure (show parsed)
        , testCase "quoted aliases remain visible after positional chain reduction" $ do
            let sql = "SELECT * FROM a `paste` PASTE JOIN b PASTE JOIN c;"
            tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
            assertEqual
                "one left-associative join per operator"
                [JoinPaste, JoinPaste]
                (map (joinKind . locValue) (tableRefJoins tr))
        , testCase "a non-ClickHouse bare paste alias remains an alias" $ do
            let sql = "SELECT paste.p FROM a paste;"
            tr <- expectSingleFromRef =<< parseSelect postgresqlProfile sql
            L _ alias <- expectJust "table alias" (tableRefAlias tr)
            assertSlice sql (locSpan (aliasName alias)) "paste"
        ]

clickhouseJoinStrictnessTests :: TestTree
clickhouseJoinStrictnessTests =
    testGroup
        "ClickHouse JOIN strictness"
        [ testCase "explicit direction and either strictness position expose both bindings"
            $ forM_
                [ ("LEFT sEmI", JoinLeft, "sEmI", JoinStrictSemi)
                , ("SEMI LEFT OUTER", JoinLeft, "SEMI", JoinStrictSemi)
                , ("RIGHT SEMI", JoinRight, "SEMI", JoinStrictSemi)
                , ("SEMI RIGHT", JoinRight, "SEMI", JoinStrictSemi)
                , ("RIGHT ANTI", JoinRight, "ANTI", JoinStrictAnti)
                , ("ANTI RIGHT", JoinRight, "ANTI", JoinStrictAnti)
                , ("GLOBAL LEFT ANY OUTER", JoinLeft, "ANY", JoinStrictAny)
                , ("GLOBAL ANY LEFT", JoinLeft, "ANY", JoinStrictAny)
                , ("INNER ANY", JoinInner, "ANY", JoinStrictAny)
                , ("ANY RIGHT", JoinRight, "ANY", JoinStrictAny)
                , ("FULL ALL", JoinFull, "ALL", JoinStrictAll)
                , ("ALL FULL OUTER", JoinFull, "ALL", JoinStrictAll)
                , ("LEFT ASOF", JoinLeft, "ASOF", JoinStrictAsof)
                , ("ASOF INNER", JoinInner, "ASOF", JoinStrictAsof)
                ]
            $ \(op, kind, raw, strictness) -> do
                let suffix = op <> " JOIN b USING (`id`)"
                    sql = "SELECT a.p,b.z FROM a " <> suffix <> ";"
                L sp j <- onlyJoin sql
                assertEqual "kind" kind (joinKind j)
                assertEqual "GLOBAL property" ("GLOBAL " `BS.isPrefixOf` op) (joinGlobal j)
                assertSlice sql sp suffix
                checkStrictness sql j raw strictness
                case (joinRightInput j, joinConstraint j) of
                    (JoinOutputTable _, Just (JoinUsing [L keySp _])) -> assertSlice sql keySp "`id`"
                    other -> assertFailure (show other)
        , testCase "bare SEMI/ANTI preserve the left; bare ANY/ASOF are inner"
            $ forM_
                [ ("SEMI", JoinLeft, JoinStrictSemi)
                , ("ANTI", JoinLeft, JoinStrictAnti)
                , ("ANY", JoinInner, JoinStrictAny)
                , ("ASOF", JoinInner, JoinStrictAsof)
                ]
            $ \(keyword, kind, strictness) -> do
                let sql = "SELECT * FROM a " <> keyword <> " JOIN b ON a.id=b.id AND a.p>=b.z;"
                L _ j <- onlyJoin sql
                assertEqual "implicit direction" kind (joinKind j)
                checkStrictness sql j keyword strictness
        , testCase "invalid combinations and intentionally unmodeled overrides fail at their operator"
            $ forM_
                [ ("ANY FULL", ParseUnsupported, "ANY")
                , ("FULL ANY", ParseUnsupported, "ANY")
                , ("ASOF RIGHT", ParseUnsupported, "ASOF")
                , ("FULL ASOF", ParseUnsupported, "ASOF")
                , ("SEMI LEFT ANY", ParseUnsupported, "ANY")
                , ("LEFT ONLY", ParseUnsupported, "ONLY")
                , ("LOCAL LEFT SEMI", ParseUnsupported, "LOCAL")
                , ("AS lhs LOCAL LEFT ANY", ParseUnsupported, "LOCAL")
                , ("INNER SEMI", ParseUnexpectedToken, "SEMI")
                , ("ANTI FULL", ParseUnexpectedToken, "ANTI")
                , ("LEFT OUTER ANY", ParseUnexpectedToken, "ANY")
                , ("RIGHT GLOBAL ANTI", ParseUnexpectedToken, "GLOBAL")
                , ("NATURAL LEFT ANY", ParseUnexpectedToken, "ANY")
                , ("CROSS ALL", ParseUnexpectedToken, "ALL")
                ]
            $ \(op, kind, raw) -> do
                let sql = "SELECT * FROM a " <> op <> " JOIN b USING(id);"
                case parseScript clickhouseProfile sql of
                    Left err -> do
                        assertEqual "error category" kind (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) raw
                    Right parsed -> assertFailure (show parsed)
        , testCase "LOCAL remains usable as a table alias outside a join prefix"
            $ forM_
                [ "SELECT local.p FROM a local;"
                , "SELECT local.p FROM a AS local LEFT SEMI JOIN b ON local.id=b.id;"
                ]
            $ \sql -> do
                tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
                L _ alias <- expectJust "table alias" (tableRefAlias tr)
                assertSlice sql (locSpan (aliasName alias)) "local"
        , testCase "alias column-list tokens are separate from the matching operator" $ do
            let sql = "SELECT l.p FROM a AS l(id,p) ANY LEFT JOIN b ON l.id=b.id;"
            tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
            L _ alias <- expectJust "table alias" (tableRefAlias tr)
            case (aliasColumns alias, tableRefJoins tr) of
                ([L idSp _, L pSp _], [L _ j]) -> do
                    assertSlice sql idSp "id"
                    assertSlice sql pSp "p"
                    checkStrictness sql j "ANY" JoinStrictAny
                other -> assertFailure (show other)
        , testCase "conditionless CROSS belongs to the left side of a following strict join" $ do
            let sql = "SELECT `any`.p,c.z FROM a AS `any` CROSS JOIN b LEFT SEMI JOIN c ON `any`.id=c.id;"
            tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
            case tableRefJoins tr of
                [L a cross, L b semi] -> do
                    assertEqual "first kind" JoinCross (joinKind cross)
                    assertEqual "second kind" JoinLeft (joinKind semi)
                    checkStrictness sql semi "SEMI" JoinStrictSemi
                    assertSlice sql a "CROSS JOIN b"
                    assertSlice sql b "LEFT SEMI JOIN c ON `any`.id=c.id"
                other -> assertFailure (show other)
        ]
    where
        onlyJoin sql = do
            tr <- expectSingleFromRef =<< parseSelect clickhouseProfile sql
            case tableRefJoins tr of
                [j] -> pure j
                other -> assertFailure (show other)
        checkStrictness sql j raw strictness = do
            L sp val <- expectJust "strictness AST" (joinStrictness j)
            assertEqual "typed strictness" strictness val
            assertSlice sql sp raw

duckdbAsofJoinTests :: TestTree
duckdbAsofJoinTests =
    testGroup
        "DuckDB ASOF JOIN"
        [ testCase "bare and explicit inner stay distinct from outer directions" $
            forM_
                [ ("ASOF", AsofInner)
                , ("ASOF INNER", AsofInner)
                , ("ASOF LEFT", AsofLeft)
                , ("ASOF LEFT OUTER", AsofLeft)
                , ("ASOF RIGHT", AsofRight)
                , ("ASOF RIGHT OUTER", AsofRight)
                , ("ASOF FULL", AsofFull)
                , ("ASOF FULL OUTER", AsofFull)
                ]
                \(op, direction) -> do
                    let clause = op <> " JOIN b AS r ON a.ts>=r.ts"
                        sql = "SELECT a.ts,r.v FROM a " <> clause <> ";"
                    ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
                    case tableRefJoins ref of
                        [L sp j] -> do
                            assertEqual "typed direction" (JoinAsof direction) (joinKind j)
                            assertEqual "no ClickHouse strictness" Nothing (joinStrictness j)
                            assertSlice sql sp clause
                            case (joinRightInput j, joinConstraint j) of
                                (JoinOutputTable _, Just (JoinOn (L onSpan _))) -> assertSlice sql onSpan "a.ts>=r.ts"
                                other -> assertFailure (show other)
                        other -> assertFailure (show other)
        , testCase "ASOF SEMI and ANTI retain match-only right inputs and exact spans" $
            forM_ [("SEMI", AsofSemi), ("ANTI", AsofAnti)] \(op, direction) -> do
                let clause = "ASOF " <> op <> " JOIN b AS r ON a.ts>=r.ts"
                    sql = "SELECT a.ts FROM a " <> clause <> ";"
                ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
                case tableRefJoins ref of
                    [L sp j] -> do
                        assertEqual "typed direction" (JoinAsof direction) (joinKind j)
                        assertSlice sql sp clause
                        case (joinRightInput j, joinConstraint j) of
                            (JoinMatchOnlyTable _, Just (JoinOn (L onSpan _))) -> assertSlice sql onSpan "a.ts>=r.ts"
                            other -> assertFailure (show other)
                    other -> assertFailure (show other)
        , testCase "USING is retained as ordered keys and preserves the written identifier spans" $ do
            let sql = "SELECT r.ts FROM a ASOF LEFT JOIN b AS r USING (id,\"ts\");"
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case map (joinConstraint . locValue) (tableRefJoins ref) of
                [Just (JoinUsing [L idSp (NamePart _ False), L tsSp (NamePart _ True)])] -> do
                    assertSlice sql idSp "id"
                    assertSlice sql tsSp "\"ts\""
                other -> assertFailure (show other)
        , testCase "invalid operator placement remains rejected" $
            forM_
                [ ("ASOF OUTER", ParseUnexpectedToken, "OUTER")
                , ("ASOF INNER OUTER", ParseUnexpectedToken, "OUTER")
                , ("LEFT ASOF", ParseUnexpectedToken, "ASOF")
                , ("INNER ASOF", ParseUnexpectedToken, "ASOF")
                , ("NATURAL ASOF", ParseUnexpectedToken, "ASOF")
                , ("ASOF NATURAL", ParseUnexpectedToken, "NATURAL")
                , ("ASOF CROSS", ParseUnexpectedToken, "CROSS")
                , ("ASOF SEMI OUTER", ParseUnexpectedToken, "OUTER")
                , ("ASOF ANTI OUTER", ParseUnexpectedToken, "OUTER")
                ]
                \(op, kind, at) -> do
                    let sql = "SELECT * FROM a " <> op <> " JOIN b ON a.ts>=b.ts;"
                    case parseScript duckdbProfile sql of
                        Left err -> do
                            assertEqual "error category" kind (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) at
                        Right parsed -> assertFailure (show parsed)
        , testCase "condition is required and ASOF stays a name in PostgreSQL" $ do
            case parseScript duckdbProfile "SELECT * FROM a ASOF LEFT JOIN b;" of
                Left err -> assertEqual "missing condition" ParseUnexpectedEnd (parseErrorKind err)
                Right parsed -> assertFailure (show parsed)
            let pgSql = "SELECT asof.ts FROM a asof LEFT JOIN b ON asof.ts>=b.ts;"
            pgRef <- expectSingleFromRef =<< parseSelect postgresqlProfile pgSql
            L _ alias <- expectJust "ASOF relation alias" (tableRefAlias pgRef)
            assertSlice pgSql (locSpan (aliasName alias)) "asof"
            assertEqual
                "ordinary PostgreSQL LEFT join"
                [JoinLeft]
                (map (joinKind . locValue) (tableRefJoins pgRef))
        ]

duckdbFilterJoinTests :: TestTree
duckdbFilterJoinTests =
    testGroup
        "DuckDB filtering joins"
        [ testCase "SEMI with quoted bindings and ANTI with ON are distinct join kinds" $ do
            let sql = "SELECT * FROM a AS \"anti\" SEMI JOIN b AS bb USING (\"key\") ANTI JOIN c ON \"anti\".id=c.id;"
            tr <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case tableRefJoins tr of
                [L semiSp semi, L antiSp anti] -> do
                    assertEqual "SEMI" JoinSemi (joinKind semi)
                    assertEqual "ANTI" JoinAnti (joinKind anti)
                    assertEqual "not ClickHouse strictness" [Nothing, Nothing] (map joinStrictness [semi, anti])
                    assertSlice sql semiSp "SEMI JOIN b AS bb USING (\"key\")"
                    assertSlice sql antiSp "ANTI JOIN c ON \"anti\".id=c.id"
                    case (joinConstraint semi, joinConstraint anti) of
                        (Just (JoinUsing [L keySp (NamePart _ True)]), Just (JoinOn _)) ->
                            assertSlice sql keySp "\"key\""
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "NATURAL filtering joins do not capture the next join as their RHS" $ do
            tr <-
                expectSingleFromRef
                    =<< parseSelect duckdbProfile "SELECT * FROM a NATURAL SEMI JOIN b LEFT JOIN c ON a.id=c.id;"
            case tableRefJoins tr of
                [L _ semi, L _ trailing] -> do
                    assertBool "natural" (joinNatural semi)
                    assertEqual "filtering kind" JoinSemi (joinKind semi)
                    assertEqual "following join" JoinLeft (joinKind trailing)
                    assertEqual "natural constraint is implicit" Nothing (joinConstraint semi)
                other -> assertFailure (show other)
        , testCase "JOIN contract: conditionless joins reduce left; ON may follow an RHS join" $ do
            forM_ [("CROSS JOIN", JoinCross), ("NATURAL JOIN", JoinInner), ("POSITIONAL JOIN", JoinPositional)] \(prefix, kind) -> do
                let sql = Join.chainQuery prefix
                ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
                assertEqual "left-to-right chain" [kind, JoinSemi] (map (joinKind . locValue) (tableRefJoins ref))
                case tableRefJoins ref of
                    [L first lhs, L second _] -> do
                        assertEqual "NATURAL is explicit" (prefix == "NATURAL JOIN") (joinNatural lhs)
                        assertSlice sql first (prefix <> " b")
                        assertSlice sql second "SEMI JOIN c ON a.k=c.z"
                    other -> assertFailure (show other)
            ref <-
                expectSingleFromRef
                    =<< parseSelect duckdbProfile "SELECT * FROM a JOIN b SEMI JOIN c ON b.k=c.k ON a.k=b.k;"
            case tableRefJoins ref of
                [L _ outer] | JoinTargetTable (L _ rhs) <- joinTarget outer -> do
                    assertEqual "outer JOIN waits for ON" JoinInner (joinKind outer)
                    assertEqual "inner filtering input" [JoinSemi] (map (joinKind . locValue) (tableRefJoins rhs))
                other -> assertFailure (show other)
        , testCase "JOIN contract: USING has a quoted key token" $ do
            let sql = Join.filteringQuery "SEMI"
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case map (joinConstraint . locValue) (tableRefJoins ref) of
                [Just (JoinUsing [L keySpan (NamePart _ True)])] -> assertSlice sql keySpan "\"id\""
                other -> assertFailure (show other)
        , testCase "JOIN contract: group alias and ON expressions attach at distinct levels" $ do
            let sql = Join.groupedQuery
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile sql
            case map locValue (tableRefJoins ref) of
                [j]
                    | JoinSemi <- joinKind j
                    , JoinTargetTable (L _ rhs) <- joinTarget j
                    , Just (JoinOn outer) <- joinConstraint j -> do
                        alias <- expectJust "right group alias" (tableRefAlias rhs)
                        assertSlice sql (locSpan (aliasName (locValue alias))) "g"
                        assertSlice sql (locSpan outer) "a.id=g.k"
                        case tableRefSource rhs of
                            L sp (TableSourceParens (FromClause [L _ grouped])) -> do
                                assertSlice sql sp "(b INNER JOIN c ON b.inner_key=c.inner_key)"
                                case map (joinConstraint . locValue) (tableRefJoins grouped) of
                                    [Just (JoinOn inner)] -> assertSlice sql (locSpan inner) "b.inner_key=c.inner_key"
                                    other -> assertFailure (show other)
                            other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "JOIN contract: invalid shapes fail at the required condition or offending token" $ do
            case parseScript duckdbProfile "SELECT * FROM a SEMI JOIN b;" of
                Left err -> assertEqual "required join condition" ParseUnexpectedEnd (parseErrorKind err)
                Right parsed -> assertFailure (show parsed)
            forM_
                [ ("SELECT * FROM a ANTI JOIN b USING ();", ")")
                , (Join.filteringQuery "LEFT SEMI", "SEMI")
                , ("SELECT * FROM a ANTI OUTER JOIN b ON true;", "OUTER")
                , ("SELECT * FROM a AS anti JOIN b ON true;", "anti")
                ]
                \(sql, token) ->
                    case parseScript duckdbProfile sql of
                        Left err -> do
                            assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) token
                        Right parsed -> assertFailure (show parsed)
        , testCase "PostgreSQL rejects filtering joins and still accepts quoted aliases" $ do
            case parseScript postgresqlProfile "SELECT a.id FROM a SEMI JOIN b USING (id);" of
                Left _ -> pure ()
                Right parsed -> assertFailure (show parsed)
            tr <-
                expectSingleFromRef
                    =<< parseSelect postgresqlProfile "SELECT \"semi\".id FROM a \"semi\" JOIN b USING (id);"
            assertEqual "ordinary inner join" [JoinInner] (map (joinKind . locValue) (tableRefJoins tr))
            assertBool "quoted table alias" (isJust (tableRefAlias tr))
        ]

duckdbQuerySampleTests :: TestTree
duckdbQuerySampleTests =
    testGroup
        "DuckDB query-level USING SAMPLE"
        [ testCase "inline amount, method and seed stay on the SELECT" $ do
            let sql = "SELECT a.i FROM a JOIN b USING (i) WHERE a.i > 0 USING SAMPLE 50 PERCENT (system, 42);"
            core <- parseSelect duckdbProfile sql
            tr <- expectSingleFromRef core
            assertEqual "not a table sample" Nothing (tableRefSample tr)
            assertBool "WHERE retained" (isJust (selectWhere core))
            L sp sample <- expectJust "query sample" (selectSample core)
            assertSlice sql sp "USING SAMPLE 50 PERCENT (system, 42)"
            case sample of
                QuerySampleInline (L sizeSp size) (Just (L methodSp SampleSystem, Just (L seedSp "42"))) -> do
                    assertSlice sql sizeSp "50 PERCENT"
                    case size of
                        SampleSize (L amountSp "50") (Just (L unitSp SamplePercent)) -> do
                            assertSlice sql amountSp "50"
                            assertSlice sql unitSp "PERCENT"
                        other -> assertFailure (show other)
                    assertSlice sql methodSp "system"
                    assertSlice sql seedSp "42"
                other -> assertFailure (show other)
        , testCase "parenthesized sizes and REPEATABLE are a separate production" $ do
            core <-
                parseSelect
                    duckdbProfile
                    "SELECT * FROM a CROSS JOIN b USING SAMPLE \"reservoir\"(5 ROWS) REPEATABLE (7);"
            L _ sample <- expectJust "query sample" (selectSample core)
            case sample of
                QuerySampleParenthesized
                    (Just (L _ SampleReservoir))
                    (L _ (SampleSize (L _ "5") (Just (L _ SampleRows))))
                    (Just (L _ "7")) -> pure ()
                other -> assertFailure (show other)
            noMethod <- parseSelect duckdbProfile "SELECT 1 USING SAMPLE (100%);"
            case selectSample noMethod of
                Just (L _ (QuerySampleParenthesized Nothing _ Nothing)) -> pure ()
                other -> assertFailure (show other)
        , testCase "invalid placement, numeric seed and unsupported dialect fail explicitly" $ do
            reject duckdbProfile "SELECT a FROM t USING SAMPLE 50% WHERE a=1;" ParseUnexpectedToken "WHERE"
            reject duckdbProfile "SELECT a FROM t USING SAMPLE 50% (system, 4.5);" ParseUnexpectedToken "4.5"
            reject duckdbProfile "SELECT a FROM t USING SAMPLE (25+25) PERCENT;" ParseUnexpectedToken "+"
            reject postgresqlProfile "SELECT a FROM t USING SAMPLE 50 PERCENT;" ParseUnsupported "USING"
        ]
    where
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure ("unexpected USING SAMPLE: " <> show parsed)

duckdbPrefixAliasTests :: TestTree
duckdbPrefixAliasTests =
    testGroup
        "DuckDB prefix aliases"
        [ testCase "projection and relation bindings retain the colon" $ do
            let sql = "SELECT \"select\": x.range, n: 42 FROM x: range(2) WITH ORDINALITY;"
            core <- parseSelect duckdbProfile sql
            assertEqual "two items" 2 (length (selectItems core))
            forM_ (zip (selectItems core) ["\"select\"", "n"]) $ \(L _ item, name) -> do
                assertBool "not postfix AS" (not (selectItemAsWritten item))
                checkAlias sql name (selectItemAlias item)
            tr <- expectSingleFromRef core
            checkAlias sql "x" (tableRefAlias tr)
            assertBool "function suffix stays with the table" (isJust (tableRefOrdinality tr))
        , testCase "a colon commits to the prefix grammar without stealing casts" $ do
            core <- parseSelect duckdbProfile "SELECT int: 1::BIGINT FROM x: (SELECT 1);"
            tr <- expectSingleFromRef core
            checkAlias "SELECT int: 1::BIGINT FROM x: (SELECT 1);" "x" (tableRefAlias tr)
            _ <- parseSelect duckdbProfile "SELECT columns: 42;"
            pure ()
        , testCase "bare VALUES stays a name; row literals require a subquery" $ do
            forM_ ["SELECT * FROM x: VALUES;", "SELECT * FROM x: (VALUES (1));"] $ \sql -> do
                _ <- parseSelect duckdbProfile sql
                pure ()
            forM_
                [ "SELECT * FROM x: (t CROSS JOIN q);"
                , "SELECT * FROM 'x': t;"
                , "SELECT * FROM x: ONLY t;"
                ]
                $ \sql ->
                    case parseScript duckdbProfile sql of
                        Left err -> assertEqual "legal but unmodeled" ParseUnsupported (parseErrorKind err)
                        Right parsed -> assertFailure ("unexpected support: " <> show parsed)
        , testCase "reject mixed aliases and dialect-incompatible forms"
            $ forM_
                [ (duckdbProfile, "SELECT a: 1 AS b;")
                , (duckdbProfile, "SELECT * FROM x: VALUES (1);")
                , (duckdbProfile, "SELECT * FROM x: SELECT;")
                , (duckdbProfile, "SELECT \"\": 1;")
                , (duckdbProfile, "SELECT * FROM x: t AS y;")
                , (duckdbProfile, "SELECT * FROM x(y): range(2);")
                , (duckdbProfile, "SELECT * FROM x: (t);")
                , (duckdbProfile, "SELECT * FROM x: LATERAL range(2);")
                , (duckdbProfile, "SELECT select: 1;")
                , (postgresqlProfile, "SELECT a: 42;")
                ]
            $ \(profile, sql) ->
                case parseScript profile sql of
                    Left _ -> pure ()
                    Right parsed -> assertFailure ("unexpected prefix alias: " <> show parsed)
        ]
    where
        checkAlias sql name alias = do
            L _ a <- expectJust "prefix alias" alias
            assertEqual "alias spelling" name (namePartRaw (locValue (aliasName a)))
            colon <- expectJust "colon span" (aliasPrefixColon a)
            assertSlice sql colon ":"
            assertEqual "no column aliases" [] (aliasColumns a)

clickhouseOrderFillTests :: TestTree
clickhouseOrderFillTests =
    testGroup
        "ClickHouse ORDER BY WITH FILL"
        [ testCase "per-key AST retains mixed keys, option spans, and separate LIMIT/OFFSET" $ do
            let sql =
                    "SELECT n,p,z FROM t ORDER BY n DESC NULLS LAST WITH FILL FROM 9 TO 1 STEP -2, p, z WITH FILL STEP 2 LIMIT 2 OFFSET 1;"
            q <- queryFor sql
            assertBool "query fills rows" (queryHasOrderFill q)
            case queryOrderBy q of
                Just (L _ (OrderByExpressions [L firstSp first, L _ middle, L lastSp final])) -> do
                    assertSlice sql firstSp "n DESC NULLS LAST WITH FILL FROM 9 TO 1 STEP -2"
                    assertSlice sql lastSp "z WITH FILL STEP 2"
                    assertEqual "sort direction" (Just SortDescending) (orderDirection (locValue (queryOrderKey first)))
                    assertEqual "middle key remains ordinary" Nothing (queryOrderFill middle)
                    L fillSp firstFill <- expectJust "FILL on n" (queryOrderFill first)
                    assertSlice sql fillSp "WITH FILL FROM 9 TO 1 STEP -2"
                    forM_
                        [(orderFillFrom firstFill, "9"), (orderFillTo firstFill, "1"), (orderFillStep firstFill, "-2")]
                        \(value, target) -> do
                            L sp _ <- expectJust "FILL value" value
                            assertSlice sql sp target
                    L _ lastFill <- expectJust "FILL on z" (queryOrderFill final)
                    assertEqual "omitted bounds" (Nothing, Nothing) (orderFillFrom lastFill, orderFillTo lastFill)
                    L stepSp _ <- expectJust "second STEP" (orderFillStep lastFill)
                    assertSlice sql stepSp "2"
                    assertEqual
                        "all expressions in source order"
                        ["n", "9", "1", "-2", "p", "z", "2"]
                        [BSC.take (end - start) (BSC.drop start sql) | L (ByteSpan start end) _ <- queryOrderExpressions q]
                other -> assertFailure (show other)
            assertBool
                "LIMIT and OFFSET belong to the query tail"
                (isJust (queryLimit q) && isJust (queryOffset q))
        , testCase "FILL accepts intervals and a quoted ALL key" $ do
            let sql = "SELECT d FROM t ORDER BY d WITH FILL STEP INTERVAL 1 DAY, \"ALL\" WITH FILL;"
            q <- queryFor sql
            case queryOrderBy q of
                Just (L _ (OrderByExpressions [L _ first, L _ second])) -> do
                    L _ fill <- expectJust "interval fill" (queryOrderFill first)
                    L sp _ <- expectJust "interval STEP" (orderFillStep fill)
                    assertSlice sql sp "INTERVAL 1 DAY"
                    assertBool "quoted ALL is a key" (isJust (queryOrderFill second))
                other -> assertFailure (show other)
        , testCase "a later unquoted ALL is an ordinary sort key" $ do
            let sql = "SELECT n,p FROM t ORDER BY n, ALL WITH FILL FROM 0 TO 3;"
            q <- queryFor sql
            case queryOrderBy q of
                Just (L _ (OrderByExpressions [L _ first, L sp second])) -> do
                    assertEqual "leading key has no FILL" Nothing (queryOrderFill first)
                    assertBool "later ALL has its own FILL" (isJust (queryOrderFill second))
                    assertSlice sql sp "ALL WITH FILL FROM 0 TO 3"
                other -> assertFailure (show other)
        , testCase "option order and query placement are explicit" $ do
            forM_
                [ ("SELECT n FROM t ORDER BY n WITH FILL STEP 1 TO 5;", ParseUnexpectedToken, "TO")
                , ("SELECT n FROM t ORDER BY n WITH FILL FROM 0 FROM 1;", ParseUnexpectedToken, "FROM")
                , ("SELECT n FROM t ORDER BY n WITH FILL STALENESS 2;", ParseUnsupported, "STALENESS")
                , ("SELECT n,p FROM t ORDER BY n WITH FILL, p INTERPOLATE (p);", ParseUnsupported, "INTERPOLATE")
                , ("SELECT n FROM t ORDER BY ALL WITH FILL;", ParseUnexpectedToken, "WITH")
                , ("SELECT sum(n) OVER (ORDER BY n WITH FILL) FROM t;", ParseUnexpectedToken, "WITH")
                ]
                \(sql, kind, word) -> reject clickhouseProfile sql kind word
            reject postgresqlProfile "SELECT n FROM t ORDER BY n WITH FILL;" ParseUnexpectedToken "WITH"
        ]
    where
        queryFor sql =
            parseSingle clickhouseProfile sql >>= \case
                L _ (StatementQuery (L _ q)) -> pure q
                other -> assertFailure (show other)
        reject profile sql kind word = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) word
            Right parsed -> assertFailure ("unexpected FILL: " <> show parsed)

mysqlFamilyRollupTests :: TestTree
mysqlFamilyRollupTests =
    testGroup
        "MySQL-family GROUP BY rollup"
        [ testCase "MySQL parses both complete forms with the same grouping keys" $
            forM_
                [ ("ROLLUP(COALESCE(a,0), b)", "ROLLUP", GroupByPrefixRollup)
                , ("COALESCE(a,0), b WITH ROLLUP", "WITH ROLLUP", GroupByWithRollup)
                ]
                \(group, keyword, expected) -> do
                    let sql =
                            "SELECT COALESCE(a,0) AS k, COUNT(*) AS n FROM t GROUP BY "
                                <> group
                                <> " HAVING n > 1 ORDER BY GROUPING(b),k LIMIT 3;"
                    core <- parseSingle mysqlProfile sql >>= expectSelect
                    L grSp clause <- expectJust "GROUP BY" (selectGrouping core)
                    L modeSp mode <- expectJust "ROLLUP expansion" (groupByExpansion clause)
                    assertSlice sql grSp group
                    assertSlice sql modeSp keyword
                    assertEqual "explicit spelling" expected mode
                    assertEqual "not ClickHouse totals" Nothing (groupByTotals clause)
                    case selectGroupBy core of
                        [L first (GroupByExpr _), L second (GroupByExpr _)] -> do
                            assertSlice sql first "COALESCE(a,0)"
                            assertSlice sql second "b"
                        other -> assertFailure (show other)
        , testCase "MariaDB preserves key directions with and without rollup" $
            forM_ [("", Nothing), (" WITH ROLLUP", Just GroupByWithRollup)] $ \(suffix, mode) -> do
                let sql = "SELECT COUNT(*) FROM t GROUP BY (a+1) DESC, b ASC" <> suffix <> " LIMIT 2;"
                core <- parseSingle mariadbProfile sql >>= expectSelect
                L _ clause <- expectJust "GROUP BY" (selectGrouping core)
                assertEqual "grouping expansion" mode (locValue <$> groupByExpansion clause)
                case selectGroupBy core of
                    [ L firstSpan (GroupByDirected (L exprSpan _) (L descSpan SortDescending))
                        , L secondSpan (GroupByDirected _ (L ascSpan SortAscending))
                        ] -> do
                            assertSlice sql firstSpan "(a+1) DESC"
                            assertSlice sql exprSpan "(a+1)"
                            assertSlice sql descSpan "DESC"
                            assertSlice sql secondSpan "b ASC"
                            assertSlice sql ascSpan "ASC"
                    other -> assertFailure (show other)
        , testCase "MariaDB only rejects ORDER BY when bound to the rollup SELECT" $ do
            let core = "SELECT a, COUNT(*) AS n FROM t GROUP BY a WITH ROLLUP"
            reject mariadbProfile (core <> " ORDER BY a;") ParseUnsupported "ORDER"
            reject mariadbProfile ("(" <> core <> ") ORDER BY a;") ParseUnsupported "ORDER"
            forM_
                [ "(" <> core <> " LIMIT 2) ORDER BY a;"
                , "(" <> core <> " LIMIT ROWS EXAMINED 100) ORDER BY a;"
                , "SELECT a,n FROM (" <> core <> ") AS q ORDER BY a;"
                , core <> " UNION ALL SELECT 9,2 ORDER BY a;"
                ]
                \sql -> do
                    L _ stmt <- parseSingle mariadbProfile sql
                    case stmt of
                        StatementQuery (L _ query) -> assertBool "outer order survives" (isJust (queryOrderBy query))
                        other -> assertFailure (show other)
        , testCase "mixed, empty, and foreign grouping alternatives fail at the offending token" $ do
            reject mysqlProfile "SELECT COUNT(*) FROM t GROUP BY ROLLUP();" ParseUnexpectedToken ")"
            reject mysqlProfile "SELECT COUNT(*) FROM t GROUP BY ROLLUP(a), b;" ParseUnexpectedToken ","
            reject
                mysqlProfile
                "SELECT COUNT(*) FROM t GROUP BY ROLLUP(a) WITH ROLLUP;"
                ParseUnexpectedToken
                "WITH"
            reject
                mysqlProfile
                "SELECT COUNT(*) FROM t GROUP BY a DESC WITH ROLLUP;"
                ParseUnexpectedToken
                "DESC"
            reject mariadbProfile "SELECT COUNT(*) FROM t GROUP BY ROLLUP(a);" ParseUnsupported "ROLLUP"
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                reject profile "SELECT COUNT(*) FROM t GROUP BY a WITH CUBE;" ParseUnsupported "WITH"
                reject profile "SELECT COUNT(*) FROM t GROUP BY a WITH ROLLUP WITH TOTALS;" ParseUnsupported "WITH"
            forM_ [duckdbProfile, postgresqlProfile, sqliteProfile] $ \profile ->
                reject profile "SELECT COUNT(*) FROM t GROUP BY a WITH ROLLUP;" ParseUnsupported "WITH"
        ]
    where
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
                whenSecondWith sql err
            Right parsed -> assertFailure ("unexpected grouping: " <> show parsed)
        whenSecondWith sql err =
            case BS.breakSubstring "WITH TOTALS" sql of
                (before, after)
                    | not (BS.null after) ->
                        assertEqual "the disallowed second modifier" (BS.length before) (spanStart (parseErrorSpan err))
                _ -> pure ()

nullTreatmentStyleTests :: TestTree
nullTreatmentStyleTests =
    testGroup
        "window NULL treatment dialect policy"
        [ testCase "MySQL preserves omitted and explicit RESPECT treatment" $ do
            checkSuffix mysqlProfile "SELECT FIRST_VALUE(x) OVER () FROM t;" Nothing
            checkSuffix
                mysqlProfile
                "SELECT FIRST_VALUE(x) RESPECT NULLS OVER w FROM t WINDOW w AS (ORDER BY x);"
                (Just NullTreatmentRespect)
        , testCase "MySQL rejects complete IGNORE NULLS at the exact keyword" $
            forM_
                [ ("SELECT FIRST_VALUE(1) IGNORE NULLS OVER ();", "IGNORE")
                , ("SELECT LAST_VALUE(x) IgNoRe NULLS OVER () FROM t;", "IgNoRe")
                , ("SELECT LAG(x) IGNORE NULLS OVER () FROM t;", "IGNORE")
                , ("SELECT NTH_VALUE(x,1) IGNORE NULLS OVER () FROM t;", "IGNORE")
                ]
                \(sql, expected) -> reject mysqlProfile sql ParseUnsupported expected
        , testCase "MySQL malformed and misplaced modifiers remain syntax errors" $ do
            reject mysqlProfile "SELECT FIRST_VALUE(x) IGNORE OVER () FROM t;" ParseUnexpectedToken "OVER"
            reject
                mysqlProfile
                "SELECT FIRST_VALUE(x IGNORE NULLS) OVER () FROM t;"
                ParseUnexpectedToken
                "IGNORE"
        , testCase "suffix and argument policies remain distinct in other dialects" $ do
            forM_ [("RESPECT", NullTreatmentRespect), ("IGNORE", NullTreatmentIgnore)] $ \(word, treatment) -> do
                let suffix = "SELECT FIRST_VALUE(x) " <> word <> " NULLS OVER () FROM t;"
                    argument = "SELECT FIRST_VALUE(x " <> word <> " NULLS) OVER () FROM t;"
                checkSuffix clickhouseProfile suffix (Just treatment)
                func <- call duckdbProfile argument
                assertEqual "argument modifier is not a suffix" Nothing (functionNullTreatment func)
                assertBool "window remains present" (isJust (functionOver func))
                case functionArgs func of
                    [L sp (FunctionArgNulls _ mode)] -> do
                        assertEqual "argument mode" treatment mode
                        assertSlice argument sp ("x " <> word <> " NULLS")
                    other -> assertFailure (show other)
                forM_ [duckdbProfile, mariadbProfile, postgresqlProfile, sqliteProfile] $ \profile ->
                    reject profile suffix ParseUnsupported word
        ]
    where
        call profile sql =
            singleSelectExpr profile sql >>= \case
                L _ (ExprCall (L _ fn)) -> pure fn
                other -> assertFailure (show other)
        checkSuffix profile sql expected = do
            func <- call profile sql
            assertEqual "suffix mode" expected (functionNullTreatment func)
            assertBool "window remains present" (isJust (functionOver func))
            case functionArgs func of
                [L _ FunctionArgExpr {}] -> pure ()
                other -> assertFailure (show other)
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure ("unexpected null treatment: " <> show parsed)

postgresJsonbExistenceTests :: TestTree
postgresJsonbExistenceTests =
    testGroup
        "PostgreSQL JSONB existence operator"
        [ testCase "JSON extraction, casts, IS and AND bind around existence" $ do
            let sql = "SELECT doc->'outer'?needle::text IS TRUE AND enabled FROM t;"
            singleSelectExpr postgresqlProfile sql >>= \case
                L
                    _
                    ( ExprBinary
                            OpAnd
                            ( L
                                    _
                                    ( ExprIsTrue
                                            False
                                            (L testSp (ExprBinary OpJsonbExists (L docSp (ExprBinary OpJsonGet _ _)) (L keySp ExprCast {})))
                                        )
                                )
                            (L enabledSp _)
                        ) -> do
                        assertSlice sql docSp "doc->'outer'"
                        assertSlice sql keySp "needle::text"
                        assertSlice sql testSp "doc->'outer'?needle::text"
                        assertSlice sql enabledSp "enabled"
                other -> assertFailure (show other)
            singleSelectExpr postgresqlProfile "SELECT flag = doc ? needle FROM t" >>= \case
                L _ (ExprBinary OpEq _ (L _ (ExprBinary OpJsonbExists _ _))) -> pure ()
                other -> assertFailure (show other)
        , testCase "other symbolic operators use the same left-associative precedence" $ do
            singleSelectExpr duckdbProfile "SELECT 2 ** 3;" >>= \case
                L _ (ExprBinary OpPow _ _) -> pure ()
                other -> assertFailure (show other)
            forM_
                [ ("||", OpConcat)
                , ("->", OpJsonGet)
                , ("#>>", OpJsonPathGetText)
                , ("@>", OpContains)
                , ("~", OpRegexMatch)
                , ("&", OpBitAnd)
                , ("**", OpCustom "**")
                , ("?", OpJsonbExists)
                , ("?|", OpCustom "?|")
                ]
                \(spelling, expected) -> do
                    let sql = "SELECT doc ? needle " <> spelling <> " rhs FROM t;"
                    singleSelectExpr postgresqlProfile sql >>= \case
                        L _ (ExprBinary outer (L leftSp (ExprBinary OpJsonbExists _ _)) _) -> do
                            assertEqual "operator outside first ? expression" expected outer
                            assertSlice sql leftSp "doc ? needle"
                        other -> assertFailure (show other)
        , testCase "parameters and exact operator boundaries are dialect-specific" $ do
            singleSelectExpr postgresqlProfile "SELECT $1::jsonb?$2;" >>= \case
                L _ (ExprBinary OpJsonbExists (L _ ExprCast {}) (L _ (ExprParam ParamPositional "$2"))) -> pure ()
                other -> assertFailure (show other)
            forM_ ["?/* comment */'a'", "?-- comment\n'a'", "?123::text"] $ \rhs ->
                singleSelectExpr postgresqlProfile ("SELECT doc" <> rhs <> " FROM t;") >>= \case
                    L _ (ExprBinary OpJsonbExists _ _) -> pure ()
                    other -> assertFailure (show other)
            forM_ [sqliteProfile, mysqlProfile, mariadbProfile, duckdbProfile, clickhouseProfile] $ \profile -> do
                assertEqual "bare placeholder" (ExprParam ParamPositional "?") . locValue
                    =<< singleSelectExpr profile "SELECT ?;"
                reject profile "SELECT doc ? needle FROM t;" ParseUnexpectedToken "?"
            assertEqual "SQLite numbered placeholder" (ExprParam ParamPositional "?123") . locValue
                =<< singleSelectExpr sqliteProfile "SELECT ?123;"
            reject postgresqlProfile "SELECT ?;" ParseUnexpectedToken "?"
            reject postgresqlProfile "SELECT ?123;" ParseUnexpectedToken "?"
            reject postgresqlProfile "SELECT doc OPERATOR(pg_catalog.?) 'a' FROM t;" ParseUnexpectedToken "("
        , testCase "longer question operators are not an occurrence of bare existence" $ do
            forM_ ["?|", "?&"] $ \op ->
                singleSelectExpr postgresqlProfile ("SELECT doc" <> op <> "ARRAY['a'] FROM t;") >>= \case
                    L _ (ExprBinary (OpCustom raw) _ _) -> assertEqual "existing operator spelling" op raw
                    other -> assertFailure (show other)
            forM_ ["@?", "@?+", "?-", "?#", "??", "?||", "?&&", "+?", "->?", "#>>?", "?+/* keep */"] $ \op -> do
                let raw = if op == "?+/* keep */" then "?+" else op
                reject postgresqlProfile ("SELECT doc" <> op <> "'a' FROM t;") ParseUnsupported raw
        , testCase "wildcard expansions are not operands; calls and composite references are" $ do
            forM_
                [ ("SELECT *?'x' FROM t;", "*?")
                , ("SELECT t.*?'x' FROM t;", "*?")
                , ("SELECT * ? 'x' FROM t;", "?")
                , ("SELECT doc ? * FROM t;", "*")
                , ("SELECT (t).* ? 'x' FROM t;", "?")
                , ("SELECT doc ? (t).* FROM t;", "(t).*")
                ]
                \(sql, raw) -> reject postgresqlProfile sql ParseUnexpectedToken raw
            forM_
                ["SELECT count(*) ? 'x' FROM t;", "SELECT t.* ? 'x' FROM t;", "SELECT doc ? t.* FROM t;"]
                ( singleSelectExpr postgresqlProfile >=> \case
                    L _ (ExprBinary OpJsonbExists _ _) -> pure ()
                    other -> assertFailure (show other)
                )
        ]
    where
        reject profile sql kind raw = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) raw
            Right parsed -> assertFailure ("unexpected parse: " <> show parsed)

clickhouseGroupModifiersTests :: TestTree
clickhouseGroupModifiersTests =
    testGroup
        "ClickHouse GROUP BY modifiers"
        [ testCase "expansion and TOTALS keep separate source spans in either order" $
            forM_
                [ ("a, b WITH ROLLUP WITH TOTALS", "WITH ROLLUP", GroupByWithRollup)
                , ("a, b WITH TOTALS WITH CUBE", "WITH CUBE", GroupByWithCube)
                ]
                \(group, expansionSql, expansion) -> do
                    let sql = "SELECT count() FROM t GROUP BY " <> group <> " HAVING count() > 1 ORDER BY 1 LIMIT 3;"
                    core <- parseSingle clickhouseProfile sql >>= expectSelect
                    L sp clause <- expectJust "GROUP BY clause" (selectGrouping core)
                    assertSlice sql sp group
                    assertEqual "two key expressions" 2 (length (selectGroupBy core))
                    L expansionSpan mode <- expectJust "expansion" (groupByExpansion clause)
                    assertEqual "grouping expansion" expansion mode
                    assertSlice sql expansionSpan expansionSql
                    totalsSpan <- expectJust "totals" (groupByTotals clause)
                    assertSlice sql totalsSpan "WITH TOTALS"
                    assertBool "HAVING remains separate" (isJust (selectHaving core))
        , testCase "ALL, prefix grouping, and quoted keys remain distinct" $ do
            let sql = "SELECT a, count() FROM t GROUP BY ALL WITH CUBE;"
            core <- parseSingle clickhouseProfile sql >>= expectSelect
            L sp clause <- expectJust "GROUP BY ALL clause" (selectGrouping core)
            assertSlice sql sp "ALL WITH CUBE"
            assertEqual "projection keys" GroupByAllProjection (groupByKeys clause)
            assertEqual "expansion" (Just GroupByWithCube) (locValue <$> groupByExpansion clause)
            prefix <-
                parseSingle clickhouseProfile "SELECT a, count() FROM t GROUP BY ROLLUP(a) WITH TOTALS;"
                    >>= expectSelect
            case selectGrouping prefix of
                Just
                    ( L
                            _
                            GroupByClause
                                { groupByKeys = GroupByExpressions Nothing [L _ (GroupByRollup [_])]
                                , groupByExpansion = Nothing
                                , groupByTotals = Just _
                                }
                        ) -> pure ()
                other -> assertFailure (show other)
            let quoted = "SELECT count() FROM t GROUP BY \"ALL\" WITH ROLLUP;"
            quotedCore <- parseSingle clickhouseProfile quoted >>= expectSelect
            case selectGroupBy quotedCore of
                [L keySpan (GroupByExpr _)] -> assertSlice quoted keySpan "\"ALL\""
                other -> assertFailure (show other)
        , testCase "the first invalid modifier reports its own WITH" $
            forM_
                [ ("a WITH ROLLUP ", "WITH ROLLUP", ParseUnexpectedToken)
                , ("a WITH TOTALS ", "WITH TOTALS", ParseUnexpectedToken)
                , ("a WITH ROLLUP ", "WITH CUBE", ParseUnsupported)
                , ("CUBE(a) ", "WITH ROLLUP", ParseUnsupported)
                , ("GROUPING SETS ((a),()) ", "WITH CUBE", ParseUnsupported)
                , ("GROUPING SETS ((a),()) ", "WITH TOTALS", ParseUnsupported)
                , ("a HAVING count()>1 ", "WITH ROLLUP", ParseUnexpectedToken)
                ]
                \(keys, bad, kind) -> reject clickhouseProfile ("SELECT count() FROM t GROUP BY " <> keys) bad kind
        , testCase "modifiers do not broaden other profiles or implicit aggregation" $ do
            forM_ [postgresqlProfile, duckdbProfile, mysqlProfile, mariadbProfile, sqliteProfile] $ \profile ->
                reject profile "SELECT count(*) FROM t GROUP BY a " "WITH CUBE" ParseUnsupported
            reject clickhouseProfile "SELECT count() FROM t " "WITH TOTALS" ParseUnexpectedToken
        ]
    where
        reject profile prefix suffix kind = do
            let sql = prefix <> suffix <> ";"
                start = BS.length prefix
            case parseScript profile sql of
                Left err -> do
                    assertEqual "error kind" kind (parseErrorKind err)
                    assertEqual
                        "the offending WITH, not a previous one"
                        (ByteSpan start (start + 4))
                        (parseErrorSpan err)
                Right parsed -> assertFailure ("unexpected grouping suffix: " <> show parsed)

clickhouseLimitTiesTests :: TestTree
clickhouseLimitTiesTests =
    testGroup
        "ClickHouse LIMIT WITH TIES"
        [ testCase "global LIMIT keeps count, OFFSET, LIMIT BY and settings separate" $
            forM_
                [ ("LIMIT 2 WITH TIES", "2 WITH TIES", False, False, False, False)
                , ("LIMIT 2 OFFSET 1 WITH TIES", "2 OFFSET 1 WITH TIES", True, False, False, False)
                , ("LIMIT 1,2 WITH TIES", "1,2 WITH TIES", False, True, False, False)
                ,
                    ( "LIMIT 1 BY k LIMIT 2 OFFSET 1 WITH TIES SETTINGS max_threads=1"
                    , "2 OFFSET 1 WITH TIES"
                    , True
                    , False
                    , True
                    , True
                    )
                ]
                \(tailSql, spelling, offset, comma, by, settings) -> do
                    let sql = "SELECT k FROM rows ORDER BY k " <> tailSql <> ";"
                    q <- queryFor clickhouseProfile sql
                    L sp lim <- expectJust "global LIMIT" (queryLimit q)
                    assertSlice sql sp spelling
                    case limitMode lim of
                        LimitWithTies withSpan -> assertSlice sql withSpan "WITH"
                        other -> assertFailure ("expected tied limit: " <> show other)
                    assertEqual "OFFSET" offset (isJust (queryOffset q))
                    assertEqual "comma OFFSET" comma (limitCommaForm lim)
                    assertEqual "LIMIT BY" by (isJust (queryLimitBy q))
                    assertEqual "SETTINGS" settings (isJust (querySettings q))
                    forM_ (queryLimitBy q) \(L _ lby) ->
                        assertEqual
                            "per-group clause does not gain peers"
                            LimitRows
                            (limitMode (locValue (limitByLimit lby)))
        , testCase "WITH FILL and WITH TIES have separate AST nodes" $ do
            q <-
                queryFor clickhouseProfile "SELECT k FROM rows ORDER BY k WITH FILL FROM 0 TO 5 LIMIT 2 WITH TIES;"
            assertBool "fills gaps" (queryHasOrderFill q)
            assertBool "global limit includes peers" (queryHasLimitWithTies q)
        , testCase "parenthesized SELECT owns its ORDER BY and ties" $ do
            q <-
                queryFor
                    clickhouseProfile
                    "(SELECT DISTINCT k FROM rows ORDER BY k LIMIT 1 WITH TIES) UNION ALL SELECT k FROM more;"
            assertEqual "no compound limit" Nothing (queryLimit q)
            case locValue (queryBody q) of
                QueryBodySet SetUnion SetAll (L _ (QueryBodyParen (L _ inner))) _ ->
                    assertBool "ties belong to the grouped SELECT" (queryHasLimitWithTies inner)
                other -> assertFailure (show other)
        , testCase "invalid WITH TIES shapes fail at their distinguishing token" $ do
            forM_
                [ ("SELECT k FROM rows LIMIT 2 WITH TIES;", ParseUnexpectedToken, "WITH")
                , ("SELECT * FROM (SELECT k FROM rows ORDER BY k) t LIMIT 1 WITH TIES;", ParseUnexpectedToken, "WITH")
                , ("SELECT DISTINCT ON (k) k FROM rows ORDER BY k LIMIT 1 WITH TIES;", ParseUnexpectedToken, "WITH")
                , ("SELECT k FROM rows ORDER BY k LIMIT 1 WITH TIES BY k;", ParseUnexpectedToken, "BY")
                , ("SELECT k FROM rows ORDER BY k LIMIT 1 BY k WITH TIES;", ParseUnexpectedToken, "WITH")
                , ("SELECT k FROM rows ORDER BY k LIMIT 1 WITH TIES OFFSET 1;", ParseUnexpectedToken, "OFFSET")
                ,
                    ( "SELECT k FROM a UNION ALL SELECT k FROM b ORDER BY k LIMIT 1 WITH TIES;"
                    , ParseUnsupported
                    , "WITH"
                    )
                ]
                \(sql, kind, tok) -> reject clickhouseProfile sql kind tok
            forM_ [postgresqlProfile, duckdbProfile, sqliteProfile, mysqlProfile, mariadbProfile] \profile ->
                reject profile "SELECT k FROM rows ORDER BY k LIMIT 1 WITH TIES;" ParseUnexpectedToken "WITH"
        ]
    where
        queryFor profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementQuery (L _ q)) -> pure q
                other -> assertFailure (show other)
        reject profile sql kind tok = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) tok
            Right parsed -> assertFailure ("unexpected tied LIMIT: " <> show parsed)

fetchStyleTests :: TestTree
fetchStyleTests =
    testGroup
        "FETCH clause profiles"
        [ testCase "DuckDB FETCH ONLY keeps omitted and explicit counts with OFFSET on either side" $
            forM_
                [ ("FETCH FIRST ROW ONLY", "FETCH FIRST ROW ONLY", Nothing, False)
                , ("FETCH NEXT 2 ROWS ONLY", "FETCH NEXT 2 ROWS ONLY", Just "2", False)
                , ("OFFSET 1 ROW FETCH NEXT (1+1) ROWS ONLY", "FETCH NEXT (1+1) ROWS ONLY", Just "(1+1)", True)
                , ("FETCH FIRST 2 ROWS ONLY OFFSET 1 ROWS", "FETCH FIRST 2 ROWS ONLY", Just "2", True)
                ]
                \(tailSql, spelling, count, hasOffset) -> do
                    let sql = selectSql tailSql
                    q <- queryFor duckdbProfile sql
                    L sp fetch <- expectJust "FETCH node" (queryFetch q)
                    assertSlice sql sp spelling
                    assertEqual "no ties" Nothing (fetchWithTies fetch)
                    assertEqual "optional count" (isJust count) (isJust (fetchCount fetch))
                    forM_ ((,) <$> count <*> fetchCount fetch) \(raw, expr) -> assertSlice sql (locSpan expr) raw
                    assertEqual "offset presence" hasOffset (isJust (queryOffset q))
        , testCase "DuckDB FETCH ONLY rejects WITH TIES and duplicate pagination at the offending token" $
            forM_
                [ ("FETCH FIRST 1 ROWS WITH TIES", "WITH")
                , ("FETCH NEXT ROW WITH TIES", "WITH")
                , ("LIMIT 1 FETCH FIRST ROW ONLY", "FETCH")
                , ("FETCH NEXT ROW ONLY LIMIT 1", "LIMIT")
                ]
                \(tailSql, token) -> reject duckdbProfile (selectSql tailSql) ParseUnexpectedToken token
        , testCase "DuckDB FETCH ONLY ends before the CTAS population clause" $ do
            let sql = "CREATE TABLE dst AS SELECT 1 FETCH NEXT ROW ONLY WITH NO DATA;"
            table <- expectCreateTable =<< parseSingle duckdbProfile sql
            assertEqual "CTAS population" (Just False) (createTableWithData table)
            L _ q <- expectJust "CTAS query" (createTableAs table)
            L sp _ <- expectJust "FETCH clause" (queryFetch q)
            assertSlice sql sp "FETCH NEXT ROW ONLY"
            reject
                duckdbProfile
                "CREATE TABLE dst AS SELECT 1 FETCH NEXT ROW WITH NO DATA;"
                ParseUnexpectedToken
                "WITH"
        , testCase "PostgreSQL FETCH retains WITH TIES, and other profiles remain unsupported" $ do
            forM_ [("FETCH FIRST 1 ROWS ONLY", False), ("FETCH NEXT ROW WITH TIES", True)] \(tailSql, ties) -> do
                let sql = selectSql tailSql
                q <- queryFor postgresqlProfile sql
                L sp fetch <- expectJust "PostgreSQL FETCH" (queryFetch q)
                assertEqual "ties policy" ties (isJust (fetchWithTies fetch))
                assertSlice sql sp tailSql
            let sql = selectSql "FETCH FIRST 1 ROWS ONLY"
            forM_ [mysqlProfile, sqliteProfile] \profile ->
                reject profile sql ParseUnsupported "FETCH"
        ]
    where
        selectSql tailSql = "SELECT 1 ORDER BY 1 " <> tailSql <> ";"
        queryFor profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementQuery (L _ q)) -> pure q
                other -> assertFailure ("expected SELECT query: " <> show other)
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "error category" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure ("unexpected FETCH syntax: " <> show parsed)

clickhouseOffsetFetchTests :: TestTree
clickhouseOffsetFetchTests =
    testGroup
        "ClickHouse OFFSET FETCH"
        [ testCase "explicit OFFSET and FETCH keep independent full spans, bounds and suffixes" $ do
            let sql =
                    "SELECT number FROM numbers(5) ORDER BY number OFFSET (SELECT 2) /*skip*/ ROWS "
                        <> "FETCH NEXT 2-1 ROW ONLY SETTINGS max_threads=1;"
            stmt <- parseSingle clickhouseProfile sql
            validateStatementInvariants sql stmt
            q <- asQuery stmt
            L offSp off <- expectJust "written offset" (queryOffset q)
            assertSlice sql offSp "OFFSET (SELECT 2) /*skip*/ ROWS"
            assertSlice sql (locSpan (offsetCount off)) "(SELECT 2)"
            rows <- expectJust "ROW(S) suffix" (offsetRowKeyword off)
            assertSlice sql rows "ROWS"
            L fetchSp fetch <- expectJust "written fetch" (queryFetch q)
            assertSlice sql fetchSp "FETCH NEXT 2-1 ROW ONLY"
            count <- expectJust "required count" (fetchCount fetch)
            assertSlice sql (locSpan count) "2-1"
            assertEqual "no inferred ties" Nothing (fetchWithTies fetch)
            assertEqual "not rewritten as LIMIT" Nothing (queryLimit q)
        , testCase "both OFFSET spellings, standalone FETCH and LIMIT BY are separate productions" $ do
            forM_ [("OFFSET 2", False), ("OFFSET 2 ROW", True), ("OFFSET 2 ROWS", True)] \(tailSql, row) -> do
                q <- queryFor ("SELECT 1 " <> tailSql)
                L _ offset <- expectJust "offset" (queryOffset q)
                assertEqual "suffix presence" row (isJust (offsetRowKeyword offset))
                assertEqual "no FETCH" Nothing (queryFetch q)
            q <- queryFor "SELECT 1 FETCH FIRST 1 ROW ONLY"
            assertEqual "ONLY does not require ORDER BY" Nothing (queryOrderBy q)
            assertBool "FETCH can stand alone" (isJust (queryFetch q))
            ordinary <- queryFor "SELECT number FROM numbers(5) LIMIT 1 OFFSET 2"
            assertBool "legacy global limit" (isJust (queryLimit ordinary))
            assertEqual
                "ordinary offset is unsuffixed"
                Nothing
                (queryOffset ordinary >>= offsetRowKeyword . locValue)
            let combined =
                    "SELECT number FROM numbers(5) ORDER BY number LIMIT 2 BY number FETCH NEXT {n:UInt8} ROWS WITH TIES"
            grouped <- queryFor combined
            assertBool "per-group cap is separate" (isJust (queryLimitBy grouped))
            L _ fetch <- expectJust "global FETCH" (queryFetch grouped)
            token <- expectJust "WITH token" (fetchWithTies fetch)
            assertSlice combined token "WITH"
        , testCase "native-invalid or intentionally unmodeled shapes are not rewritten" $
            forM_
                [ ("SELECT 1 OFFSET 2 FETCH NEXT 1 ROW ONLY", ParseUnexpectedToken, "FETCH")
                , ("SELECT 1 OFFSET 2 ROW ROWS", ParseUnexpectedToken, "ROWS")
                , ("SELECT 1 FETCH FIRST ROW ONLY", ParseUnexpectedToken, "ONLY")
                , ("SELECT 1 FETCH FIRST 2 ONLY", ParseUnexpectedToken, "ONLY")
                , ("SELECT 1 FETCH FIRST NEXT 1 ROW ONLY", ParseUnexpectedToken, "NEXT")
                , ("SELECT 1 FETCH FIRST 1 ROW WITH TIES", ParseUnexpectedToken, "WITH")
                , ("SELECT * FROM (SELECT 1 ORDER BY 1) t FETCH FIRST 1 ROW WITH TIES", ParseUnexpectedToken, "WITH")
                , ("SELECT 1 LIMIT 1 OFFSET 2 ROWS", ParseUnexpectedToken, "ROWS")
                , ("SELECT 1 OFFSET 2 ROWS LIMIT 1", ParseUnexpectedToken, "LIMIT")
                , ("SELECT 1 FETCH FIRST 1 ROW ONLY LIMIT 2", ParseUnexpectedToken, "LIMIT")
                , ("SELECT 1 LIMIT 1 FETCH FIRST 2 ROWS ONLY", ParseUnsupported, "FETCH")
                , ("SELECT 1 LIMIT 2 OFFSET 1 BY 1 FETCH FIRST 2 ROWS ONLY", ParseUnexpectedToken, "FETCH")
                , ("SELECT 1 UNION ALL SELECT 2 FETCH FIRST 1 ROW ONLY", ParseUnsupported, "FETCH FIRST 1 ROW ONLY")
                , ("SELECT 1 OFFSET 1 ROWS UNION ALL SELECT 2", ParseUnsupported, "OFFSET 1 ROWS")
                , ("(SELECT 1) OFFSET 1 ROWS", ParseUnexpectedToken, "OFFSET 1 ROWS")
                ]
                \(sql, kind, token) ->
                    case parseScript clickhouseProfile sql of
                        Left err -> do
                            assertEqual "error kind" kind (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) token
                        Right parsed -> assertFailure (show parsed)
        , testCase "parenthesized arm, a separate outer query, and WITH FILL keep their scopes" $ do
            q <-
                queryFor
                    "(SELECT number FROM numbers(3) ORDER BY number WITH FILL FROM 0 TO 5 FETCH FIRST 4 ROWS ONLY) UNION ALL SELECT 9"
            assertEqual "no compound fetch" Nothing (queryFetch q)
            case locValue (queryBody q) of
                QueryBodySet _ _ (L _ (QueryBodyParen (L _ inner))) _ -> do
                    assertBool "inner fill" (queryHasOrderFill inner)
                    assertBool "inner cap" (isJust (queryFetch inner))
                other -> assertFailure (show other)
            derived <-
                queryFor
                    "SELECT * FROM (SELECT number FROM numbers(5) ORDER BY number OFFSET 2 ROWS FETCH NEXT 1 ROW ONLY) p"
            assertEqual "no outer offset" Nothing (queryOffset derived)
            assertEqual "no outer fetch" Nothing (queryFetch derived)
        ]
    where
        queryFor sql = parseSingle clickhouseProfile sql >>= asQuery
        asQuery (L _ (StatementQuery (L _ q))) = pure q
        asQuery other = assertFailure (show other)

duckdbLimitPercentTests :: TestTree
duckdbLimitPercentTests =
    testGroup
        "DuckDB percentage LIMIT"
        [ testCase "symbol and keyword forms keep their separate operand and clause spans"
            $ forM_
                [ ("SELECT 1 LIMIT 20%;", "20", "20%", False)
                , ("SELECT 1 LIMIT 20.5 PERCENT OFFSET 1;", "20.5", "20.5 PERCENT", True)
                , ("SELECT 1 OFFSET 1 LIMIT (2 + 18)%;", "(2 + 18)", "(2 + 18)%", True)
                ]
            $ \(sql, operand, clause, hasOffset) -> do
                (q, L sp lim) <- queryLimitOf duckdbProfile sql
                assertEqual "percentage" LimitPercent (limitMode lim)
                assertEqual "OFFSET stays separate" hasOffset (isJust (queryOffset q))
                assertSlice sql sp clause
                assertSlice sql (locSpan (limitFirst lim)) operand
        , testCase "interior modulo is not a percentage suffix" $
            forM_ [("SELECT 1 LIMIT 42 % 10;", False), ("SELECT 1 LIMIT 42 % 10 %;", True)] $
                \(sql, isPercent) -> do
                    (_, L _ lim) <- queryLimitOf duckdbProfile sql
                    assertEqual "suffix status" isPercent (limitMode lim == LimitPercent)
                    case locValue (limitFirst lim) of
                        ExprBinary OpMod _ _ -> pure ()
                        other -> assertFailure ("expected modulo, got " <> show other)
        , testCase "reject invalid percentage forms and don't route other dialects through DuckDB"
            $ forM_
                [ (duckdbProfile, "SELECT 1 LIMIT (20) PERCENT;", "PERCENT")
                , -- DuckDB reads decimal 0 first; the following identifier is the unexpected token.
                  (duckdbProfile, "SELECT 1 LIMIT 0x14 PERCENT;", "x14")
                , (duckdbProfile, "SELECT 1 LIMIT 0b10100%;", "b10100")
                , (duckdbProfile, "SELECT 1 LIMIT 2 + 18%;", "")
                , (duckdbProfile, "SELECT 1 LIMIT ALL%;", "%")
                , (duckdbProfile, "SELECT 1 LIMIT (20%);", ")")
                , (postgresqlProfile, "SELECT 1 LIMIT 20 PERCENT;", "PERCENT")
                , (postgresqlProfile, "SELECT 1 LIMIT 20%;", "")
                ]
            $ \(profile, sql, token) -> case parseScript profile sql of
                Left err
                    | BS.null token ->
                        let end = BS.length sql - 1 in assertEqual "unexpected end" (ByteSpan end end) (parseErrorSpan err)
                    | otherwise -> assertSlice sql (parseErrorSpan err) token
                Right parsed -> assertFailure ("unexpected percentage LIMIT: " <> show parsed)
        ]
    where
        queryLimitOf profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementQuery (L _ q)) -> (q,) <$> expectJust "query LIMIT" (queryLimit q)
                other -> assertFailure (show other)

duckdbFilterTests :: TestTree
duckdbFilterTests =
    testGroup
        "DuckDB FILTER predicate"
        [ testCase "optional WHERE shares the same predicate AST and retains the window tail" $
            forM_ ["", "WHERE "] $ \whereWord -> do
                let call = "sum(i) FILTER(" <> whereWord <> "p > 0) OVER (ORDER BY i)"
                    sql = "SELECT " <> call <> " FROM t;"
                e <- singleSelectExpr duckdbProfile sql
                assertSlice sql (locSpan e) call
                case locValue e of
                    ExprCall (L _ fn)
                        | Just (L predicateSp (ExprBinary OpGt _ _)) <- functionFilter fn
                        , Just (WindowRefSpec _) <- functionOver fn ->
                            assertSlice sql predicateSp "p > 0"
                    other -> assertFailure (show other)
        , testCase "quoted WHERE parses as a predicate expression" $ do
            let sql = "SELECT count(*) FILTER(\"where\") FROM t;"
            e <- singleSelectExpr duckdbProfile sql
            case locValue e of
                ExprCall (L _ fn)
                    | Just (L predicateSp _) <- functionFilter fn ->
                        assertSlice sql predicateSp "\"where\""
                other -> assertFailure (show other)
        , testCase "missing predicate, extra arguments and missing parentheses report syntax errors"
            $ forM_
                [ ("SELECT count(*) FILTER();", ")")
                , ("SELECT count(*) FILTER(WHERE);", ")")
                , ("SELECT count(*) FILTER(p,q);", ",")
                , ("SELECT count(*) FILTER p;", "p")
                ]
            $ \(sql, at) -> reject duckdbProfile sql ParseUnexpectedToken at
        , testCase "PostgreSQL and SQLite still require WHERE; MySQL does not gain FILTER" $ do
            forM_ [postgresqlProfile, sqliteProfile] $ \profile -> do
                _ <- singleSelectExpr profile "SELECT count(*) FILTER(WHERE p) FROM t;"
                reject profile "SELECT count(*) FILTER(p) FROM t;" ParseUnexpectedToken "p"
            reject mysqlProfile "SELECT count(*) FILTER(WHERE p) FROM t;" ParseUnsupported "FILTER"
        ]
    where
        reject profile sql kind at = case parseScript profile sql of
            Left err -> do
                assertEqual "error kind" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) at
            Right parsed -> assertFailure ("unexpected FILTER: " <> show parsed)

mysqlTableModifierTests :: TestTree
mysqlTableModifierTests =
    testGroup
        "MySQL-family table modifiers AST"
        [ testGroup
            (show (dialectId profile))
            [ testCase "partition, alias and scoped hints have independent exact spans" $ do
                let sql =
                        "SELECT a.i FROM t PARTITION(p0,`archive`) AS a "
                            <> "USE KEY FOR JOIN(ix) IGNORE INDEX FOR ORDER BY(ix);"
                ref <- expectSingleFromRef =<< parseSelect profile sql
                L sp partitions <- expectJust "typed partition selection" (tableRefMySQLPartitions ref)
                assertSlice sql sp "PARTITION(p0,`archive`)"
                assertEqual "partition names" ["p0", "`archive`"] (map (namePartRaw . locValue) partitions)
                L aliasSpan _ <- expectJust "table alias" (tableRefAlias ref)
                assertSlice sql aliasSpan "a"
                case tableRefMySQLIndexHints ref of
                    [useHint, ignoreHint] -> do
                        checkHint sql useHint MySQLUseIndex MySQLIndexJoin "USE KEY FOR JOIN(ix)" "FOR JOIN" ["ix"]
                        checkHint
                            sql
                            ignoreHint
                            MySQLIgnoreIndex
                            MySQLIndexOrder
                            "IGNORE INDEX FOR ORDER BY(ix)"
                            "FOR ORDER BY"
                            ["ix"]
                    other -> assertFailure ("unexpected hints: " <> show other)
                validateStatementInvariants sql =<< parseSingle profile sql
            , testCase "USE may be empty; joined named inputs allow FORCE with PRIMARY" $ do
                let sql = "SELECT t.i FROM t USE INDEX() JOIN p PARTITION(p0) FORCE KEY FOR GROUP BY(PRIMARY) USING(i);"
                ref <- expectSingleFromRef =<< parseSelect profile sql
                assertEqual
                    "empty USE is meaningful"
                    [MySQLIndexHint MySQLUseIndex Nothing []]
                    (map locValue (tableRefMySQLIndexHints ref))
                case tableRefJoins ref of
                    [L _ clause] -> case joinRightInput clause of
                        JoinOutputTable (L _ rhs) -> case tableRefMySQLIndexHints rhs of
                            [hint] ->
                                checkHint
                                    sql
                                    hint
                                    MySQLForceIndex
                                    MySQLIndexGroup
                                    "FORCE KEY FOR GROUP BY(PRIMARY)"
                                    "FOR GROUP BY"
                                    ["PRIMARY"]
                            other -> assertFailure (show other)
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
            , testCase "commits to modifier placement and required lists"
                $ forM_
                    [ ("SELECT * FROM t PARTITION();", ")")
                    , ("SELECT * FROM t FORCE INDEX();", ")")
                    , ("SELECT * FROM t IGNORE KEY();", ")")
                    , ("SELECT * FROM (SELECT 1) q USE INDEX(i);", "USE")
                    , ("SELECT * FROM (SELECT 1) PARTITION(p0);", "PARTITION")
                    , ("SELECT * FROM t USE KEY FOR WHERE(i);", "WHERE")
                    ]
                $ \(sql, token) ->
                    case parseScript profile sql of
                        Left err -> do
                            assertEqual "committed syntax error" ParseUnexpectedToken (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) token
                        Right accepted -> assertFailure (show accepted)
            , testCase "quoted alias and unmodified sibling remain ordinary names" $ do
                ref <- expectSingleFromRef =<< parseSelect profile "SELECT * FROM t AS `USE`;"
                assertBool "quoted alias is not a hint" (not (tableRefHasMySQLModifiers ref))
            ]
        | profile <- [mysqlProfile, mariadbProfile]
        ]
    where
        checkHint sql (L sp hint) action scope raw scopeRaw names = do
            assertSlice sql sp raw
            assertEqual "action" action (mysqlIndexAction hint)
            L scopeSpan actualScope <- expectJust "written scope" (mysqlIndexHintScope hint)
            assertSlice sql scopeSpan scopeRaw
            assertEqual "scope" scope actualScope
            assertEqual "index names" names (map (namePartRaw . locValue) (mysqlIndexHintNames hint))

postgresLateralSourceTests :: TestTree
postgresLateralSourceTests =
    testGroup
        "PostgreSQL LATERAL source"
        [ testCase "reject named, grouped, ONLY, or bare VALUES sources at the invalid input" $
            forM_
                [ ("SELECT * FROM LATERAL t;", "t")
                , ("SELECT * FROM LATERAL public.t AS named;", "public.t")
                , ("WITH x AS (SELECT 1) SELECT * FROM LATERAL x;", "x")
                , ("SELECT * FROM LATERAL ONLY t;", "ONLY")
                , ("SELECT * FROM LATERAL (t);", "t")
                , ("SELECT * FROM LATERAL (t CROSS JOIN u) AS q;", "t")
                , ("SELECT * FROM LATERAL VALUES (1) AS q(n);", "VALUES")
                , ("SELECT * FROM LATERAL t TABLESAMPLE SYSTEM (100);", "t")
                , ("SELECT * FROM LATERAL generate_series(1,1) TABLESAMPLE SYSTEM (100);", "TABLESAMPLE")
                , ("UPDATE u SET n=3 FROM LATERAL t;", "t")
                ]
                \(sql, token) -> case parseScript postgresqlProfile sql of
                    Left err -> do
                        assertEqual "not a dialect-wide unsupported feature" ParseUnexpectedToken (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) token
                    Right parsed -> assertFailure (show parsed)
        , testCase "nested queries, VALUES, TABLE and table functions are still valid" $
            forM_
                [ ("((SELECT 1))", isQuery)
                , ("(VALUES (1))", isQuery)
                , ("(TABLE t)", isQuery)
                , ("pg_catalog.generate_series(1,2)", isFunction)
                , ("ROWS FROM (generate_series(1,2))", isRowsFrom)
                , ("JSON_TABLE('[7]', '$[*]' COLUMNS (j int PATH '$'))", isSpecial)
                , ("XMLTABLE('/r' PASSING '<r>7</r>' COLUMNS j int PATH '.')", isSpecial)
                ]
                \(source, correctShape) -> do
                    let sql = "SELECT * FROM LATERAL " <> source <> " AS q;"
                    ref <- expectSingleFromRef =<< parseSelect postgresqlProfile sql
                    case tableRefSource ref of
                        L sp (TableSourceLateral (L operandSpan operand)) -> do
                            assertSlice sql sp ("LATERAL " <> source)
                            assertSlice sql operandSpan source
                            assertBool "exact source family" (correctShape operand)
                            assertBool "outer alias survived" (isJust (tableRefAlias ref))
                        other -> assertFailure (show other)
                    validateStatementInvariants sql =<< parseSingle postgresqlProfile sql
        , testCase "ordinary PostgreSQL relation clauses and other LATERAL profiles keep their grammar" $ do
            let plainOnly = "SELECT * FROM ONLY t;"
                plainSample = "SELECT * FROM t TABLESAMPLE SYSTEM (100);"
            forM_ [plainOnly, plainSample, "SELECT * FROM (t CROSS JOIN u) AS q;"] \sql ->
                validateStatementInvariants sql =<< parseSingle postgresqlProfile sql
            let my = "SELECT * FROM LATERAL (SELECT 1 AS n) u;"
            validateStatementInvariants my =<< parseSingle mysqlProfile my
            let duck = "SELECT * FROM LATERAL range(2) u(n);"
            ref <- expectSingleFromRef =<< parseSelect duckdbProfile duck
            case locValue (tableRefSource ref) of
                TableSourceLateral (L _ (TableSourceFunction _)) -> pure ()
                other -> assertFailure (show other)
        ]
    where
        isQuery (TableSourceSubquery _) = True
        isQuery _ = False
        isFunction (TableSourceFunction _) = True
        isFunction _ = False
        isRowsFrom (TableSourceRowsFrom _) = True
        isRowsFrom _ = False
        isSpecial (TableSourceSpecialFunc _ _) = True
        isSpecial _ = False

postgresRowsFromTests :: TestTree
postgresRowsFromTests =
    testGroup
        "PostgreSQL ROWS FROM AST"
        [ testCase "one lateral input with located children, record attributes and group ordinality" $ do
            let group = "ROWS FROM (json_to_record('{}') AS (v text COLLATE \"C\"),generate_series(1,2))"
                sql = "SELECT * FROM LATERAL " <> group <> " WITH ORDINALITY AS r(v,n,o);"
            ref <- expectSingleFromRef =<< parseSelect postgresqlProfile sql
            case tableRefSource ref of
                L lateral (TableSourceLateral (L span0 (TableSourceRowsFrom (headItem :| [tailItem])))) -> do
                    assertSlice sql lateral ("LATERAL " <> group)
                    assertSlice sql span0 group
                    assertSlice sql (locSpan (rowsFromCall (locValue headItem))) "json_to_record('{}')"
                    L defSpan (L columnSpan def :| []) <-
                        expectJust "child record definition" (rowsFromDefinition (locValue headItem))
                    assertSlice sql defSpan "AS (v text COLLATE \"C\")"
                    assertSlice sql columnSpan "v text COLLATE \"C\""
                    assertSlice sql (locSpan (functionRecordColumnType def)) "text"
                    L collateSpan _ <- expectJust "written collation" (functionRecordColumnCollation def)
                    assertSlice sql collateSpan "\"C\""
                    assertSlice sql (locSpan tailItem) "generate_series(1,2)"
                other -> assertFailure (show other)
            assertEqual "no outer RECORD list" Nothing (tableRefRowsFromDefinition ref)
            ordSpan <- expectJust "shared ordinality" (tableRefOrdinality ref)
            assertSlice sql ordSpan "WITH ORDINALITY"
            L aliasSpan alias <- expectJust "one group alias" (tableRefAlias ref)
            assertSlice sql aliasSpan "r(v,n,o)"
            assertEqual
                "alias names, not record attributes"
                ["v", "n", "o"]
                (map (namePartRaw . locValue) (aliasColumns alias))
            validateStatementInvariants sql =<< parseSingle postgresqlProfile sql
        , testCase "one child can use an outer record definition with or without a name" $
            forM_ [(" AS (v integer)", Nothing), (" AS r(v integer)", Just "r"), (" r(v integer)", Just "r")] $ \(suffix, expectedAlias) -> do
                let sql = "SELECT * FROM ROWS FROM (json_to_record('{}'))" <> suffix <> ";"
                ref <- expectSingleFromRef =<< parseSelect postgresqlProfile sql
                L defSpan (L _ def :| []) <- expectJust "outer record definition" (tableRefRowsFromDefinition ref)
                assertSlice sql defSpan "(v integer)"
                assertSlice sql (locSpan (functionRecordColumnType def)) "integer"
                assertEqual
                    "only optional relation name on alias node"
                    expectedAlias
                    (namePartRaw . locValue . aliasName . locValue <$> tableRefAlias ref)
                validateStatementInvariants sql =<< parseSingle postgresqlProfile sql
        , testCase "commits at ROWS FROM and rejects invalid list and suffix boundaries"
            $ forM_
                [ ("SELECT * FROM ROWS FROM ();", ")")
                , ("SELECT * FROM ROWS FROM (f(1),);", ")")
                , ("SELECT * FROM ROWS FROM (f(1) + 1);", "+")
                , ("SELECT * FROM ROWS FROM (f(1) OVER ());", "OVER")
                , ("SELECT * FROM ROWS FROM (f(1) WITH ORDINALITY);", "WITH")
                , ("SELECT * FROM ROWS FROM (SELECT(1));", "SELECT")
                , ("SELECT * FROM ROWS FROM (f()) AS SELECT;", "SELECT")
                , ("SELECT * FROM ROWS FROM (f() AS (SELECT int));", "SELECT")
                , ("SELECT * FROM ROWS FROM (f() (b int));", "(")
                , ("SELECT * FROM ROWS FROM (f() AS (a int)) r(b int);", "b int")
                , ("SELECT * FROM ROWS FROM (f(), g()) AS r(b int);", "b int")
                , ("SELECT * FROM ROWS FROM (f()) WITH ORDINALITY AS (b int);", "b int")
                ]
            $ \(sql, token) -> reject postgresqlProfile sql ParseUnexpectedToken token
        , testCase "other profiles and the unquoted table name rows remain distinct" $ do
            reject sqliteProfile "SELECT * FROM ROWS FROM (f());" ParseUnsupported "ROWS"
            forM_ [postgresqlProfile, sqliteProfile] $ \profile -> do
                ref <- expectSingleFromRef =<< parseSelect profile "SELECT rows.n FROM rows;"
                case locValue (tableRefSource ref) of
                    TableSourceName name -> assertSlice "SELECT rows.n FROM rows;" (locSpan name) "rows"
                    other -> assertFailure (show other)
        ]
    where
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual "diagnostic class" kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right parsed -> assertFailure (show parsed)

mariadbCycleRestrictTests :: TestTree
mariadbCycleRestrictTests =
    testGroup
        "MariaDB CYCLE RESTRICT AST"
        [ testCase "keys and whole-clause span end before the next CTE" $ do
            let sql =
                    "WITH RECURSIVE r(n,k) AS (SELECT 1,2 UNION ALL SELECT n+1,k FROM r WHERE n<3) "
                        <> "CYCLE n,`k` RESTRICT, a(x) AS (SELECT n FROM r) CYCLE x RESTRICT SELECT x FROM a;"
            withClause <- getWith mariadbProfile sql
            assertBool "WITH RECURSIVE is written" (withRecursive withClause)
            case withCtes withClause of
                [L first a, L _ b] -> do
                    L cycleSpan (MariaDBCteCycleRestrict (n :| [k])) <- expectJust "first cycle" (cteCycle a)
                    assertSlice sql cycleSpan "CYCLE n,`k` RESTRICT"
                    assertSlice sql (locSpan n) "n"
                    assertSlice sql (locSpan k) "`k`"
                    assertSlice
                        sql
                        first
                        "r(n,k) AS (SELECT 1,2 UNION ALL SELECT n+1,k FROM r WHERE n<3) CYCLE n,`k` RESTRICT"
                    L second (MariaDBCteCycleRestrict (_ :| [])) <- expectJust "second cycle" (cteCycle b)
                    assertSlice sql second "CYCLE x RESTRICT"
                other -> assertFailure (show other)
            validateStatementInvariants sql =<< parseSingle mariadbProfile sql
        , testCase "outer keyword is required but a particular item needs no self-reference" $ do
            _ <-
                getWith
                    mariadbProfile
                    "WITH RECURSIVE r(cycle) AS (SELECT 1) CYCLE cycle RESTRICT SELECT cycle FROM r;"
            reject
                mariadbProfile
                "WITH r(n) AS (SELECT 1) CYCLE n RESTRICT SELECT n FROM r;"
                ParseUnexpectedToken
                "CYCLE"
        , testCase "nonempty identifiers, not expressions, and a mandatory RESTRICT"
            $ forM_
                [ ("(n) RESTRICT", "(")
                , ("r.n RESTRICT", ".")
                , ("n+1 RESTRICT", "+")
                , ("RESTRICT", "RESTRICT")
                , ("n, RESTRICT", "RESTRICT")
                , ("n", "SELECT")
                , ("n SET mark USING path", "SET")
                ]
            $ \(tailSql, token) ->
                reject mariadbProfile (statement ("CYCLE " <> tailSql)) ParseUnexpectedToken token
        , testCase "MariaDB's cycle list is not PostgreSQL SEARCH or mark/path CYCLE" $ do
            reject
                mariadbProfile
                (statement "SEARCH DEPTH FIRST BY n SET seq")
                ParseUnsupported
                "SEARCH"
            reject mysqlProfile (statement "CYCLE n RESTRICT") ParseUnsupported "CYCLE"
            reject postgresqlProfile (statement "CYCLE n RESTRICT") ParseUnexpectedToken "RESTRICT"
            let phase = "SEARCH DEPTH FIRST BY n SET seq CYCLE n SET mark TO 1 DEFAULT 0 USING path"
                sql = statement phase
            withClause <- getWith postgresqlProfile sql
            case withCtes withClause of
                [L _ cte] -> do
                    L sp (PostgreSQLCteCycle [_] _ (Just (_, _)) _) <- expectJust "PostgreSQL CYCLE" (cteCycle cte)
                    assertSlice sql sp "CYCLE n SET mark TO 1 DEFAULT 0 USING path"
                    L searchSpan _ <- expectJust "PostgreSQL SEARCH" (cteSearch cte)
                    assertSlice sql searchSpan "SEARCH DEPTH FIRST BY n SET seq"
                other -> assertFailure (show other)
        ]
    where
        statement cycleSql =
            "WITH RECURSIVE r(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM r WHERE n<3) "
                <> cycleSql
                <> " SELECT n FROM r;"
        getWith profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementQuery (L _ q)) -> locValue <$> expectJust "WITH" (queryWith q)
                other -> assertFailure (show other)
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual ("classification for " <> BSC.unpack sql) kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right result -> assertFailure ("unexpected acceptance: " <> BSC.unpack sql <> show result)

intervalContractTests :: TestTree
intervalContractTests =
    testGroup
        "INTERVAL dispatch contract"
        ( [ testCase "PostgreSQL keeps range literals and their identifier neighbors" $ do
                checkInterval postgresqlProfile "INTERVAL '1' DAY TO SECOND" "'1'" (Just "DAY")
                expectColumn postgresqlProfile
                reject postgresqlProfile "SELECT INTERVAL '1' DAY TO 7;" "7"
          , testCase "PostgreSQL INTERVAL prefix retains the typed precision and full literal span" $ do
                forM_
                    [ ("0", 0, "'1.234'")
                    , ("02", 2, "E'1.234'")
                    , ("0x2", 2, "$p$1.234$p$")
                    , ("0b10", 2, "U&'1!002E234' UESCAPE '!'")
                    , ("7", 7, "'1.234567'")
                    , ("2147483647", 2147483647, "'1'")
                    ]
                    \(digits, value, string) -> do
                        let body = "INTERVAL /* precision */ (" <> digits <> ")" <> string
                            sql = "SELECT " <> body <> " AS day;"
                        L exprSpan (ExprInterval literal (IntervalPrefixPrecision (L precisionSpan actual))) <-
                            singleSelectExpr postgresqlProfile sql
                        assertEqual "written precision, not clamped by Occam" value actual
                        assertSlice sql exprSpan body
                        assertSlice sql precisionSpan digits
                        assertSlice sql (locSpan literal) string
          , testCase "PostgreSQL INTERVAL prefix commits to ICONST and SCONST" $ do
                forM_
                    [ ("INTERVAL(+2) '1'", "+")
                    , ("INTERVAL(-2) '1'", "-")
                    , ("INTERVAL(2.0) '1'", "2.0")
                    , ("INTERVAL(2e0) '1'", "2e0")
                    , ("INTERVAL(2147483648) '1'", "2147483648")
                    , ("INTERVAL(0x80000000) '1'", "0x80000000")
                    , ("INTERVAL(2+1) '1'", "+")
                    , ("INTERVAL(2,3) '1'", ",")
                    , ("INTERVAL() '1'", ")")
                    , ("INTERVAL(n) '1'", "n")
                    , ("INTERVAL(2) 1", "1")
                    , ("INTERVAL(2) B'10'", "B'10'")
                    , ("INTERVAL(2) '1' DAY TO SECOND", "DAY")
                    , ("INTERVAL(2) FROM t", "FROM")
                    ]
                    \(body, token) -> reject postgresqlProfile ("SELECT " <> body <> ";") token
          , testCase "PostgreSQL INTERVAL prefix does not steal quoted calls, types, suffixes, or labels" $ do
                forM_ ["\"interval\"", "public.interval"] \name -> do
                    L _ (ExprCall (L _ call)) <-
                        singleSelectExpr postgresqlProfile ("SELECT " <> name <> "(2);")
                    assertSlice ("SELECT " <> name <> "(2);") (locSpan (functionName call)) name
                forM_ ["CAST('1.234' AS interval(2))", "'1.234'::interval(2)"] \body -> do
                    let sql = "SELECT " <> body <> ";"
                    L _ (ExprCast _ _ (L typeSpan ty)) <- singleSelectExpr postgresqlProfile sql
                    assertSlice sql typeSpan "interval(2)"
                    assertEqual "type argument preserved by existing type parser" 1 (length (typeNameArgs ty))
                checkInterval postgresqlProfile "INTERVAL '1.234' SECOND(2)" "'1.234'" (Just "SECOND")
                L _ (ExprInterval _ (IntervalPrefixPrecision _)) <-
                    singleSelectExpr postgresqlProfile "SELECT INTERVAL(2) '1.234' \"day\";"
                pure ()
          , testCase "DuckDB parentheses denote a cast operand, not a function call" $ do
                checkInterval duckdbProfile "INTERVAL (1+2) DAY" "(1+2)" (Just "DAY")
                checkInterval duckdbProfile "interval('1 day')" "('1 day')" Nothing
                let sql = "SELECT INTERVAL ((SELECT 1)) DAY;"
                L
                    intervalSpan
                    (ExprInterval (L valueSpan (ExprParen (L subSpan (ExprSubquery _)))) (IntervalUnit unit)) <-
                    singleSelectExpr duckdbProfile sql
                assertSlice sql intervalSpan "INTERVAL ((SELECT 1)) DAY"
                assertSlice sql valueSpan "((SELECT 1))"
                assertSlice sql subSpan "(SELECT 1)"
                assertSlice sql (locSpan unit) "DAY"
                reject duckdbProfile "SELECT INTERVAL (SELECT 1) DAY;" "SELECT"
                expectColumn duckdbProfile
                L _ (ExprBinary OpSub (L sp (ExprColumn _)) _) <-
                    singleSelectExpr duckdbProfile "SELECT interval - 1 FROM t;"
                assertSlice "SELECT interval - 1 FROM t;" sp "interval"
                reject duckdbProfile "SELECT INTERVAL(1,2);" ","
                reject duckdbProfile "SELECT INTERVAL (1+) DAY;" ")"
                reject duckdbProfile "SELECT INTERVAL '1' DAY TO 7;" "7"
          , testCase "ClickHouse commits only when a temporal prefix is distinguishable" $ do
                checkInterval clickhouseProfile "INTERVAL (1+2) DAY" "(1+2)" (Just "DAY")
                checkInterval clickhouseProfile "INTERVAL -1 DAY" "-1" (Just "DAY")
                checkInterval clickhouseProfile "INTERVAL n DAY" "n" (Just "DAY")
                checkInterval clickhouseProfile "INTERVAL '1 day'" "'1 day'" Nothing
                expectColumn clickhouseProfile
                L _ (ExprBinary OpSub (L sp (ExprColumn _)) _) <-
                    singleSelectExpr clickhouseProfile "SELECT interval - 1 FROM day;"
                assertSlice "SELECT interval - 1 FROM day;" sp "interval"
                L _ (ExprCall (L _ fn)) <- singleSelectExpr clickhouseProfile "SELECT interval(2);"
                assertEqual "ordinary function application, not interval conversion" 1 (length (functionArgs fn))
                reject clickhouseProfile "SELECT INTERVAL 1 DYA;" "DYA"
                reject clickhouseProfile "SELECT INTERVAL (1+) DAY;" ")"
          , testCase "ClickHouse INTERVAL unit follows a postfix cast of the value" $ do
                forM_ ["Int32", "Nullable(Int32)"] $ \ty -> do
                    let body = "INTERVAL (1)::" <> ty <> " DAY"
                        sql = "SELECT " <> body <> ";"
                    L
                        sp
                        ( ExprInterval
                                (L valueSpan (ExprCast CastDoubleColon (L leftSpan (ExprParen _)) castType))
                                (IntervalUnit unit)
                            ) <-
                        singleSelectExpr clickhouseProfile sql
                    assertSlice sql sp body
                    assertSlice sql valueSpan ("(1)::" <> ty)
                    assertSlice sql leftSpan "(1)"
                    assertSlice sql (locSpan castType) ty
                    assertSlice sql (locSpan unit) "DAY"
                L _ (ExprCast CastDoubleColon (L _ (ExprCall _)) _) <-
                    singleSelectExpr clickhouseProfile "SELECT interval(1)::Int32;"
                L _ (ExprCast CastDoubleColon (L _ (ExprColumn _)) _) <-
                    singleSelectExpr clickhouseProfile "SELECT interval::Int32 FROM t;"
                reject clickhouseProfile "SELECT INTERVAL (1+)::Int32 DAY;" ")"
          , testCase "ClickHouse reads the full operand before consuming a unit" $ do
                forM_
                    [ ("n + 1", "DD")
                    , ("abs(-2)+1", "SQL_TSI_DAY")
                    , ("a[2]", "DAYS")
                    , ("t.2", "SQL_TSI_SECOND")
                    , ("n::Int64 + 1", "DAY")
                    , ("abs(a[idx] + n::Int32) + 1", "HH")
                    , ("'1'::Int64 + 2", "DAY")
                    , ("INTERVAL 1 DAY", "DAY")
                    ]
                    \(operand, unit) ->
                        checkInterval clickhouseProfile ("INTERVAL " <> operand <> " " <> unit) operand (Just unit)
                let sql = "SELECT INTERVAL abs(a[idx] + n::Int32) + 1 DD + 2 FROM src;"
                L
                    _
                    ( ExprBinary
                            OpAdd
                            (L intervalSpan (ExprInterval (L operandSpan (ExprBinary OpAdd _ _)) (IntervalUnit unit)))
                            _
                        ) <-
                    singleSelectExpr clickhouseProfile sql
                assertSlice sql intervalSpan "INTERVAL abs(a[idx] + n::Int32) + 1 DD"
                assertSlice sql operandSpan "abs(a[idx] + n::Int32) + 1"
                assertSlice sql (locSpan unit) "DD"
                validateStatementInvariants sql =<< parseSingle clickhouseProfile sql
          , testCase "ClickHouse INTERVAL aliases do not steal projection or window syntax" $ do
                forM_
                    [ "SELECT interval + 1 AS day FROM src;"
                    , "SELECT interval + 1 AS day FROM src WINDOW w AS (ORDER BY n);"
                    ]
                    \sql -> do
                        L _ (ExprBinary OpAdd (L sp (ExprColumn _)) _) <- singleSelectExpr clickhouseProfile sql
                        assertSlice sql sp "interval"
                let plain = "SELECT interval AS ordinary FROM src;"
                L sp (ExprColumn _) <- singleSelectExpr clickhouseProfile plain
                assertSlice plain sp "interval"
                L _ (ExprCall (L _ fn)) <-
                    singleSelectExpr clickhouseProfile "SELECT interval(1) AS day FROM src;"
                assertEqual "the ordinary call keeps its argument" 1 (length (functionArgs fn))
                validateStatementInvariants "SELECT interval n FROM src;"
                    =<< parseSingle clickhouseProfile "SELECT interval n FROM src;"
          , testCase "ClickHouse INTERVAL units differ from EXTRACT fields" $ do
                forM_ ["DECADE", "DECADES", "CENTURY", "CENTURIES", "MILLENNIUM", "MILLENNIA"] \unit ->
                    forM_ ["1", "'1'", "n + 1", "a[2]"] \operand ->
                        reject clickhouseProfile ("SELECT INTERVAL " <> operand <> " " <> unit <> ";") unit
                forM_ ["DECADE", "CENTURY", "MILLENNIUM"] \unit -> do
                    let sql = "SELECT EXTRACT(" <> unit <> " FROM toDate('2026-01-02'));"
                    validateStatementInvariants sql =<< parseSingle clickhouseProfile sql
                reject mysqlProfile "SELECT DATE_ADD('2026-01-01', INTERVAL 1 DD);" "DD"
          , testCase "SQLite keeps INTERVAL as an ordinary identifier" $
                expectColumn sqliteProfile
          ]
            ++ map family [mysqlProfile, mariadbProfile]
        )
    where
        checkInterval profile body operand unit = do
            let sql = "SELECT " <> body <> ";"
            singleSelectExpr profile sql >>= \case
                L sp (ExprInterval inner modifier) -> do
                    assertSlice sql sp body
                    assertSlice sql (locSpan inner) operand
                    case modifier of
                        IntervalUnqualified -> assertEqual "no unit" unit Nothing
                        IntervalUnit (L unitSpan rawUnit) -> do
                            assertEqual "unit as written" unit (Just rawUnit)
                            assertSlice sql unitSpan rawUnit
                        other -> assertFailure (show other)
                other -> assertFailure (BSC.unpack sql <> ": expected interval AST, got " <> show other)
        family profile = testCase (show (dialectId profile) <> " distinguishes lookup calls from date arithmetic") $ do
            let sql = "SELECT '2025-01-01' + INTERVAL (1+2) DAY;"
            L _ (ExprBinary OpAdd _ (L sp (ExprInterval inner (IntervalUnit unit)))) <-
                singleSelectExpr profile sql
            assertSlice sql sp "INTERVAL (1+2) DAY"
            assertSlice sql (locSpan inner) "(1+2)"
            assertSlice sql (locSpan unit) "DAY"
            L _ (ExprCall (L _ fn)) <- singleSelectExpr profile "SELECT INTERVAL(2,1,3);"
            assertEqual "lookup function needs its own argument production" 3 (length (functionArgs fn))
            let query = "(SELECT n FROM t ORDER BY a, b LIMIT 1)"
                call u = "SELECT DATE_ADD('2025-01-01', INTERVAL " <> query <> " " <> u <> ");"
            L _ (ExprCall (L _ dateAdd)) <- singleSelectExpr profile (call "DAY")
            case functionArgs dateAdd of
                [ _
                    , L
                        _
                        (FunctionArgExpr (L valueSpan (ExprInterval (L querySpan (ExprSubquery (L _ q))) (IntervalUnit u))))
                    ] -> do
                        assertSlice (call "DAY") valueSpan ("INTERVAL " <> query <> " DAY")
                        assertSlice (call "DAY") querySpan query
                        assertSlice (call "DAY") (locSpan u) "DAY"
                        assertEqual "both ORDER BY keys are inside the scalar query" 2 (length (queryOrderingItems q))
                other -> assertFailure ("expected a scalar interval value, got " <> show other)
            let lookupCall = "SELECT INTERVAL((SELECT min(n) FROM t),1,3);"
            L _ (ExprCall (L _ lookupFn)) <- singleSelectExpr profile lookupCall
            case functionArgs lookupFn of
                [L _ (FunctionArgExpr (L querySpan (ExprSubquery _))), _, _] ->
                    assertSlice lookupCall querySpan "(SELECT min(n) FROM t)"
                other -> assertFailure ("expected three lookup arguments, got " <> show other)
            reject profile (call "DYA") "DYA"
            reject profile "SELECT DATE_ADD('2025-01-01', INTERVAL 1 DYA);" "DYA"
            reject profile "SELECT DATE_ADD('2025-01-01', INTERVAL (1+) DAY);" ")"
        expectColumn profile = do
            let sql = "SELECT interval FROM day;"
            L sp (ExprColumn _) <- singleSelectExpr profile sql
            assertSlice sql sp "interval"
        reject profile sql token =
            case parseScript profile sql of
                Left err -> do
                    assertEqual "syntax failure is not an unsupported feature" ParseUnexpectedToken (parseErrorKind err)
                    assertSlice sql (parseErrorSpan err) token
                Right ok -> assertFailure (show ok)

mariadbDeleteHistoryTests :: TestTree
mariadbDeleteHistoryTests =
    testGroup
        "MariaDB DELETE HISTORY AST"
        [ testCase "timestamp cutoff, alias, and spans are distinct" $ do
            let pointSql = "TIMESTAMP '2025-01-01 00:00:15'"
                cutoff = "BEFORE SYSTEM_TIME " <> pointSql
                sql = "DELETE HISTORY FROM h AS keep " <> cutoff <> ";"
            del <- history sql
            assertSlice sql (locSpan (deleteHistoryTable del)) "h"
            L aliasSpan _ <- expectJust "target alias" (deleteHistoryAlias del)
            assertSlice sql aliasSpan "keep"
            L cutoffSpan point <- expectJust "cutoff" (deleteHistoryBefore del)
            assertSlice sql cutoffSpan cutoff
            L unitSpan SystemTimeTimestamp <- expectJust "timestamp unit" (systemTimeUnit point)
            assertSlice sql unitSpan "TIMESTAMP"
            assertSlice sql (locSpan (systemTimeExpr point)) "'2025-01-01 00:00:15'"
        , testCase "no cutoff, leading WITH, and TRANSACTION use the same history AST" $ do
            plain <- history "DELETE HISTORY FROM h;"
            assertEqual "absence of cutoff means all old versions" Nothing (deleteHistoryBefore plain)
            let sql =
                    "WITH clock AS (SELECT 7 AS x) DELETE HISTORY FROM h BEFORE SYSTEM_TIME TRANSACTION (SELECT x FROM clock);"
            del <- history sql
            _ <- expectJust "leading WITH scope" (deleteHistoryWith del)
            L _ point <- expectJust "before clause" (deleteHistoryBefore del)
            L unitSpan SystemTimeTransaction <- expectJust "transaction unit" (systemTimeUnit point)
            assertSlice sql unitSpan "TRANSACTION"
            assertSlice sql (locSpan (systemTimeExpr point)) "(SELECT x FROM clock)"
        , testCase "committed history grammar rejects ordinary DELETE tails at their first token"
            $ forM_
                [ (" WHERE i=1", "WHERE")
                , (" ORDER BY i", "ORDER")
                , (" LIMIT 1", "LIMIT")
                , (" RETURNING i", "RETURNING")
                , (" BEFORE '2025-01-01'", "'2025-01-01'")
                , (" BEFORE SYSTEM_TIME 1=2", "=")
                ]
            $ \(tailSql, token) ->
                reject ("DELETE HISTORY FROM h" <> tailSql <> ";") ParseUnexpectedToken token
        , testCase "distinct unsupported mutation routes cannot silently become local purge effects" $ do
            forM_
                [ (" FORCE INDEX (PRIMARY)", "FORCE")
                , (" AS alias USE INDEX (i)", "USE")
                , (" PARTITION (p0)", "PARTITION")
                ]
                $ \(tailSql, token) ->
                    reject ("DELETE HISTORY FROM h" <> tailSql <> ";") ParseUnsupported token
            ordinary mysqlProfile "DELETE history FROM history JOIN u ON history.i=u.i;"
            ordinary mariadbProfile "DELETE `history` FROM `history` JOIN u ON `history`.i=u.i;"
        ]
    where
        history sql = do
            stmt <- parseSingle mariadbProfile sql
            validateStatementInvariants sql stmt
            case stmt of
                L _ (StatementDeleteHistory (L _ del)) -> pure del
                other -> assertFailure (show other)
        ordinary profile sql =
            parseSingle profile sql >>= \case
                L _ (StatementDelete _) -> pure ()
                other -> assertFailure (show other)
        reject sql kind token = case parseScript mariadbProfile sql of
            Left err -> do
                assertEqual (BSC.unpack sql <> " error class") kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right ok -> assertFailure (BSC.unpack sql <> " unexpectedly parsed: " <> show ok)

mariadbSystemTimeTests :: TestTree
mariadbSystemTimeTests =
    testGroup
        "MariaDB FOR SYSTEM_TIME AST"
        [ testCase "AS OF sits between partition selection and alias/hints" $ do
            let clock = "'2025-01-01 00:00:15'"
                token = "TIMESTAMP " <> clock
                suffix = "FOR SYSTEM_TIME AS OF " <> token
                sql = "SELECT q.v FROM h PARTITION(p0) " <> suffix <> " AS q USE INDEX(ix);"
            ref <- expectSingleFromRef =<< parseSelect mariadbProfile sql
            L sp (SystemTimeAsOf (L pSp point)) <- expectJust "AS OF node" (tableRefSystemTime ref)
            assertSlice sql sp suffix
            assertSlice sql pSp token
            L unitSpan SystemTimeTimestamp <- expectJust "timestamp qualifier" (systemTimeUnit point)
            assertSlice sql unitSpan "TIMESTAMP"
            assertSlice sql (locSpan (systemTimeExpr point)) clock
            L partitionSpan _ <- expectJust "partition standalone span" (tableRefMySQLPartitions ref)
            assertSlice sql partitionSpan "PARTITION(p0)"
            L aliasSpan _ <- expectJust "source alias" (tableRefAlias ref)
            assertSlice sql aliasSpan "q"
            case tableRefMySQLIndexHints ref of
                [L hintSpan _] -> assertSlice sql hintSpan "USE INDEX(ix)"
                other -> assertFailure (show other)
            validateStatementInvariants sql =<< parseSingle mariadbProfile sql
        , testCase "ALL, half-open FROM TO and inclusive BETWEEN remain distinct" $ do
            let sql branch = "SELECT v FROM (SELECT v FROM h) FOR SYSTEM_TIME " <> branch <> " q;"
                parts profile branch = do
                    ref <- expectSingleFromRef =<< parseSelect profile (sql branch)
                    m <- expectJust "temporal clause" (tableRefSystemTime ref)
                    assertSlice (sql branch) (locSpan m) ("FOR SYSTEM_TIME " <> branch)
                    pure (locValue m)
            assertEqual "all versions" SystemTimeAll =<< parts mariadbProfile "ALL"
            assertWindow
                (sql "FROM TRANSACTION 1+2 TO TRANSACTION 7")
                ("1+2", "7")
                =<< parts mariadbProfile "FROM TRANSACTION 1+2 TO TRANSACTION 7"
            assertWindow
                (sql "BETWEEN (SELECT a FROM cfg) AND '2025-01-01'")
                ("(SELECT a FROM cfg)", "'2025-01-01'")
                =<< parts mariadbProfile "BETWEEN (SELECT a FROM cfg) AND '2025-01-01'"
        , testCase "committed temporal read rejects malformed or unsupported neighbors" $ do
            forM_
                [ ("SELECT * FROM h FOR SYSTEM_TIME FOO;", "FOO")
                , ("SELECT * FROM h FOR SYSTEM_TIME AS 1;", "1")
                , ("SELECT * FROM h FOR SYSTEM_TIME BETWEEN 1 OR 2;", "OR")
                , ("SELECT * FROM h FOR SYSTEM_TIME FROM 1 AND 2;", "AND")
                , ("SELECT * FROM h FOR SYSTEM_TIME AS OF 1=1;", "=")
                , ("SELECT * FROM h AS q FOR SYSTEM_TIME ALL;", "SYSTEM_TIME")
                , ("SELECT * FROM (SELECT v FROM h) FOR SYSTEM_TIME ALL WHERE v=1;", "WHERE")
                , ("SELECT * FROM (h,j) FOR SYSTEM_TIME ALL;", "FOR")
                ]
                $ \(sql, token) -> reject mariadbProfile sql ParseUnexpectedToken token
            reject mysqlProfile "SELECT * FROM h FOR SYSTEM_TIME ALL;" ParseUnsupported "FOR"
            _ <- parseSelect mariadbProfile "SELECT * FROM h FOR UPDATE;"
            pure ()
        ]
    where
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual (BSC.unpack sql <> " error class") kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right ok -> assertFailure (BSC.unpack sql <> " unexpectedly parsed: " <> show ok)
        assertWindow sql (a, b) = \case
            SystemTimeFromTo p q | " FROM TRANSACTION" `BS.isInfixOf` sql -> check sql p q a b
            SystemTimeBetween p q | " BETWEEN " `BS.isInfixOf` sql -> check sql p q a b
            other -> assertFailure (show other)
        check sql p q a b = do
            assertSlice sql (locSpan (systemTimeExpr (locValue p))) a
            assertSlice sql (locSpan (systemTimeExpr (locValue q))) b

sqliteTriggerUpdateOfTests :: TestTree
sqliteTriggerUpdateOfTests =
    testGroup
        "SQLite UPDATE OF trigger grammar"
        [ testCase "typed list, UTF-8 name spans, and BEGIN body stay separate" $ do
            let event = encodeUtf8 "uPdAtE /* selector */ OF [X], 'é', \"ON\", missing, BEGIN, LEFT"
                body = "BEGIN INSERT INTO log VALUES (1); END"
                sql = "CREATE TRIGGER tr AFTER " <> event <> " ON t " <> body <> "; SELECT 1;"
            [first, _] <- parseStatements sqliteProfile sql
            CreateTriggerObject tr <- expectCreateObject first
            [L eventSpan (CreateTriggerUpdateOf columns)] <- pure (createTriggerEvents tr)
            assertSlice sql eventSpan event
            let expected = ["[X]", encodeUtf8 "'é'", "\"ON\"", "missing", "BEGIN", "LEFT"]
            assertEqual "original names and quoting" expected (map (namePartRaw . locValue) (toList columns))
            forM_ (zip (toList columns) expected) \(col, raw) -> assertSlice sql (locSpan col) raw
            TriggerRawBody opaque <- pure (createTriggerAction tr)
            assertSlice sql (opaqueBodySpan opaque) body
        , testCase "empty, trailing, qualified, and reserved names fail at the first offending token" $ do
            forM_
                [ ("OF ", "ON")
                , ("OF x, ", "ON")
                , ("OF x.y ", ".")
                , ("OF SELECT ", "SELECT")
                , ("OF JOIN ", "JOIN")
                , ("OF (x) ", "(")
                ]
                \(suffix, token) ->
                    reject
                        sqliteProfile
                        ("CREATE TRIGGER tr AFTER UPDATE " <> suffix <> "ON t BEGIN SELECT 1; END;")
                        ParseUnexpectedToken
                        token
        , testCase "UPDATE OF is SQLite-only here; other event and body rules remain" $ do
            forM_
                [ (postgresqlProfile, " EXECUTE FUNCTION f();", ParseUnsupported)
                , (mysqlProfile, " FOR EACH ROW SELECT 1;", ParseUnexpectedToken)
                , (mariadbProfile, " FOR EACH ROW SELECT 1;", ParseUnsupported)
                ]
                \(profile, body, kind) -> reject profile ("CREATE TRIGGER tr AFTER UPDATE OF x ON t" <> body) kind "OF"
            CreateTriggerObject ordinary <-
                parseSingle sqliteProfile "CREATE TRIGGER tr AFTER UPDATE ON t BEGIN SELECT 1; END;"
                    >>= expectCreateObject
            assertEqual
                "plain UPDATE has no filter"
                [CreateTriggerUpdate]
                (map locValue (createTriggerEvents ordinary))
            reject
                sqliteProfile
                "CREATE TRIGGER tr AFTER UPDATE OF x ON t SELECT 1;"
                ParseUnexpectedToken
                "SELECT"
        ]
    where
        toList (a :| as) = a : as
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual (BSC.unpack sql) kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right ok -> assertFailure (show ok)

sqliteLeftRightJoinTests :: TestTree
sqliteLeftRightJoinTests =
    testGroup
        "SQLite LEFT RIGHT JOIN"
        [ testCase "FULL keeps USING, quoted aliases, and original operator bytes" $ do
            let joined = "LeFt /* compatibility */ RiGhT JOIN b AS \"right\" USING (k)"
                sql = "SELECT \"left\".p,\"right\".q FROM a AS \"left\" " <> joined <> " WHERE 1;"
            lhs <- fromRef sql
            [L sp j] <- pure (tableRefJoins lhs)
            assertSlice sql sp joined
            assertEqual "same join kind as FULL" JoinFull (joinKind j)
            assertEqual "not NATURAL" False (joinNatural j)
            assertAlias sql lhs "\"left\""
            JoinTargetTable (L _ rhs) <- pure (joinTarget j)
            assertAlias sql rhs "\"right\""
            Just (JoinUsing [L keySpan _]) <- pure (joinConstraint j)
            assertSlice sql keySpan "k"
        , testCase "OUTER spelling and orthogonal NATURAL modifier preserve FULL semantics" $ do
            forM_ [("LEFT RIGHT OUTER", False), ("NATURAL LEFT RIGHT", True)] \(op, natural) -> do
                lhs <- fromRef ("SELECT * FROM a " <> op <> " JOIN b;")
                [L _ j] <- pure (tableRefJoins lhs)
                assertEqual "full join" JoinFull (joinKind j)
                assertEqual "natural flag" natural (joinNatural j)
        , testCase "ordinary ON and conditionless chains bind left before the next operator" $ do
            forM_
                [ ("LEFT JOIN b ON a.k=b.k", JoinLeft)
                , ("FULL JOIN b", JoinFull)
                , ("LEFT RIGHT JOIN b", JoinFull)
                ]
                \(first, kind) -> do
                    let lastJoin = "LEFT JOIN c USING(k)"
                        sql = "SELECT a.p,c.q FROM a " <> first <> " " <> lastJoin <> ";"
                    lhs <- fromRef sql
                    [L firstSpan firstJoin, L lastSpan secondJoin] <- pure (tableRefJoins lhs)
                    assertEqual "left-to-right siblings" [kind, JoinLeft] (map joinKind [firstJoin, secondJoin])
                    assertSlice sql firstSpan first
                    assertSlice sql lastSpan lastJoin
        , testCase "explicit right input parentheses still group the inner join" $ do
            let group = "(b LEFT JOIN c USING(k))"
                sql = "SELECT * FROM a LEFT RIGHT JOIN " <> group <> " ON a.k=b.k;"
            lhs <- fromRef sql
            [L _ outer] <- pure (tableRefJoins lhs)
            assertEqual "outer join" JoinFull (joinKind outer)
            JoinTargetTable (L rhsSpan rhs) <- pure (joinTarget outer)
            assertSlice sql rhsSpan group
            TableSourceParens (FromClause [L _ inner]) <- pure (locValue (tableRefSource rhs))
            assertEqual
                "right group retains its own join"
                [JoinLeft]
                (map (joinKind . locValue) (tableRefJoins inner))
        , testCase "standard join kinds remain distinct" $
            forM_ [("FULL", JoinFull), ("LEFT", JoinLeft), ("RIGHT", JoinRight)] \(keyword, kind) -> do
                lhs <- fromRef ("SELECT * FROM a " <> keyword <> " OUTER JOIN b ON a.k=b.k;")
                assertEqual "standard join" [kind] (map (joinKind . locValue) (tableRefJoins lhs))
        , testCase "unexpected tokens after the compound operator and in other dialects" $ do
            reject sqliteProfile "SELECT * FROM a LEFT RIGHT b;" ParseUnexpectedToken "b"
            reject sqliteProfile "SELECT * FROM a LEFT RIGHT INNER JOIN b;" ParseUnexpectedToken "INNER"
            reject sqliteProfile "SELECT * FROM a NATURAL LEFT RIGHT OUTER JOIN b;" ParseUnexpectedToken "OUTER"
            forM_ [postgresqlProfile, mysqlProfile, mariadbProfile, duckdbProfile, clickhouseProfile] \profile ->
                reject profile "SELECT * FROM a LEFT RIGHT JOIN b ON a.k=b.k;" ParseUnexpectedToken "RIGHT"
        ]
    where
        fromRef sql = parseSelect sqliteProfile sql >>= expectSingleFromRef
        assertAlias sql ref expected = do
            L _ alias <- expectJust "table alias" (tableRefAlias ref)
            assertSlice sql (locSpan (aliasName alias)) expected
        reject profile sql kind token = case parseScript profile sql of
            Left err -> do
                assertEqual (BSC.unpack sql) kind (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right ok -> assertFailure (show ok)

sqliteUpdateIgnoreTests :: TestTree
sqliteUpdateIgnoreTests =
    testGroup
        "SQLite UPDATE OR IGNORE grammar"
        [ testCase "modifier covers OR through IGNORE and preserves WITH, target and RETURNING" $ do
            let sql =
                    "WITH c(v) AS (VALUES(1)) UPDATE Or /* action */ IGNORE t AS d SET v=c.v FROM c WHERE d.id=1 RETURNING v;"
            L _ (StatementUpdate (L _ upd)) <- parseSingle sqliteProfile sql
            L sp UpdateOrIgnore <- expectJust "conflict modifier" (updateOrAction upd)
            assertSlice sql sp "Or /* action */ IGNORE"
            assertBool "WITH retained" (isJust (updateWith upd))
            assertBool "FROM retained" (isJust (updateFrom upd))
            assertEqual "RETURNING retained" 1 (length (updateReturning upd))
        , testCase "REPLACE has a distinct policy and action span" $ do
            let sql = "UPDATE OR /* action */ REPLACE t SET x=1;"
            L _ (StatementUpdate (L _ upd)) <- parseSingle sqliteProfile sql
            L sp UpdateOrReplace <- expectJust "conflict modifier" (updateOrAction upd)
            assertSlice sql sp "OR /* action */ REPLACE"
        , testCase "bare UPDATE and a quoted keyword target have no modifier" $ do
            L _ (StatementUpdate (L _ upd)) <- parseSingle sqliteProfile "UPDATE \"OR\" SET v=1;"
            assertEqual "no conflict modifier" Nothing (updateOrAction upd)
        , testCase "error policies retain distinct typed actions and spans" $ do
            forM_ [("ROLLBACK", SqliteRollback), ("ABORT", SqliteAbort), ("FAIL", SqliteFail)] \(word, policy) -> do
                let sql = "UPDATE OR " <> word <> " t SET v=1;"
                L _ (StatementUpdate (L _ upd)) <- parseSingle sqliteProfile sql
                L sp action <- expectJust "conflict modifier" (updateOrAction upd)
                assertEqual "written policy" (UpdateOrError policy) action
                assertSlice sql sp ("OR " <> word)
            reject sqliteProfile "UPDATE OR UNKNOWN t SET v=1;" ParseUnexpectedToken "UNKNOWN"
            reject sqliteProfile "UPDATE OR IGNORE t WHERE v=1;" ParseUnexpectedToken "WHERE"
        , testCase "the modifier does not change other dialects' UPDATE syntax" $ do
            forM_ [postgresqlProfile, duckdbProfile, mysqlProfile, mariadbProfile] \profile -> do
                reject profile "UPDATE OR IGNORE t SET v=1;" ParseUnsupported "OR"
                L _ (StatementUpdate (L _ upd)) <- parseSingle profile "UPDATE t SET v=1;"
                assertEqual "ordinary update remains ordinary" Nothing (updateOrAction upd)
            reject clickhouseProfile "UPDATE OR IGNORE t SET v=1 WHERE 1;" ParseUnexpectedToken "IGNORE"
        ]
    where
        reject profile sql expected token = case parseScript profile sql of
            Left err -> do
                assertEqual (BSC.unpack sql) expected (parseErrorKind err)
                assertSlice sql (parseErrorSpan err) token
            Right ok -> assertFailure (show ok)

dialectAstTests :: TestTree
dialectAstTests =
    testGroup
        "dialect-specific AST shapes"
        [ duckdbFilterTests
        , clickhouseLimitTiesTests
        , postgresJsonbExistenceTests
        , nullTreatmentStyleTests
        , mysqlFamilyRollupTests
        , clickhouseGroupModifiersTests
        , clickhouseOrderFillTests
        , fetchStyleTests
        , clickhouseOffsetFetchTests
        , duckdbLimitPercentTests
        , duckdbPrefixAliasTests
        , duckdbFilterJoinTests
        , duckdbAsofJoinTests
        , clickhouseJoinStrictnessTests
        , clickhousePasteJoinTests
        , clickhouseOrderCollationTests
        , clickhouseScalarWithTests
        , clickhouseTypedParameterTests
        , clickhouseOptimizeDedupTests
        , clickhouseLightweightDmlTests
        , duckdbQuerySampleTests
        , sqliteAlterTableTests
        , sqliteUpdateIgnoreTests
        , sqliteLeftRightJoinTests
        , sqliteTriggerUpdateOfTests
        , postgresLateralSourceTests
        , postgresRowsFromTests
        , tableFunctionOrdinalityTests
        , postgresMergeActionTests
        , postgresAssignmentTargetTests
        , mysqlStraightJoinTests
        , mysqlSelectModifierTests
        , mysqlTableModifierTests
        , mariadbCycleRestrictTests
        , mariadbSystemTimeTests
        , mariadbDeleteHistoryTests
        , intervalContractTests
        , shareModeLockTests
        , mysqlUpdateTailTests
        , mysqlFamilyDmlLimitTests
        , mysqlFamilyWithPlacementTests
        , mysqlFamilyTransactionCompletionTests
        , mysqlInsertSourceTests
        , insertDefaultValuesTests
        , groupByQuantifierTests
        , zeroColumnSelectTests
        , windowFrameExclusionTests
        , windowFrameGroupsTests
        , cteBodyTests
        , testCase "CREATE TABLE without AS is gated to the MySQL family" $ do
            forM_
                [ "SELECT 7 AS i"
                , "WITH q AS (SELECT 7 AS i) SELECT i FROM q"
                , "WITH `system` (i) AS (SELECT 7) SELECT i FROM `system`"
                , "(SELECT 7 AS i)"
                ]
                $ \body -> do
                    let sql = "CREATE TEMPORARY TABLE choices " <> body <> ";"
                    forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                        table <- expectCreateTable =<< parseSingle profile sql
                        assertBool "parsed query body" (isJust (createTableAs table))
                    forM_ [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile] $ \profile ->
                        case parseScript profile sql of
                            Left _ -> pure ()
                            Right _ -> assertFailure "non-MySQL dialect accepted omitted AS"
        , testCase "MariaDB RANGE COLUMNS INTERVAL retains native interval forms" $ do
            let prefix = "CREATE TABLE t(d DATE) PARTITION BY RANGE COLUMNS(d) "
                suffix = " (PARTITION p0 VALUES LESS THAN ('2026-12-24'));"
            forM_
                [ "INTERVAL 1 DAY"
                , "INTERVAL 1 DAY AUTO"
                , "INTERVAL (1+1) DAY"
                , "INTERVAL (NUMTODSINTERVAL(1,'DAY'))"
                , "INTERVAL (NUMTOYMINTERVAL(1,'MONTH'))"
                ]
                $ \clause -> do
                    let sql = prefix <> clause <> suffix
                    table <- expectCreateTable =<< parseSingle mariadbProfile sql
                    assertBool "typed partition interval" (isJust (createTablePartitionInterval table))
                    assertEqual
                        "walk the interval exactly once with its own role"
                        [createTablePartitionInterval table]
                        [Just e | TableExpression PartitionIntervalExpr e <- createTableValues table]
                    assertRejected mysqlProfile sql
            ordinary <- expectCreateTable =<< parseSingle mariadbProfile (prefix <> suffix)
            assertEqual
                "ordinary partition has no automatic interval"
                Nothing
                (createTablePartitionInterval ordinary)
            assertRejected mariadbProfile "CREATE TABLE t(i INT) PARTITION BY HASH(i) INTERVAL 1 DAY;"
        , testCase "MariaDB versioned table option is not an omitted-AS query" $ do
            let sql = "CREATE TABLE h(i INT) with /* option */ system versioning;"
            table <- expectCreateTable =<< parseSingle mariadbProfile sql
            assertEqual "no CTAS body" Nothing (createTableAs table)
            assertEqual "one table option" 1 (length (createTableOptions table))
            assertRejected mysqlProfile sql
            ctas <-
                expectCreateTable
                    =<< parseSingle mariadbProfile "CREATE TABLE h(i INT) WITH SYSTEM VERSIONING AS SELECT 41 AS j;"
            assertEqual "option retained before CTAS" 1 (length (createTableOptions ctas))
            assertBool "parsed query after option" (isJust (createTableAs ctas))
        , testCase "MySQL family CREATE TABLE without AS retains declared columns" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                table <-
                    expectCreateTable =<< parseSingle profile "CREATE TEMPORARY TABLE choices (i INT) SELECT 7 AS i;"
                assertBool "parsed query body" (isJust (createTableAs table))
                assertEqual "kept column definition" 1 (length (createTableElements table))
        , cteMaterializationTests
        , mysqlSymbolicOperators
        , testCase "SOUNDS LIKE is a MySQL-family predicate" $ do
            let sql = "SELECT t.name SOUNDS LIKE 'Jon' AND TRUE FROM t;"
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                L _ expression <- expectSelectSingleItemExpr =<< parseSingle profile sql
                case expression of
                    ExprBinary OpAnd (L _ (ExprBinary OpSoundsLike _ _)) _ -> pure ()
                    other -> assertFailure (show other)
                L _ leftCmp <-
                    expectSelectSingleItemExpr =<< parseSingle profile "SELECT '1' = 'Jon' SOUNDS LIKE 'John';"
                case leftCmp of
                    ExprBinary OpEq _ (L _ (ExprBinary OpSoundsLike _ _)) -> pure ()
                    other -> assertFailure (show other)
                L _ rightCmp <-
                    expectSelectSingleItemExpr =<< parseSingle profile "SELECT 'Jon' SOUNDS LIKE 'John' = '1';"
                case rightCmp of
                    ExprBinary OpEq (L _ (ExprBinary OpSoundsLike _ _)) _ -> pure ()
                    other -> assertFailure (show other)
                L _ negated <-
                    expectSelectSingleItemExpr =<< parseSingle profile "SELECT NOT 'Jon' SOUNDS LIKE 'John' AND TRUE;"
                case negated of
                    ExprBinary OpAnd (L _ (ExprUnary UnaryNot (L _ (ExprBinary OpSoundsLike _ _)))) _ -> pure ()
                    other -> assertFailure (show other)
                forM_ ["SELECT 'Jon' SOUNDS LIKE 'John' LIKE '1';", "SELECT '1' LIKE '1' SOUNDS LIKE 'John';"] $ \mixed ->
                    case parseScript profile mixed of
                        Left err -> assertEqual "bare mixed predicates" ParseUnsupported (parseErrorKind err)
                        Right _ -> assertFailure "unexpected support for bare mixed predicates"
                _ <- parseSingle profile "SELECT ('Jon' SOUNDS LIKE 'John') LIKE '1';"
                _ <- parseSingle profile "SELECT '1' LIKE ('Jon' SOUNDS LIKE 'John');"
                _ <- parseSingle profile "SELECT t.name AS `sounds` FROM t;"
                pure ()
            forM_ [postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile] $ \profile ->
                case parseScript profile sql of
                    Left _ -> pure ()
                    Right _ -> assertFailure "unexpected SOUNDS LIKE support"
        , testCase "MySQL MEMBER OF uses a mandatory simple RHS and predicate precedence" $ do
            let member = "SELECT 1 MEMBER OF (JSON_ARRAY(1));"
            forM_ [member, "SELECT 1 MEMBER (JSON_ARRAY(1));", "SELECT 1 MEMBER OF ((SELECT JSON_ARRAY(1)));"] $ \sql -> do
                L _ expr <- singleSelectExpr mysqlProfile sql
                case expr of
                    ExprBinary OpMemberOf _ (L _ ExprParen {}) -> pure ()
                    other -> assertFailure (show other)
            L _ relation <- singleSelectExpr mysqlProfile "SELECT '1' = 1 MEMBER OF (JSON_ARRAY(1));"
            case relation of
                ExprBinary OpEq _ (L _ (ExprBinary OpMemberOf _ _)) -> pure ()
                other -> assertFailure (show other)
            L _ negated <- singleSelectExpr mysqlProfile "SELECT NOT 2 MEMBER OF (JSON_ARRAY(1)) AND TRUE;"
            case negated of
                ExprBinary OpAnd (L _ (ExprUnary UnaryNot (L _ (ExprBinary OpMemberOf _ _)))) _ -> pure ()
                other -> assertFailure (show other)
            forM_
                [ "SELECT 1 MEMBER OF JSON_ARRAY(1);"
                , "SELECT 1 NOT MEMBER OF (JSON_ARRAY(1));"
                , "SELECT 1 MEMBER OF (1 + 1);"
                , "SELECT 1 MEMBER OF (SELECT JSON_ARRAY(1));"
                ]
                (assertRejected mysqlProfile)
            forM_ [mariadbProfile, postgresqlProfile, sqliteProfile, duckdbProfile, clickhouseProfile] $ \profile ->
                assertRejected profile member
        , testCase "MySQL MEMBER OF accepts column JSON arrows but not arbitrary bare RHS expressions" $ do
            forM_ [("->", OpJsonGet), ("->>", OpJsonGetText)] $ \(arrow, expected) -> do
                let rhs = "t.doc" <> arrow <> "'$.items'"
                    sql = "SELECT 1 MEMBER OF (" <> rhs <> ") FROM t;"
                L _ expr <- singleSelectExpr mysqlProfile sql
                case expr of
                    ExprBinary OpMemberOf _ (L _ (ExprParen (L sp (ExprBinary op (L _ ExprColumn {}) _)))) -> do
                        assertEqual "JSON operator" expected op
                        assertSlice sql sp rhs
                    other -> assertFailure (show other)
            forM_
                [ "t.doc->t.path"
                , "(t.doc)->'$.items'"
                , "JSON_OBJECT()->'$.items'"
                , "t.doc->'$.items' + 1"
                , "1 + 1"
                , "SELECT JSON_ARRAY(1)"
                ]
                $ \rhs ->
                    assertRejected mysqlProfile ("SELECT 1 MEMBER OF (" <> rhs <> ") FROM t;")
        , expressionAndSetRegressions
        , testCase "MySQL index prefix is a structured IndexKeyPart, not a function call" $ do
            table <-
                expectCreateTable
                    =<< parseSingle
                        mysqlProfile
                        (BSC.pack "CREATE TABLE t (b VARCHAR(10) BINARY, KEY idx (b(5)));")
            (columnDef, constraint) <- case createTableElements table of
                [L _ (TableElementColumn col), L _ (TableElementConstraint c)] -> pure (locValue col, locValue c)
                _ -> assertFailure "expected a column element followed by a KEY element"
            assertBool
                "column BINARY attribute"
                (any (isBinaryConstraint . locValue) (columnConstraints columnDef))
            L _ typeName <- expectJust "expected a VARCHAR column type" (columnType columnDef)
            assertEqual "VARCHAR argument count" 1 (length (typeNameArgs typeName))
            L _ key <- case constraint of
                TableConstraintIndex _ [k] -> pure k
                TableConstraintIndex _ keys -> assertFailure ("expected one key part, got " <> show (length keys))
                other -> assertFailure ("expected a KEY table constraint, got " <> show other)
            case locValue (indexKeyExpr key) of
                ExprColumn (L _ (Name [L _ part])) ->
                    assertEqual "indexed column" "b" (namePartRaw part)
                other ->
                    assertFailure ("expected index column expression, got " <> show other)
            prefixExpr <- expectJust "expected a structured prefix length" (indexKeyPrefixLength key)
            assertNumberLiteral "5" prefixExpr
        , testCase "ClickHouse data.:Int64 is a typed path cast node" $ do
            expr <- singleSelectExpr clickhouseProfile (BSC.pack "SELECT data.:Int64 FROM t;")
            (operand, typeName) <- case locValue expr of
                ExprCast CastDotColon op ty -> pure (op, locValue ty)
                other -> assertFailure ("expected a dot-colon cast, got " <> show other)
            assertColumn "data" operand
            case typeNameParts typeName of
                [L _ part] -> assertEqual "cast type" "Int64" (namePartRaw part)
                parts -> assertFailure ("expected one type part, got " <> show (length parts))
        , testCase "SQLite PRAGMA keeps the qualified name and bare value" $ do
            stmt <- parseSingle sqliteProfile (BSC.pack "PRAGMA main.foreign_keys = ON;")
            (nameParts', value) <- case stmt of
                L _ (StatementPragma (L _ (PragmaStmt (L _ (Name nps)) val))) -> pure (nps, val)
                other -> assertFailure ("expected a PRAGMA statement, got " <> show other)
            assertEqual "qualified pragma name parts" 2 (length nameParts')
            case value of
                Just (PragmaBare (L _ raw)) -> assertEqual "bare pragma value" "ON" raw
                other -> assertFailure ("expected a bare PRAGMA value, got " <> show other)
        , testCase "vendor executable comments produce opaque statements with exact spans" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                let sql = "/* note */ /*! INSERT INTO t VALUES (7) */; SELECT 1 /*! + 1 */;"
                statements <- parseStatements profile sql
                case statements of
                    [L first StatementOpaqueExecutableComment, L second StatementOpaqueExecutableComment] -> do
                        assertSlice sql first "/*! INSERT INTO t VALUES (7) */"
                        assertSlice sql second "SELECT 1 /*! + 1 */"
                    other -> assertFailure ("expected two opaque statements, got " ++ show other)
                standalone <- parseSingle profile "/*! SELECT 1 */"
                assertEqual
                    "end-of-file executable comment is a statement"
                    StatementOpaqueExecutableComment
                    (locValue standalone)
                literal <- parseSingle profile "SELECT '/*! payload */';"
                case locValue literal of
                    StatementQuery _ -> pure ()
                    other -> assertFailure ("marker inside a literal is not executable: " ++ show other)
            maria <- parseSingle mariadbProfile "SELECT 1 /*M! + 1 */;"
            assertEqual "MariaDB marker is recognized" StatementOpaqueExecutableComment (locValue maria)
            forM_ [mysqlProfile, postgresqlProfile] $ \profile -> do
                plain <- parseSingle profile "SELECT 1 /*M! + 1 */;"
                case locValue plain of
                    StatementQuery _ -> pure ()
                    other -> assertFailure ("did not expect a MariaDB marker here: " ++ show other)
        , testCase "executable comments retain custom delimiters and the surrounding routine boundary" $ do
            let sql =
                    "DELIMITER $$\n/*! */ CREATE PROCEDURE p() BEGIN SELECT 1; SELECT 2; END$$\n/*! SELECT 4 */$$\nDELIMITER ;\nSELECT 3;"
            assertEqual
                "count retains executable units but not client directives"
                (Right 3)
                (countSQLStatements mysqlProfile sql)
            statements <- parseStatements mysqlProfile sql
            case statements of
                [ L first StatementOpaqueExecutableComment
                    , L second StatementOpaqueExecutableComment
                    , L _ (StatementQuery _)
                    ] -> do
                        assertSlice sql first "/*! */ CREATE PROCEDURE p() BEGIN SELECT 1; SELECT 2; END"
                        assertSlice sql second "/*! SELECT 4 */"
                other -> assertFailure ("unexpected statement boundaries: " ++ show other)
        , testCase "DuckDB ORDER BY ALL has a distinct AST and complete clause span" $ do
            let sql = "SELECT x, y FROM t ORDER BY ALL DESC NULLS FIRST LIMIT 1;"
            stmt <- parseSingle duckdbProfile sql
            case locValue stmt of
                StatementQuery (L _ query) -> case queryOrderBy query of
                    Just (L sp (OrderByAll (Just SortDescending) (Just NullsFirst))) ->
                        assertSlice sql sp "ORDER BY ALL DESC NULLS FIRST"
                    other -> assertFailure ("expected a structured ORDER BY ALL, got " ++ show other)
                other -> assertFailure ("expected a query, got " ++ show other)
            forM_
                [ "SELECT x FROM t ORDER BY ALL, x"
                , "SELECT x FROM t ORDER BY x, ALL"
                , "SELECT x FROM t ORDER BY ALL + 1"
                ]
                $ \invalid -> case parseScript duckdbProfile invalid of
                    Left _ -> pure ()
                    Right _ -> assertFailure ("accepted invalid ORDER BY: " ++ BSC.unpack invalid)
            quoted <- parseSingle duckdbProfile "SELECT x FROM t ORDER BY \"all\";"
            case locValue quoted of
                StatementQuery (L _ query) -> case queryOrderBy query of
                    Just (L _ (OrderByExpressions [L _ (QueryOrderItem (L _ item) Nothing Nothing)])) -> assertColumn "\"all\"" (orderExpr item)
                    other -> assertFailure ("expected an ordinary quoted sort column, got " ++ show other)
                other -> assertFailure ("expected a query, got " ++ show other)
        , testCase "DuckDB E'...' literal keeps its escape-literal lexical kind" $ do
            expr <- singleSelectExpr duckdbProfile (BSC.pack "SELECT E'a\\n';")
            case locValue expr of
                ExprLiteral (Literal LitEscapeString raw) -> assertEqual "escape literal spelling" "E'a\\n'" raw
                other -> assertFailure ("expected an escape string literal, got " <> show other)
        , testCase "ClickHouse ARRAY JOIN produces a join node with an array target" $ do
            tableRef <-
                expectSingleFromRef =<< parseSelect clickhouseProfile (BSC.pack "SELECT * FROM t ARRAY JOIN [];")
            L _ join <- case tableRefJoins tableRef of
                [j] -> pure j
                joins -> assertFailure ("expected one join clause, got " <> show (length joins))
            assertEqual "join kind" (JoinArray False) (joinKind join)
            case joinTarget join of
                JoinTargetArray items -> assertEqual "array join item count" 1 (length items)
                other -> assertFailure ("expected an array join target, got " <> show other)
        , testCase "DuckDB PIVOT keeps ON, IN, and GROUP BY columns separate" $ do
            stmt <- parseSingle duckdbProfile (BSC.pack "PIVOT t ON a IN (1, 2) GROUP BY b;")
            pivot <- case stmt of
                L _ (StatementPivot (L _ p)) -> pure p
                other -> assertFailure ("expected a PIVOT statement, got " <> show other)
            assertEqual "PIVOT flag" False (pivotIsUnpivot pivot)
            assertEqual "pivot ON count" 1 (length (pivotOn pivot))
            assertEqual "pivot IN count" 2 (length (pivotIn pivot))
            assertEqual "pivot GROUP BY count" 1 (length (pivotGroupBy pivot))
        , testCase "PostgreSQL TABLESAMPLE keeps the qualified method, expressions and seed" $ do
            let sql = "SELECT q.a FROM t q TABLESAMPLE pg_catalog.system (10 + 1, 100 % 7) REPEATABLE (40 + 2);"
            tableRef <- expectSingleFromRef =<< parseSelect postgresqlProfile sql
            assertBool "alias precedes sampling" (isJust (tableRefAlias tableRef))
            sample <- expectJust "expected a TABLESAMPLE clause" (tableRefSample tableRef)
            case sample of
                L sampleSpan (PostgreSQLTableSample (L methodSpan (Name [L _ schema, L _ method])) args (Just seed)) -> do
                    assertSlice sql sampleSpan "TABLESAMPLE pg_catalog.system (10 + 1, 100 % 7) REPEATABLE (40 + 2)"
                    assertSlice sql methodSpan "pg_catalog.system"
                    assertEqual "name components" ["pg_catalog", "system"] (map namePartRaw [schema, method])
                    case args of
                        [L addSpan (ExprBinary OpAdd _ _), L modSpan (ExprBinary OpMod _ _)] -> do
                            assertSlice sql addSpan "10 + 1"
                            assertSlice sql modSpan "100 % 7"
                        other -> assertFailure ("expected two complete expressions: " <> show other)
                    assertSlice sql (locSpan seed) "40 + 2"
                    assertEqual "visitor order" (args ++ [seed]) (tableSampleExpressions (locValue sample))
                other -> assertFailure (show other)
        , testCase "PostgreSQL TABLESAMPLE rejects missing syntax and misplaced clauses"
            $ forM_
                [ ("SELECT a FROM t TABLESAMPLE (10);", "(")
                , ("SELECT a FROM t TABLESAMPLE SYSTEM 10;", "10")
                , ("SELECT a FROM t TABLESAMPLE BERNOULLI (50%) REPEATABLE (42);", ")")
                , ("SELECT a FROM t TABLESAMPLE SYSTEM ();", ")")
                , ("SELECT a FROM t TABLESAMPLE SYSTEM (100) AS q;", "AS")
                , ("SELECT a FROM (SELECT a FROM t) q TABLESAMPLE SYSTEM (100);", "TABLESAMPLE")
                ]
            $ \(sql, token) ->
                case parseScript postgresqlProfile sql of
                    Left err -> do
                        assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                        assertSlice sql (parseErrorSpan err) token
                    Right parsed -> assertFailure ("unexpected sampling syntax: " <> show parsed)
        , testCase "DuckDB TABLESAMPLE preserves the relation, spelling, and explicit units" $ do
            forM_
                [ ("50 PERCENT", "PERCENT", SamplePercent)
                , ("2 ROWS", "ROWS", SampleRows)
                , ("50%", "%", SamplePercent)
                ]
                \(size, spelling, unit) -> do
                    let sql = "SELECT * FROM range(10) AS r TABLESAMPLE (" <> size <> ") REPEATABLE (42);"
                    core <- parseSelect duckdbProfile sql
                    assertEqual "not a query-level sample" Nothing (selectSample core)
                    table <- expectSingleFromRef core
                    assertBool "alias precedes TABLESAMPLE" (isJust (tableRefAlias table))
                    case tableRefSample table of
                        Just
                            ( L
                                    sp
                                    ( DuckDBTableSample
                                            ( QuerySampleParenthesized
                                                    Nothing
                                                    (L sizeSp (SampleSize _ (Just (L unitSp u))))
                                                    (Just (L seedSp "42"))
                                                )
                                        )
                                ) -> do
                                assertSlice sql sp ("TABLESAMPLE (" <> size <> ") REPEATABLE (42)")
                                assertSlice sql sizeSp size
                                assertEqual "semantic unit" unit u
                                assertSlice sql unitSp spelling
                                assertSlice sql seedSp "42"
                        other -> assertFailure (show other)
        , testCase "DuckDB relation and query samples retain their own methods" $ do
            let sql = "SELECT * FROM t TABLESAMPLE 2 (reservoir, 42) USING SAMPLE bernoulli(100%);"
            core <- parseSelect duckdbProfile sql
            table <- expectSingleFromRef core
            case (tableRefSample table, selectSample core) of
                ( Just
                        ( L
                                sp
                                ( DuckDBTableSample
                                        (QuerySampleInline (L _ (SampleSize (L _ "2") Nothing)) (Just (L _ SampleReservoir, Just (L _ "42"))))
                                    )
                            )
                    , Just (L _ (QuerySampleParenthesized (Just (L _ SampleBernoulli)) _ Nothing))
                    ) -> assertSlice sql sp "TABLESAMPLE 2 (reservoir, 42)"
                other -> assertFailure (show other)
        , testCase "DuckDB TABLESAMPLE rejects malformed sizes, seeds and placement at the offending token" $
            forM_
                [ ("t TABLESAMPLE (2+1 ROWS)", "+")
                , ("t TABLESAMPLE (2 ROWS PERCENT)", "PERCENT")
                , ("t TABLESAMPLE (col ROWS)", "col")
                , ("t TABLESAMPLE (? ROWS)", "?")
                , ("t TABLESAMPLE unknown_method(2)", "unknown_method")
                , ("t TABLESAMPLE reservoir 2", "2")
                , ("t TABLESAMPLE SYSTEM (2 ROWS)", "SYSTEM")
                , ("t TABLESAMPLE 2 (bernoulli)", "bernoulli")
                , ("t TABLESAMPLE 2 ROWS REPEATABLE(1)", "REPEATABLE")
                , ("t TABLESAMPLE 2 ROWS (reservoir, 1.5)", "1.5")
                , ("t TABLESAMPLE (2 ROWS) AS x", "AS")
                , ("(t CROSS JOIN u) x TABLESAMPLE (2 ROWS)", "TABLESAMPLE")
                , ("LATERAL range(4) TABLESAMPLE (2 ROWS)", "TABLESAMPLE")
                ]
                \(factor, token) -> do
                    let sql = "SELECT * FROM " <> factor <> ";"
                    case parseScript duckdbProfile sql of
                        Left err -> do
                            assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) token
                        Right parsed -> assertFailure (show parsed)
        , testCase "GROUPING SETS keeps the empty set as GroupByParens []" $ do
            let sql = BSC.pack "SELECT a FROM t GROUP BY GROUPING SETS ((a), ());"
            core <- parseSelect postgresqlProfile sql
            (setsSpan, firstSpan, innerSpan, inner, emptySpan) <- case selectGroupBy core of
                [ L
                        sSp
                        (GroupByGroupingSets [L fSp (GroupByParens [L iSp (GroupByExpr inr)]), L eSp (GroupByParens [])])
                    ] ->
                        pure (sSp, fSp, iSp, inr, eSp)
                other -> assertFailure ("unexpected GROUP BY shape: " <> show other)
            assertEqual "grouping sets span" (ByteSpan 25 48) setsSpan
            assertSlice sql setsSpan "GROUPING SETS ((a), ())"
            assertEqual "first set span" (ByteSpan 40 43) firstSpan
            assertSlice sql firstSpan "(a)"
            assertEqual "inner expression span" (ByteSpan 41 42) innerSpan
            assertColumn "a" inner
            assertEqual "empty set span" (ByteSpan 45 47) emptySpan
            assertSlice sql emptySpan "()"
        , testCase "ROLLUP and CUBE are structural comma-separated group-by items" $ do
            let sql = BSC.pack "SELECT a FROM t GROUP BY ROLLUP (a, b), CUBE (a, b);"
            core <- parseSelect duckdbProfile sql
            (rollupSpan, aSpan, a, bSpan, b, cubeSpan, cSpan, c, dSpan, d) <- case selectGroupBy core of
                [ L rSp (GroupByRollup [L aSp (GroupByExpr aE), L bSp (GroupByExpr bE)])
                    , L cSp' (GroupByCube [L cSp (GroupByExpr cE), L dSp (GroupByExpr dE)])
                    ] -> pure (rSp, aSp, aE, bSp, bE, cSp', cSp, cE, dSp, dE)
                other -> assertFailure ("unexpected ROLLUP/CUBE shape: " <> show other)
            assertEqual "rollup span" (ByteSpan 25 38) rollupSpan
            assertSlice sql rollupSpan "ROLLUP (a, b)"
            assertEqual "rollup a span" (ByteSpan 33 34) aSpan
            assertColumn "a" a
            assertEqual "rollup b span" (ByteSpan 36 37) bSpan
            assertColumn "b" b
            assertEqual "cube span" (ByteSpan 40 51) cubeSpan
            assertSlice sql cubeSpan "CUBE (a, b)"
            assertEqual "cube a span" (ByteSpan 46 47) cSpan
            assertColumn "a" c
            assertEqual "cube b span" (ByteSpan 49 50) dSpan
            assertColumn "b" d
        , testCase "ALTER TABLE ADD INDEX keeps the index name" $ do
            stmt <- parseSingle mysqlProfile (BSC.pack "ALTER TABLE t ADD INDEX idx (a);")
            (mName, keys) <- case stmt of
                L _ (StatementAlter (L _ alter)) -> case alterActions alter of
                    [L _ (AlterAddIndex mn ks)] -> pure (mn, ks)
                    other -> assertFailure ("unexpected ALTER actions: " <> show other)
                other -> assertFailure ("expected ALTER TABLE, got " <> show other)
            L _ part <- expectJust "expected an index name" mName
            assertEqual "index name" "idx" (namePartRaw part)
            assertEqual "key count" 1 (length keys)
        , testCase "DuckDB ATTACH IF NOT EXISTS records the flag and alias" $ do
            stmt <- parseSingle duckdbProfile (BSC.pack "ATTACH IF NOT EXISTS 'file.db' AS file_db;")
            (alias, ifNotExists) <- case locValue stmt of
                StatementAttach (L _ (AttachDatabase _ al ine _)) -> pure (al, ine)
                other -> assertFailure ("expected ATTACH, got " <> show other)
            assertEqual "if-not-exists flag" True ifNotExists
            L _ part <- expectJust "expected an ATTACH alias" alias
            assertEqual "alias" "file_db" (namePartRaw part)
        , testCase "DuckDB parenthesized view body is parsed as a query" $ do
            obj <- expectCreateObject =<< parseSingle duckdbProfile (BSC.pack "CREATE VIEW v AS (SELECT 1);")
            view <- case obj of
                CreateViewObject v -> pure v
                other -> assertFailure ("expected CREATE VIEW, got " <> show other)
            case createViewBody view of
                ViewBodyQuery _ -> pure ()
                other -> assertFailure ("expected a query view body, got " <> show other)
        ]
    where
        isBinaryConstraint ColumnConstraintBinary = True
        isBinaryConstraint _ = False

reviewedRegressions :: TestTree
reviewedRegressions =
    testGroup
        "Parser edge-case regressions"
        [ testCase "type suffixes preserve order, quotes and spans" $ do
            forM_
                [ (postgresqlProfile, "TIMESTAMP WITHOUT TIME ZONE", ["WITHOUT", "TIME", "ZONE"])
                , (postgresqlProfile, "TEXT COLLATE \"C\"", ["COLLATE", "\"C\""])
                , (mysqlProfile, "INT UNSIGNED ZEROFILL", ["UNSIGNED", "ZEROFILL"])
                , (mysqlProfile, "VARCHAR(10) CHARACTER SET utf8mb4", ["CHARACTER", "SET", "utf8mb4"])
                ]
                $ \(profile, ty, expected) -> do
                    let sql = "SELECT CAST(x AS " <> ty <> ");"
                    expression <- singleSelectExpr profile sql
                    case locValue expression of
                        ExprCast _ _ (L _ typeName) -> do
                            let suffix = typeNameSuffix typeName
                            assertEqual "suffix words" expected (map (namePartRaw . locValue) suffix)
                            forM_ suffix $ \part -> assertSlice sql (locSpan part) (namePartRaw (locValue part))
                        other -> assertFailure (show other)
            assertRejected postgresqlProfile "SELECT CAST(x AS TIMESTAMP WITH TIME TYPO);"
        , testCase "client directives are classified by the splitter" $ do
            let sql = "DELIMITER $$\nCOMMIT$$\nDELIMITER ;\nSELECT 2;"
            rows <- expectRight "parseScriptUnits" (parseScriptUnits mysqlProfile sql)
            case map snd rows of
                [ Right (L _ (StatementDelimiter (L argSpan "$$")))
                    , Right (L _ (StatementTransaction _))
                    , Right (L _ (StatementDelimiter (L _ ";")))
                    , Right (L _ (StatementQuery _))
                    ] ->
                        assertSlice sql argSpan "$$"
                other -> assertFailure (show other)
            assertEqual "only SQL statements in parseScript" 2 . length =<< parseStatements mysqlProfile sql
            assertEqual "empty units under a custom delimiter" 1 . length
                =<< parseStatements mysqlProfile "DELIMITER $$\n;$$\nSELECT 1$$"
            mapM_ (assertRejected mysqlProfile) ["DELIMITER", "DELIMITER;", "DELIMITER \nSELECT 1;"]
        , testCase "per-unit API preserves valid statements around syntax errors" $ do
            let sql = "SELECT 1; SELECT * FROM; SELECT 2; @'broken"
            rows <- expectRight "parseScriptUnits" (parseScriptUnits mysqlProfile sql)
            case map snd rows of
                [Right first, Left failure, Right third, Left lexical] -> do
                    assertSlice sql (locSpan first) "SELECT 1"
                    assertSlice sql (locSpan third) "SELECT 2"
                    assertEqual "parse error" ParseUnexpectedEnd (parseErrorKind failure)
                    assertEqual "lexical error" ParseLexicalError (parseErrorKind lexical)
                other -> assertFailure (show other)
            assertRejected mysqlProfile sql
        , testCase "MariaDB standard pagination keeps OFFSET and FETCH separate from LIMIT" $ do
            _ <- parseSingle mariadbProfile "SELECT i FROM t ORDER BY i OFFSET 1 ROW FETCH NEXT 1 ROW ONLY"
            _ <- parseSingle mariadbProfile "SELECT i FROM t ORDER BY i FETCH FIRST ROW WITH TIES"
            _ <- parseSingle mariadbProfile "SELECT i FROM t OFFSET 1 ROWS"
            _ <- parseSingle mariadbProfile "SELECT i FROM t LIMIT 1 OFFSET 1"
            forM_
                [ "SELECT i FROM t OFFSET 1"
                , "SELECT i FROM t OFFSET (1+1) ROWS"
                , "SELECT i FROM t FETCH FIRST +1 ROWS ONLY"
                , "SELECT i FROM t FETCH FIRST 1 ROW WITH TIES"
                , "SELECT i FROM t FETCH FIRST 1 ROW ONLY OFFSET 1 ROW"
                , "SELECT i FROM t LIMIT 1 OFFSET 1 ROWS"
                , "SELECT i FROM t OFFSET 1 ROWS LIMIT 1"
                ]
                (assertRejected mariadbProfile)
            assertRejected mysqlProfile "SELECT i FROM t ORDER BY i OFFSET 1 ROWS FETCH FIRST ROW ONLY"
        , testCase "MariaDB ROWS EXAMINED is an independent execution budget" $ do
            forM_
                [ ("LIMIT ROWS EXAMINED 100", False, False)
                , ("LIMIT 2 ROWS EXAMINED 100", True, False)
                , ("LIMIT 0,2 ROWS EXAMINED 100", True, False)
                , ("LIMIT 2 OFFSET 0 ROWS EXAMINED 100", True, True)
                ]
                \(tailSql, hasLimit, hasOffset) -> do
                    let sql = "SELECT i FROM t ORDER BY i " <> tailSql
                    stmt <- parseSingle mariadbProfile sql
                    case locValue stmt of
                        StatementQuery (L _ q) -> do
                            assertEqual "ordinary limit presence" hasLimit (isJust (queryLimit q))
                            assertEqual "ordinary offset presence" hasOffset (isJust (queryOffset q))
                            case queryRowsExamined q of
                                Just bound -> assertSlice sql (locSpan bound) "100"
                                Nothing -> assertFailure "missing execution budget"
                        other -> assertFailure (show other)
                    assertRejected mysqlProfile sql
            _ <-
                parseSingle
                    mariadbProfile
                    "SELECT * FROM (SELECT i FROM t LIMIT ROWS EXAMINED 0) d LIMIT ROWS EXAMINED 100"
            forM_
                [ "SELECT i FROM t LIMIT ROWS EXAMINED -1"
                , "SELECT i FROM t LIMIT ROWS EXAMINED 1.0"
                , "SELECT i FROM t LIMIT ROWS EXAMINED"
                , "SELECT i FROM t LIMIT ROWS EXAMINED 1 FETCH FIRST 1 ROW ONLY"
                ]
                (assertRejected mariadbProfile)
        , testCase "ClickHouse GLOBAL IN records distinct subquery execution and keeps source spans" $ do
            forM_ [("GLOBAL IN", False), ("GLOBAL NOT IN", True)] \(op, negated) -> do
                let predicateSql = "id " <> op <> " (SELECT id FROM allowed)"
                    sql = "SELECT " <> predicateSql
                predicate <- singleSelectExpr clickhouseProfile sql
                case locValue predicate of
                    ExprInSubquery actual InSubqueryGlobalWritten _ _ -> do
                        assertEqual "negation" negated actual
                        assertSlice sql (locSpan predicate) predicateSql
                    other -> assertFailure (show other)
                assertRejected postgresqlProfile sql
            assertRejected clickhouseProfile "SELECT id NOT GLOBAL IN (SELECT id FROM allowed)"
            forM_
                [ ("IN", False, InLocal)
                , ("NOT IN", True, InLocal)
                , ("GLOBAL IN", False, InGlobal)
                , ("GLOBAL NOT IN", True, InGlobal)
                ]
                \(op, n, placement) -> do
                    let text = "id " <> op <> " allowed"
                        sql = "SELECT " <> text
                    expr <- singleSelectExpr clickhouseProfile sql
                    case locValue expr of
                        ExprBinary (OpNamedIn actual scope) _ (L _ (ExprColumn _)) -> do
                            assertEqual "negation and placement" (n, placement) (actual, scope)
                            assertSlice sql (locSpan expr) text
                        other -> assertFailure (show other)
            let grammar = dialectGrammar clickhouseProfile
                both =
                    clickhouseProfile
                        { dialectGrammar = grammar {gramExpr = (gramExpr grammar) {exprInRhsStyle = InSqliteTable}}
                        }
            _ <- parseSingle both "SELECT id IN allowed"
            assertRejected both "SELECT id GLOBAL IN allowed"
        , testCase "IN expression operands keep their original operator and binding power" do
            let sql = "SELECT 2 NOT IN MAP {2:'x'} AND ok"
            expression <- singleSelectExpr duckdbProfile sql
            case locValue expression of
                ExprBinary
                    OpAnd
                    (L predicateSpan (ExprBinary (OpInExpression True) _ (L rhs (ExprKeyValues MapLiteral [_]))))
                    _ -> do
                        assertSlice sql predicateSpan "2 NOT IN MAP {2:'x'}"
                        assertSlice sql rhs "MAP {2:'x'}"
                other -> assertFailure (show other)
            assertRejected duckdbProfile "SELECT id GLOBAL IN allowed"
            assertRejected duckdbProfile "SELECT id IN"
        , testCase "SQLite table RHS for IN preserves its original bytes" $ do
            let predSql = "x NOT IN main.[Allowed Values]"
            predicate <- singleSelectExpr sqliteProfile ("SELECT " <> predSql)
            case locValue predicate of
                ExprInSubquery True InSubqueryTableShorthand _ _ -> assertSlice ("SELECT " <> predSql) (locSpan predicate) predSql
                other -> assertFailure (show other)
            _ <- singleSelectExpr sqliteProfile "SELECT x IN generate_series(1,3)"
            assertRejected sqliteProfile "SELECT x IN main.temp.allowed"
            assertRejected postgresqlProfile "SELECT x IN allowed"
            assertRejected mysqlProfile "SELECT x IN allowed"
        , testCase "parenthesized set queries and scalar operands are distinguished" $ do
            let sub = "((SELECT 1) UNION (SELECT 2))"
            scalar <- singleSelectExpr postgresqlProfile ("SELECT " <> sub)
            case locValue scalar of
                ExprSubquery _ -> pure ()
                other -> assertFailure (show other)
            predicate <- singleSelectExpr postgresqlProfile ("SELECT x IN " <> sub)
            case locValue predicate of
                ExprInSubquery {} -> assertSlice ("SELECT x IN " <> sub) (locSpan predicate) ("x IN " <> sub)
                other -> assertFailure (show other)
            _ <- parseSingle postgresqlProfile ("SELECT * FROM (" <> sub <> ") AS t")
            _ <- parseSingle postgresqlProfile "INSERT INTO t (SELECT 1) RETURNING *;"
            _ <- parseSingle postgresqlProfile "INSERT INTO t (a) ((SELECT 1) UNION (SELECT 2));"
            add <- singleSelectExpr postgresqlProfile "SELECT (((SELECT 1) UNION SELECT 2) + 3)"
            case locValue add of
                ExprParen (L _ (ExprBinary OpAdd (L _ (ExprSubquery _)) _)) -> pure ()
                other -> assertFailure (show other)
        , testCase "DuckDB FROM-first queries work in subqueries and INSERT" $ do
            mapM_
                (parseSingle duckdbProfile)
                [ "SELECT (FROM t)"
                , "SELECT * FROM (FROM t) s"
                , "SELECT x IN (FROM t)"
                , "INSERT INTO t FROM u"
                , "FROM t GROUP BY a"
                ]
            query <-
                parseSingle
                    duckdbProfile
                    "FROM t SELECT a, sum(b) WHERE a > 0 GROUP BY a HAVING sum(b) > 1 QUALIFY row_number() OVER () > 0"
            case locValue query of
                StatementQuery (L _ Query {queryBody = L _ (QueryBodyFrom core)}) -> do
                    assertEqual "projection count" 2 (length (selectItems core))
                    assertEqual "GROUP BY count" 1 (length (selectGroupBy core))
                    assertBool
                        "WHERE, HAVING and QUALIFY preserved"
                        (Nothing `notElem` [selectWhere core, selectHaving core, locValue <$> selectQualify core])
                other -> assertFailure (show other)
            assertRejected postgresqlProfile "SELECT (FROM t)"
        , testCase "operator precedence follows the active dialect" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                expr <- singleSelectExpr profile "SELECT a OR b XOR c AND d"
                case locValue expr of
                    ExprBinary OpOr _ (L _ (ExprBinary OpXor _ (L _ (ExprBinary OpAnd _ _)))) -> pure ()
                    other -> assertFailure (show other)
                bits <- singleSelectExpr profile "SELECT 1 | 2 & 3 << 4 + 5"
                case locValue bits of
                    ExprBinary
                        OpBitOr
                        _
                        (L _ (ExprBinary OpBitAnd _ (L _ (ExprBinary OpShiftLeft _ (L _ (ExprBinary OpAdd _ _)))))) -> pure ()
                    other -> assertFailure (show other)
                bitXor <- singleSelectExpr profile "SELECT 1 * 2 ^ 3 ^ 4"
                case locValue bitXor of
                    ExprBinary OpMul _ (L _ (ExprBinary OpBitXor (L _ (ExprBinary OpBitXor _ _)) _)) -> pure ()
                    other -> assertFailure (show other)
                assertRejected profile "SELECT a = NOT b = c"
            forM_ [postgresqlProfile, sqliteProfile, duckdbProfile] $ \profile -> do
                expr <- singleSelectExpr profile "SELECT 1 & 2 + 3"
                case locValue expr of
                    ExprBinary OpBitAnd _ (L _ (ExprBinary OpAdd _ _)) -> pure ()
                    other -> assertFailure (show other)
                negation <- singleSelectExpr profile "SELECT a = NOT b = c AND d"
                case locValue negation of
                    ExprBinary OpAnd (L _ (ExprBinary OpEq _ (L _ (ExprUnary UnaryNot (L _ (ExprBinary OpEq _ _)))))) _ -> pure ()
                    other -> assertFailure (show other)
        , testCase "expression predicates and postfixes keep their syntax in the AST" $ do
            unknown <- singleSelectExpr postgresqlProfile "SELECT a IS NOT UNKNOWN"
            case locValue unknown of
                ExprIsUnknown True _ -> pure ()
                other -> assertFailure (show other)
            star <- singleSelectExpr postgresqlProfile "SELECT (f()).*"
            case locValue star of
                ExprFieldStar _ -> pure ()
                other -> assertFailure (show other)
            tuple <- singleSelectExpr clickhouseProfile "SELECT tup.1.2 FROM t"
            case locValue tuple of
                ExprFieldIndex (L _ (ExprFieldIndex _ (L _ "1"))) (L _ "2") -> pure ()
                other -> assertFailure (show other)
            forM_ [sqliteProfile, duckdbProfile] $ \profile -> do
                decimal <- singleSelectExpr profile "SELECT.1"
                assertNumberLiteral ".1" decimal
                _ <- parseSingle profile "SELECT CASE WHEN.1 THEN.2 ELSE.3 END"
                pure ()
            assertRejected duckdbProfile "SELECT tup.1 FROM t"
            assertRejected duckdbProfile "SELECT (r).* FROM t"
        , testCase "transaction modes are validated and commas are preserved as separators" $ do
            stmt <-
                parseSingle
                    postgresqlProfile
                    "START TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ ONLY, NOT DEFERRABLE"
            case locValue stmt of
                StatementTransaction (L _ tx) ->
                    assertEqual
                        "mode grouping"
                        [ TransactionUnmodeledMode "ISOLATION LEVEL SERIALIZABLE"
                        , TransactionReadOnly True
                        , TransactionUnmodeledMode "NOT DEFERRABLE"
                        ]
                        (transactionModes tx)
                other -> assertFailure (show other)
            _ <- parseSingle mysqlProfile "START TRANSACTION WITH CONSISTENT SNAPSHOT, READ ONLY"
            _ <- parseSingle sqliteProfile "BEGIN IMMEDIATE TRANSACTION"
            mapM_
                (assertRejected postgresqlProfile)
                ["BEGIN FOO BAR SELECT 1;", "BEGIN \"READ\";", "START TRANSACTION READ ONLY,"]
        , testCase "COPY and EXPLAIN preserve case-sensitive option values" $ do
            copy <- parseSingle postgresqlProfile "COPY t FROM 'data.txt' (NULL 'null', ENCODING 'utf8')"
            case locValue copy of
                StatementCopy (L _ options) ->
                    assertEqual
                        "COPY values"
                        [Just "'null'", Just "'utf8'"]
                        (map (fmap locValue . copyOptionValue . locValue) (copyOptions options))
                other -> assertFailure (show other)
            explain <- parseSingle postgresqlProfile "EXPLAIN (FORMAT 'json') SELECT 1"
            case locValue explain of
                StatementExplain (L _ options) ->
                    assertEqual
                        "EXPLAIN value"
                        [Just "'json'"]
                        (map (fmap locValue . explainOptionValue . locValue) (explainOptions options))
                other -> assertFailure (show other)
        , testCase "MySQL family preserves both SET variable kinds and joined DML targets" $ do
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                stmt <- parseSingle profile "SET @foreign_key_checks = 0, @@`foreign_key_checks` = 0"
                case locValue stmt of
                    StatementSet (L _ set) -> case map (setItemTarget . locValue) (setItems set) of
                        [SetTargetUserVar _, SetTargetSysVar _] -> pure ()
                        other -> assertFailure (show other)
                    other -> assertFailure (show other)
                update <- parseSingle profile "UPDATE t1 a JOIN t2 b ON a.id=b.id, t3 c SET a.x=c.x"
                case locValue update of
                    StatementUpdate (L _ UpdateStmt {updateTargets = FromClause [L _ first, L _ second]}) -> do
                        assertEqual "first target join count" 1 (length (tableRefJoins first))
                        assertEqual
                            "second target alias"
                            (Just "c")
                            (namePartRaw . locValue . aliasName . locValue <$> tableRefAlias second)
                    other -> assertFailure (show other)
                forM_ ["DELETE FROM t1.*, t2 USING t1 JOIN t2 ON t1.id=t2.id", "DELETE t1.* FROM t1"] $ \sql -> do
                    delete <- parseSingle profile sql
                    case locValue delete of
                        StatementDelete (L _ DeleteStmt {deleteTargets = L _ (DeleteTarget _ True) : _}) -> pure ()
                        other -> assertFailure (show other)
        , testCase "MERGE preserves DEFAULT VALUES and RETURNING" $ do
            forM_ [postgresqlProfile, duckdbProfile] $ \profile -> do
                stmt <-
                    parseSingle
                        profile
                        "MERGE INTO t USING u ON t.id = u.id WHEN NOT MATCHED THEN INSERT DEFAULT VALUES RETURNING *"
                case locValue stmt of
                    StatementMerge (L _ merge) -> do
                        assertEqual
                            "actions"
                            [MergeInsertDefaultValues]
                            (map (mergeClauseAction . locValue) (mergeClauses merge))
                        assertEqual "RETURNING length" 1 (length (mergeReturning merge))
                    other -> assertFailure (show other)
        , testCase "DDL validates routine bodies, trigger events and ALTER actions" $ do
            mapM_
                (assertRejected postgresqlProfile)
                [ "CREATE FUNCTION f() RETURNS int AS;"
                , "CREATE TRIGGER tr BEFORE ON t EXECUTE FUNCTION f()"
                , "CREATE TRIGGER tr BEFORE INSERT OR ON t EXECUTE FUNCTION f()"
                , "ALTER TABLE t ALTER COLUMN c FOOBAR"
                ]
            _ <-
                parseSingle
                    postgresqlProfile
                    "CREATE TRIGGER tr BEFORE INSERT ON t FOR EACH STATEMENT EXECUTE FUNCTION f()"
            _ <- parseSingle postgresqlProfile "ALTER TABLE t ALTER COLUMN c SET DATA TYPE int"
            _ <- parseSingle mysqlProfile "ALTER TABLE t DROP KEY primary"
            _ <- parseSingle postgresqlProfile "DROP MATERIALIZED VIEW mv"
            _ <- parseSingle clickhouseProfile "DROP VIEW mv"
            assertRejected clickhouseProfile "DROP MATERIALIZED VIEW mv"
            assertRejected mysqlProfile "ALTER TABLE t DROP KEY PRIMARY KEY"
        , testCase "DDL preserves SQLite conflicts, MySQL index metadata and foreign key timing" $ do
            columns <-
                parseSingle
                    sqliteProfile
                    "CREATE TABLE t (a INTEGER PRIMARY KEY ASC ON CONFLICT REPLACE, b TEXT UNIQUE ON CONFLICT IGNORE)"
            case tableElements columns of
                [TableElementColumn (L _ a), TableElementColumn (L _ b)] -> do
                    case map locValue (columnConstraints a ++ columnConstraints b) of
                        [ ColumnConstraintOnConflict
                                (ColumnConstraintPrimaryKey (Just SortAscending))
                                (L _ ColumnConflictReplace)
                            , ColumnConstraintOnConflict ColumnConstraintUnique (L _ ColumnConflictIgnore)
                            ] -> pure ()
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
            indexes <-
                parseSingle
                    mysqlProfile
                    "CREATE TABLE t (a INT, CONSTRAINT c1 UNIQUE KEY idx (a), UNIQUE USING BTREE (a))"
            case drop 1 (tableElements indexes) of
                [ TableElementConstraint (L _ (TableConstraintUnique named _))
                    , TableElementConstraint (L _ (TableConstraintUnique method _))
                    ] -> do
                        assertEqual "constraint name" (Just "c1") (namePartRaw . locValue <$> constraintName named)
                        assertEqual "index name" (Just "idx") (namePartRaw . locValue <$> constraintIndexName named)
                        assertEqual "index method" (Just "BTREE") (namePartRaw . locValue <$> constraintIndexMethod method)
                other -> assertFailure (show other)
            fk <-
                parseSingle
                    postgresqlProfile
                    "CREATE TABLE t (a INT REFERENCES p(id) MATCH FULL ON DELETE CASCADE DEFERRABLE INITIALLY DEFERRED NOT NULL)"
            case tableElements fk of
                [TableElementColumn (L _ col)] -> case map locValue (columnConstraints col) of
                    [ColumnConstraintReferences (L _ ref), ColumnConstraintNotNull] -> do
                        assertEqual "match" (Just "FULL") (namePartRaw . locValue <$> foreignKeyMatch ref)
                        assertEqual "deferrable" (Just True) (foreignKeyDeferrable ref)
                        assertEqual "initially" (Just ForeignKeyInitiallyDeferred) (foreignKeyInitially ref)
                    other -> assertFailure (show other)
                other -> assertFailure (show other)
        , testCase "DuckDB rejects SELECT INTO at the INTO token in each query position" $
            forM_
                [ ("SELECT 1 INTO dst;", ParseUnsupported)
                , ("SELECT * FROM (SELECT 1 INTO dst) q;", ParseUnsupported)
                , ("SELECT * FROM range(1) INTO dst;", ParseUnexpectedToken)
                , ("SELECT 1 ORDER BY 1 LIMIT 1 INTO dst;", ParseUnexpectedToken)
                , ("FROM range(1) SELECT 1 INTO dst;", ParseUnexpectedToken)
                ]
                \(sql, kind) ->
                    case parseScript duckdbProfile sql of
                        Left err -> do
                            assertEqual "error classification" kind (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) "INTO"
                        Right parsed -> assertFailure ("unexpected DuckDB SELECT INTO: " <> show parsed)
        , testCase "DuckDB keeps INTO aliases and CTAS distinct from SELECT INTO" $ do
            forM_
                [ ("SELECT 1 AS \"into\";", "\"into\"", True)
                , ("SELECT 1 \"into\";", "\"into\"", True)
                , ("SELECT 1 AS into;", "into", False)
                ]
                \(sql, spelling, quoted) -> do
                    sc <- parseSelect duckdbProfile sql
                    assertEqual "no INTO destination" Nothing (selectInto sc)
                    case map (selectItemAlias . locValue) (selectItems sc) of
                        [Just (L _ alias)] -> do
                            let L sp name = aliasName alias
                            assertSlice sql sp spelling
                            assertEqual "alias quotation" quoted (namePartQuoted name)
                        other -> assertFailure (show other)
            table <- expectCreateTable =<< parseSingle duckdbProfile "CREATE TABLE dst AS SELECT 1 AS into;"
            L _ q <- expectJust "CTAS query" (createTableAs table)
            case queryBody q of
                L _ (QueryBodySelect sc) -> assertEqual "CTAS has no SELECT INTO destination" Nothing (selectInto sc)
                other -> assertFailure (show other)
        , testCase "feature gates use the active profile and distinguish SELECT INTO destinations" $ do
            pg <- parseSelect postgresqlProfile "SELECT a INTO TEMP TABLE new_table FROM old_table"
            case selectInto pg of
                Just (L _ (SelectInto _ SelectIntoTemporary True)) -> pure ()
                other -> assertFailure (show other)
            forM_ [mysqlProfile, mariadbProfile] $ \profile ->
                forM_ ["SELECT a INTO @v FROM t", "SELECT a FROM t LIMIT 1 INTO @v"] $ \sql -> do
                    my <- parseSelect profile sql
                    case selectInto my of
                        Just (L _ (SelectIntoUserVars [L _ "@v"])) -> pure ()
                        other -> assertFailure (show other)
            let custom =
                    postgresqlProfile
                        { dialectGrammar =
                            (dialectGrammar postgresqlProfile)
                                { gramQuery =
                                    (gramQuery (dialectGrammar postgresqlProfile))
                                        { qrySelectIntoMode = SelectIntoNone
                                        }
                                }
                        }
            assertRejected custom "SELECT 1 INTO t"
        ]
    where
        tableElements (L _ (StatementCreate (L _ CreateStmt {createObject = L _ (CreateTableObject table)}))) =
            map locValue (createTableElements table)
        tableElements _ = []

expressionAndSetRegressions :: TestTree
expressionAndSetRegressions =
    testGroup
        "operator grouping and literal spans"
        [ testCase "SQLite compound selects group from the left" $ do
            let sql = "SELECT 1 UNION SELECT 2 INTERSECT SELECT 2;"
            stmt <- parseSingle sqliteProfile sql
            case locValue stmt of
                StatementQuery (L _ query) -> case locValue (queryBody query) of
                    QueryBodySet SetIntersect SetDefault (L leftSp (QueryBodySet SetUnion SetDefault _ _)) (L rightSp _) -> do
                        assertSlice sql leftSp "SELECT 1 UNION SELECT 2"
                        assertSlice sql rightSp "SELECT 2"
                    other -> assertFailure ("expected INTERSECT with a left UNION, got " <> show other)
                other -> assertFailure ("expected SELECT, got " <> show other)
        , testCase "a grouped first arm keeps the WITH list on the outer query" $ do
            let sql = "WITH q AS (SELECT 3 AS a) (SELECT a FROM q) UNION ALL SELECT 2;"
            forM_ [postgresqlProfile, duckdbProfile, mysqlProfile, mariadbProfile] $ \profile -> do
                parseSingle profile sql >>= \case
                    L _ (StatementQuery (L _ q))
                        | Just clause <- queryWith q
                        , QueryBodySet SetUnion SetAll (L arm (QueryBodyParen (L _ first))) _ <- locValue (queryBody q) -> do
                            assertSlice sql (locSpan clause) "WITH q AS (SELECT 3 AS a)"
                            assertSlice sql arm "(SELECT a FROM q)"
                            assertEqual "no duplicated WITH" Nothing (queryWith first)
                    other -> assertFailure (show other)
                _ <- parseSingle profile "WITH p AS (WITH q AS (SELECT 3 AS a) (SELECT a FROM q)) SELECT * FROM p;"
                pure ()
            forM_ [sqliteProfile, clickhouseProfile] $ \profile ->
                case parseScript profile sql of
                    Left err -> assertSlice sql (parseErrorSpan err) "("
                    Right parsed -> assertFailure (show parsed)
        , testCase "SQLite rejects parentheses in query-only positions" $ do
            forM_
                [ "(SELECT 1);"
                , "WITH p AS ((SELECT 1)) SELECT * FROM p;"
                , "WITH p AS ((VALUES (1))) SELECT * FROM p;"
                , "CREATE TABLE t AS (SELECT 1);"
                , "CREATE VIEW v AS (SELECT 1);"
                , "INSERT INTO t (SELECT 1);"
                , "SELECT EXISTS((SELECT 1));"
                , "SELECT (WITH q AS (SELECT 3 AS a) (SELECT a FROM q));"
                ]
                $ \sql -> case parseScript sqliteProfile sql of
                    Left err -> assertSlice sql (parseErrorSpan err) "("
                    Right parsed -> assertFailure (show parsed)
        , testCase "SQLite rejects parenthesized compound operands and tails after VALUES" $ do
            forM_
                [ ("SELECT 1 UNION (SELECT 2);", "(")
                , ("SELECT * FROM ((SELECT 1) UNION SELECT 2);", "(")
                , ("VALUES(1) ORDER BY 1;", "ORDER")
                , ("VALUES(1) LIMIT 1;", "LIMIT")
                , ("SELECT 1 UNION VALUES(2) ORDER BY 1;", "ORDER")
                , ("SELECT 1 UNION VALUES(2) LIMIT 1;", "LIMIT")
                , ("WITH v AS (VALUES(1)) VALUES(2) LIMIT 1;", "LIMIT")
                ]
                $ \(sql, token) ->
                    case parseScript sqliteProfile sql of
                        Left err -> do
                            assertEqual "error kind" ParseUnexpectedToken (parseErrorKind err)
                            assertSlice sql (parseErrorSpan err) token
                        Right parsed -> assertFailure ("unexpected SQLite query: " <> show parsed)
        , testCase "SQLite preserves valid VALUES operands, derived tables, and left grouping" $ do
            let sql = "VALUES(1) UNION SELECT 2 ORDER BY 1 LIMIT 1;"
            parseSingle sqliteProfile sql >>= \case
                L _ (StatementQuery (L _ q))
                    | QueryBodySet SetUnion SetDefault (L _ (QueryBodyValues [_])) (L _ (QueryBodySelect _)) <-
                        locValue (queryBody q) -> do
                        assertEqual "compound ORDER BY" 1 (length (queryOrderItems q))
                        assertBool "compound LIMIT" (isJust (queryLimit q))
                other -> assertFailure (show other)
            forM_
                [ "SELECT 1 UNION VALUES(2);"
                , "SELECT * FROM (VALUES(2),(1)) ORDER BY 1 LIMIT 1;"
                , "SELECT 1 UNION SELECT * FROM (SELECT 2);"
                , "SELECT * FROM ((SELECT 1));"
                , "SELECT ((SELECT 1));"
                , "SELECT 2 IN ((SELECT 1 UNION ALL SELECT 2));"
                , "WITH q AS (SELECT 1) SELECT ((SELECT * FROM q));"
                ]
                $ \query -> do
                    _ <- parseSingle sqliteProfile query
                    pure ()
            forM_ [postgresqlProfile, duckdbProfile] $ \profile -> do
                _ <- parseSingle profile "SELECT 1 UNION (SELECT 2);"
                _ <- parseSingle profile "VALUES(1) ORDER BY 1 LIMIT 1;"
                pure ()
        , testCase "SQLite MATCH keeps operands, negation, ESCAPE and byte spans" $ do
            let sql = "SELECT x NOT MATCH 'te' || 'rm' ESCAPE '!';"
            L sp expr <- singleSelectExpr sqliteProfile sql
            assertSlice sql sp "x NOT MATCH 'te' || 'rm' ESCAPE '!'"
            case expr of
                ExprLike True LikeMatch lhs (L rhs (ExprBinary OpConcat _ _)) (Just esc) -> do
                    assertSlice sql (locSpan lhs) "x"
                    assertSlice sql rhs "'te' || 'rm'"
                    assertSlice sql (locSpan esc) "'!'"
                other -> assertFailure (show other)
            forM_ [postgresqlProfile, duckdbProfile, mysqlProfile] \profile ->
                case parseScript profile sql of
                    Left _ -> pure ()
                    Right parsed -> assertFailure ("unexpected infix MATCH: " <> show parsed)
        , testCase "SQLite MATCH binds below relational comparison and above AND" $ do
            L _ relation <- singleSelectExpr sqliteProfile "SELECT 1 MATCH 2 < 3 AND 4;"
            case relation of
                ExprBinary OpAnd (L _ (ExprLike False LikeMatch _ (L _ (ExprBinary OpLt _ _)) Nothing)) _ -> pure ()
                other -> assertFailure (show other)
            L _ equal <- singleSelectExpr sqliteProfile "SELECT 1 MATCH 2 = 3;"
            case equal of
                ExprBinary OpEq (L _ (ExprLike False LikeMatch _ _ Nothing)) _ -> pure ()
                other -> assertFailure (show other)
            L _ negated <- singleSelectExpr sqliteProfile "SELECT NOT 1 MATCH 2;"
            case negated of
                ExprUnary UnaryNot (L _ (ExprLike False LikeMatch _ _ Nothing)) -> pure ()
                other -> assertFailure (show other)
        , testCase "SQLite postfix null tests consume the full expression" $
            forM_ [("ISNULL", False), ("NOTNULL", True), ("NOT NULL", True)] \(op, negated) -> do
                let expr = "NULL " <> op
                    sql = "SELECT " <> expr <> ";"
                core <- parseSelect sqliteProfile sql
                case selectItems core of
                    [L _ (SelectItem (L sp (ExprIsNull neg (L _ ExprNull))) Nothing _)] -> do
                        assertEqual "null test negation" negated neg
                        assertSlice sql sp expr
                    other -> assertFailure ("expected a null test without a projection alias, got " <> show other)
        , testCase "DuckDB bracket slices retain the step expression and its source span" $ do
            let sql = "SELECT xs[:-:stride]"
            L sp node <- singleSelectExpr duckdbProfile sql
            assertSlice sql sp "xs[:-:stride]"
            case node of
                ExprSubscript _ Nothing Nothing (Just step) -> assertColumn "stride" step
                other -> assertFailure (show other)
            _ <- singleSelectExpr duckdbProfile "SELECT xs[3:1:-1]"
            _ <- singleSelectExpr duckdbProfile "SELECT xs[1: :2]"
            _ <- singleSelectExpr postgresqlProfile "SELECT xs[1:3]"
            assertRejected postgresqlProfile "SELECT xs[1:3:2]"
            assertRejected duckdbProfile "SELECT xs[1::2]"
        , testCase "SQLite digit separators stay inside the numeric literal" $
            forM_ ["1_000", "0xA_B", "1e1_0", ".5_0"] \raw -> do
                let sql = "SELECT " <> raw <> " + 2;"
                expr <- singleSelectExpr sqliteProfile sql
                case locValue expr of
                    ExprBinary OpAdd number rhs -> do
                        assertNumberLiteral raw number
                        assertSlice sql (locSpan number) raw
                        assertNumberLiteral "2" rhs
                    other -> assertFailure ("expected addition, got " <> show other)
        , testCase "DuckDB numeric separators remain inside decimal literals" $ do
            forM_ ["1_000", "1.2_3", "1e1_0", "1_2.3_4e+0_1", ".1_2"] \raw -> do
                number <- singleSelectExpr duckdbProfile ("SELECT " <> raw)
                assertNumberLiteral raw number
            forM_ ["1__2", "1_", "1_.2", "1._2", "1e_2", "1e+_2", "1e2_", "0x12_34", "0x1234", "0b10"] \raw ->
                assertRejected duckdbProfile ("SELECT (" <> raw <> ")")
            core <- parseSelect duckdbProfile "SELECT 1__2"
            case selectItems core of
                [L _ (SelectItem number (Just _) _)] -> assertNumberLiteral "1" number
                other -> assertFailure ("expected a legal alias, got " <> show other)
        , testCase "PostgreSQL and DuckDB exponentiation groups from the left" $
            forM_ [postgresqlProfile, duckdbProfile] \profile -> do
                let sql = "SELECT 2 ^ 3 ^ 2;"
                expr <- singleSelectExpr profile sql
                case locValue expr of
                    ExprBinary OpPow (L sp (ExprBinary OpPow a b)) c -> do
                        assertSlice sql sp "2 ^ 3"
                        assertNumberLiteral "2" a
                        assertNumberLiteral "3" b
                        assertNumberLiteral "2" c
                    other -> assertFailure ("expected left-associative exponentiation, got " <> show other)
        , testCase "DuckDB integer division shares multiplication precedence" $ do
            expr <- singleSelectExpr duckdbProfile "SELECT 20 // 3 * 2;"
            case locValue expr of
                ExprBinary OpMul (L _ (ExprBinary OpIntDiv a b)) c -> do
                    assertNumberLiteral "20" a
                    assertNumberLiteral "3" b
                    assertNumberLiteral "2" c
                other -> assertFailure ("expected multiplication of integer division, got " <> show other)
        ]

-- ---------------------------------------------------------------------------
-- Dialect-specific productions (AST structure, spans, and dialect gating)
-- ---------------------------------------------------------------------------

dialectProductionTests :: TestTree
dialectProductionTests =
    testGroup
        "Dialect-specific productions and gating"
        [ testCase "SQLite INSERT OR <action> and dialect gating" $ do
            forM_
                [ ("INSERT OR IGNORE INTO t (a) VALUES (1)", InsertOrIgnore)
                , ("INSERT OR REPLACE INTO t (a) VALUES (1)", InsertOrReplace)
                , ("INSERT OR ABORT INTO t (a) VALUES (1)", InsertOrAbort)
                , ("INSERT OR FAIL INTO t (a) VALUES (1)", InsertOrFail)
                , ("INSERT OR ROLLBACK INTO t (a) VALUES (1)", InsertOrRollback)
                ]
                $ \(sql, expectedAction) -> do
                    stmt <- parseSingleChecked sqliteProfile sql
                    case locValue stmt of
                        StatementInsert (L _ ins) ->
                            assertEqual
                                ("INSERT OR action for " <> show sql)
                                (Just expectedAction)
                                (locValue <$> insertModifier ins)
                        other -> assertFailure ("expected InsertStmt, got " <> show other)
            assertRejected postgresqlProfile "INSERT OR IGNORE INTO t (a) VALUES (1)"
            assertRejected mysqlProfile "INSERT OR IGNORE INTO t (a) VALUES (1)"
        , testCase "DuckDB only accepts IGNORE and REPLACE, without a second conflict clause" $ do
            forM_ ["IGNORE", "REPLACE"] $ \action -> do
                let sql = "INSERT OR " <> action <> " INTO t(a) VALUES(1)"
                _ <- parseSingleChecked duckdbProfile sql
                assertRejected duckdbProfile (sql <> " ON CONFLICT DO NOTHING")
                _ <- parseSingleChecked sqliteProfile (sql <> " ON CONFLICT DO NOTHING")
                pure ()
            forM_ ["ABORT", "FAIL", "ROLLBACK"] $ \action ->
                assertRejected duckdbProfile ("INSERT OR " <> action <> " INTO t(a) VALUES(1)")
        , testCase "MySQL-family INSERT modifiers precede optional INTO and are not target names" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                stmt <- parseSingleChecked profile "INSERT HIGH_PRIORITY IGNORE t(p) VALUES(7)"
                case locValue stmt of
                    StatementInsert (L _ ins) -> do
                        assertEqual "priority" (Just InsertHighPriority) (locValue <$> insertPriority ins)
                        assertEqual "conflict modifier" (Just InsertIgnore) (locValue <$> insertModifier ins)
                    other -> assertFailure (show other)
                _ <- parseSingleChecked profile "REPLACE LOW_PRIORITY INTO t VALUES(7)"
                _ <- parseSingleChecked profile "INSERT IGNORE INTO t SET p=7"
                _ <- parseSingleChecked profile "INSERT INTO `ignore` VALUES(7)"
                forM_
                    [ "INSERT OR IGNORE"
                    , "INSERT IGNORE IGNORE"
                    , "INSERT IGNORE LOW_PRIORITY"
                    , "REPLACE IGNORE"
                    , "REPLACE HIGH_PRIORITY"
                    , "INSERT DELAYED"
                    ]
                    $ \prefix ->
                        assertRejected profile (prefix <> " t VALUES(7)")
        , testCase "MySQL-family UPDATE and DELETE modifiers bind before the target list" $
            forM_ [mysqlProfile, mariadbProfile] $ \profile -> do
                L _ (StatementUpdate (L _ upd)) <- parseSingleChecked profile "UPDATE LOW_PRIORITY IGNORE t SET p=7"
                L _ (StatementDelete (L _ del)) <-
                    parseSingleChecked profile "DELETE LOW_PRIORITY QUICK IGNORE FROM t"
                assertEqual
                    "UPDATE flags"
                    [MutationLowPriority, MutationIgnore]
                    (map locValue (updateModifiers upd))
                assertEqual
                    "DELETE flags"
                    [MutationLowPriority, DeleteQuick, MutationIgnore]
                    (map locValue (deleteModifiers del))
                assertRejected profile "UPDATE IGNORE LOW_PRIORITY t SET p=7"
                assertRejected profile "UPDATE IGNORE IGNORE t SET p=7"
                L _ (StatementDelete (L _ repeated)) <-
                    parseSingleChecked profile "DELETE QUICK IGNORE QUICK LOW_PRIORITY FROM t"
                assertEqual
                    "preserve repeated DELETE options in order"
                    [DeleteQuick, MutationIgnore, DeleteQuick, MutationLowPriority]
                    (map locValue (deleteModifiers repeated))
        , testCase "MySQL 8.0 INSERT ... VALUES (...) AS alias [(cols)] ON DUPLICATE KEY UPDATE" $ do
            stmt <-
                parseSingleChecked
                    mysqlProfile
                    "INSERT INTO t (a, b) VALUES (1, 2) AS new(x, y) ON DUPLICATE KEY UPDATE a = new.x + c"
            case locValue stmt of
                StatementInsert (L _ ins) -> do
                    case insertValuesAlias ins of
                        Just (L _ (Alias (L _ np) cols _)) -> do
                            assertEqual "row alias" "new" (namePartRaw np)
                            assertEqual "row alias cols" ["x", "y"] (map (namePartRaw . locValue) cols)
                        Nothing -> assertFailure "expected insertValuesAlias"
                    assertBool "on duplicate key" (maybe False (not . null) (insertOnDuplicate ins))
                other -> assertFailure ("expected InsertStmt, got " <> show other)
            assertRejected
                mariadbProfile
                "INSERT INTO t (a) VALUES (1) AS new ON DUPLICATE KEY UPDATE a = new.a"
        , testCase "DuckDB struct literals and TRY_CAST" $ do
            stmt <- parseSingleChecked duckdbProfile "SELECT {'a': 1, 'b': 2}, {}, TRY_CAST(col AS INT) FROM t"
            core <- expectSelect stmt
            case map (locValue . selectItemExpr . locValue) (selectItems core) of
                [ExprKeyValues StructLiteral fields, ExprKeyValues StructLiteral [], ExprCast CastTryFunction _ _] ->
                    assertEqual "struct field count" 2 (length fields)
                other -> assertFailure ("unexpected DuckDB projections: " <> show other)
            assertRejected postgresqlProfile "SELECT {'a': 1}"
            assertRejected postgresqlProfile "SELECT TRY_CAST(col AS INT) FROM t"
        , testCase "PostgreSQL SET ROLE, SET SESSION AUTHORIZATION, SET TRANSACTION SNAPSHOT" $ do
            forM_
                [ ("SET ROLE analyst", SetScopeNone, "ROLE")
                , ("SET LOCAL ROLE NONE", SetScopeLocal, "ROLE")
                , ("SET SESSION AUTHORIZATION admin", SetScopeNone, "SESSION AUTHORIZATION")
                , ("SET LOCAL SESSION AUTHORIZATION DEFAULT", SetScopeLocal, "SESSION AUTHORIZATION")
                , ("SET SESSION SESSION AUTHORIZATION admin", SetScopeSession, "SESSION AUTHORIZATION")
                ]
                $ \(sql, expectedScope, expectedTarget) -> do
                    stmt <- parseSingleChecked postgresqlProfile sql
                    case locValue stmt of
                        StatementSet (L _ setStmt) -> do
                            assertEqual ("scope for " <> show sql) expectedScope (setScope setStmt)
                            case map (setItemTarget . locValue) (setItems setStmt) of
                                [SetTargetSpecial (L _ raw)] -> assertEqual "special target" expectedTarget raw
                                other -> assertFailure ("unexpected SET target: " <> show other)
                        other -> assertFailure ("expected SetStmt, got " <> show other)
            snap <- parseSingleChecked postgresqlProfile "SET TRANSACTION SNAPSHOT '00000003-0000001A-1'"
            case locValue snap of
                StatementSet (L _ setStmt) ->
                    assertEqual
                        "snapshot mode"
                        ["SNAPSHOT '00000003-0000001A-1'"]
                        (map locValue (setTransactionModes setStmt))
                other -> assertFailure ("expected SetStmt, got " <> show other)
            assertRejected mysqlProfile "SET TRANSACTION SNAPSHOT 'snap'"
        , testCase "RESET statements across PostgreSQL, DuckDB, and MySQL/MariaDB rejections" $ do
            r1 <- parseSingleChecked postgresqlProfile "RESET ROLE"
            assertEqual "RESET ROLE" (StatementReset (L (ByteSpan 0 10) ResetRole)) (locValue r1)
            r2 <- parseSingleChecked postgresqlProfile "RESET SESSION AUTHORIZATION"
            case locValue r2 of
                StatementReset (L _ ResetSessionAuthorization) -> pure ()
                other -> assertFailure ("expected ResetSessionAuthorization, got " <> show other)
            r3 <- parseSingleChecked postgresqlProfile "RESET ALL"
            case locValue r3 of
                StatementReset (L _ ResetAll) -> pure ()
                other -> assertFailure ("expected ResetAll, got " <> show other)
            r4 <- parseSingleChecked postgresqlProfile "RESET search_path"
            case locValue r4 of
                StatementReset (L _ (ResetTarget (SetTargetName _))) -> pure ()
                other -> assertFailure ("expected ResetTarget SetTargetName, got " <> show other)
            _ <- parseSingleChecked duckdbProfile "RESET ALL"
            forM_ [mysqlProfile, mariadbProfile, sqliteProfile] $ \prof -> do
                assertRejected prof "RESET foreign_key_checks"
                assertRejected prof "RESET ALL"
            assertRejected mysqlProfile "RESET @search_path"
            assertRejected mysqlProfile "RESET @@global.foreign_key_checks"
        , testCase "ClickHouse ALTER CHECK IF NOT EXISTS preserves its guarded declaration" $ do
            let conditional = "ALTER TABLE t ADD CONSTRAINT IF NOT EXISTS c CHECK k>0"
            forM_ [(True, conditional), (False, "ALTER TABLE t ADD CONSTRAINT c CHECK k>0")] \(guarded, sql) -> do
                parsed <- parseSingleChecked clickhouseProfile sql
                case alterActionsOf parsed of
                    [AlterAddConstraint actual (L _ (TableConstraintCheck (Just (L _ name)) _))] -> do
                        assertEqual "conditional" guarded actual
                        assertEqual "name" "c" (namePartRaw name)
                    other -> assertFailure ("unexpected CHECK declaration: " <> show other)
            -- IF is also an unquoted constraint name, in both dialects.
            forM_ [postgresqlProfile, clickhouseProfile] \profile -> do
                ordinary <- parseSingleChecked profile "ALTER TABLE t ADD CONSTRAINT if CHECK(k>0)"
                case alterActionsOf ordinary of
                    [AlterAddConstraint False (L _ (TableConstraintCheck (Just (L _ name)) _))] ->
                        assertEqual "ordinary name" "if" (namePartRaw name)
                    other -> assertFailure ("unexpected ordinary declaration: " <> show other)
            assertRejected clickhouseProfile "ALTER TABLE t ADD CONSTRAINT IF NOT EXISTS CHECK k>0"
            assertRejected postgresqlProfile conditional
            assertRejected
                clickhouseProfile
                "CREATE TABLE t(k UInt64, CONSTRAINT IF NOT EXISTS c CHECK k>0) ENGINE=Memory"
        , testCase "PostgreSQL ALTER TABLE USING INDEX, INHERIT/NO INHERIT, OWNER TO, SET LOGGED/UNLOGGED" $ do
            pk <- parseSingleChecked postgresqlProfile "ALTER TABLE s.t ADD PRIMARY KEY USING INDEX t_idx"
            case alterActionsOf pk of
                [AlterAddConstraint False (L _ (TableConstraintUsingIndex Nothing True (L _ idx)))] ->
                    assertEqual "index name" "t_idx" (namePartRaw idx)
                other -> assertFailure ("unexpected USING INDEX action: " <> show other)
            uq <-
                parseSingleChecked
                    postgresqlProfile
                    "ALTER TABLE t ADD CONSTRAINT c1 UNIQUE USING INDEX u_idx DEFERRABLE"
            case alterActionsOf uq of
                [AlterAddConstraint False (L _ (TableConstraintUsingIndex (Just (L _ cname)) False (L _ idx)))] -> do
                    assertEqual "constraint name" "c1" (namePartRaw cname)
                    assertEqual "index name" "u_idx" (namePartRaw idx)
                other -> assertFailure ("unexpected UNIQUE USING INDEX action: " <> show other)
            inh <- parseSingleChecked postgresqlProfile "ALTER TABLE c INHERIT s.p"
            case alterActionsOf inh of
                [AlterInherit _] -> pure ()
                other -> assertFailure ("expected AlterInherit, got " <> show other)
            noInh <- parseSingleChecked postgresqlProfile "ALTER TABLE c NO INHERIT p"
            case alterActionsOf noInh of
                [AlterNoInherit _] -> pure ()
                other -> assertFailure ("expected AlterNoInherit, got " <> show other)
            own <- parseSingleChecked postgresqlProfile "ALTER TABLE t OWNER TO app"
            case alterActionsOf own of
                [AlterOwnerTo _] -> pure ()
                other -> assertFailure ("expected AlterOwnerTo, got " <> show other)
            logged <- parseSingleChecked postgresqlProfile "ALTER TABLE t SET LOGGED"
            assertEqual "SET LOGGED" [AlterSetLogged True] (alterActionsOf logged)
            unlogged <- parseSingleChecked postgresqlProfile "ALTER TABLE t SET UNLOGGED"
            assertEqual "SET UNLOGGED" [AlterSetLogged False] (alterActionsOf unlogged)
            assertRejected mysqlProfile "ALTER TABLE c INHERIT p"
            assertRejected mysqlProfile "ALTER TABLE t SET LOGGED"
        , testCase "PostgreSQL ALTER COLUMN TYPE USING, ADD GENERATED IDENTITY, and OPTIONS" $ do
            ty <- parseSingleChecked postgresqlProfile "ALTER TABLE t ALTER COLUMN a TYPE BIGINT USING (a + b)"
            case alterActionsOf ty of
                [AlterAlterColumn _ (AlterType _ (Just _))] -> pure ()
                other -> assertFailure ("expected AlterType with USING, got " <> show other)
            ident <-
                parseSingleChecked
                    postgresqlProfile
                    "ALTER TABLE t ALTER COLUMN a ADD GENERATED ALWAYS AS IDENTITY (START WITH 10)"
            case alterActionsOf ident of
                [AlterAlterColumn _ (AlterAddIdentity True opts)] ->
                    assertEqual "identity option count" 1 (length opts)
                other -> assertFailure ("expected AlterAddIdentity, got " <> show other)
            opts <-
                parseSingleChecked postgresqlProfile "ALTER TABLE t ALTER COLUMN a OPTIONS (ADD x 'y', DROP z)"
            case alterActionsOf opts of
                [AlterAlterColumn _ (AlterColumnOptions [L _ o1, L _ o2])] -> do
                    assertEqual "opt1 action" (Just "ADD") (locValue <$> genericOptionAction o1)
                    assertEqual "opt1 name" "x" (namePartRaw (locValue (genericOptionName o1)))
                    assertEqual "opt2 action" (Just "DROP") (locValue <$> genericOptionAction o2)
                    assertEqual "opt2 val" Nothing (genericOptionValue o2)
                other -> assertFailure ("expected AlterColumnOptions, got " <> show other)
        , testCase "MySQL/MariaDB ALTER TABLE ADD/MODIFY/CHANGE COLUMN FIRST/AFTER" $ do
            modStmt <- parseSingleChecked mysqlProfile "ALTER TABLE t MODIFY COLUMN a INT AFTER b"
            case alterActionsOf modStmt of
                [AlterModifyColumn [_] (Just (L _ (ColumnPositionAfter (L _ col))))] ->
                    assertEqual "AFTER col" "b" (namePartRaw col)
                other -> assertFailure ("expected AlterModifyColumn AFTER, got " <> show other)
            chgStmt <- parseSingleChecked mysqlProfile "ALTER TABLE t CHANGE COLUMN a a INT FIRST"
            case alterActionsOf chgStmt of
                [AlterChangeColumn _ _ (Just (L _ ColumnPositionFirst))] -> pure ()
                other -> assertFailure ("expected AlterChangeColumn FIRST, got " <> show other)
            addStmt <- parseSingleChecked mariadbProfile "ALTER TABLE t ADD COLUMN c TEXT AFTER a"
            case alterActionsOf addStmt of
                [AlterAddColumn False [_] (Just (L _ (ColumnPositionAfter (L _ col))))] ->
                    assertEqual "ADD AFTER col" "a" (namePartRaw col)
                other -> assertFailure ("expected AlterAddColumn AFTER, got " <> show other)
            assertRejected mysqlProfile "CREATE TABLE t (a INT FIRST)"
        , testCase "ClickHouse EPHEMERAL column default kind" $ do
            stmt <-
                parseSingleChecked
                    clickhouseProfile
                    "CREATE TABLE t (a Int32 EPHEMERAL, b Int32 EPHEMERAL 1, c Int32 DEFAULT 2) ENGINE = Memory"
            case tableElements stmt of
                [TableElementColumn (L _ a), TableElementColumn (L _ b), TableElementColumn _] -> do
                    assertEqual "a EPHEMERAL" [ColumnConstraintEphemeral Nothing] (map locValue (columnConstraints a))
                    case map locValue (columnConstraints b) of
                        [ColumnConstraintEphemeral (Just _)] -> pure ()
                        other -> assertFailure ("expected EPHEMERAL expr, got " <> show other)
                other -> assertFailure ("unexpected elements: " <> show other)
            assertRejected postgresqlProfile "CREATE TABLE t (a INT EPHEMERAL)"
        , testCase "MySQL LOCK TABLES / UNLOCK TABLES and GRANT / REVOKE" $ do
            lockStmt <- parseSingleChecked mysqlProfile "LOCK TABLES t WRITE, u AS u1 READ LOCAL"
            case locValue lockStmt of
                StatementLockTables (L _ (LockTablesStmt [L _ i1, L _ i2])) -> do
                    assertEqual "i1 type" "WRITE" (locValue (lockTableType i1))
                    assertEqual "i2 type" "READ LOCAL" (locValue (lockTableType i2))
                other -> assertFailure ("expected LockTablesStmt, got " <> show other)
            unlockStmt <- parseSingleChecked mysqlProfile "UNLOCK TABLES"
            assertEqual "UNLOCK TABLES" StatementUnlockTables (locValue unlockStmt)
            grantStmt <- parseSingleChecked mysqlProfile "GRANT SELECT ON t TO u"
            case locValue grantStmt of
                StatementGrant (L _ g) -> do
                    assertEqual "not revoke" False (grantIsRevoke g)
                    assertEqual "privs" ["SELECT"] (map locValue (grantPrivileges g))
                    assertEqual "grantees" 1 (length (grantGrantees g))
                other -> assertFailure ("expected GrantStmt, got " <> show other)
            revokeStmt <- parseSingleChecked postgresqlProfile "REVOKE SELECT, INSERT ON TABLE t FROM u CASCADE"
            case locValue revokeStmt of
                StatementGrant (L _ g) -> do
                    assertEqual "is revoke" True (grantIsRevoke g)
                    assertEqual "privs" ["SELECT", "INSERT"] (map locValue (grantPrivileges g))
                other -> assertFailure ("expected GrantStmt, got " <> show other)
            assertRejected sqliteProfile "LOCK TABLES t WRITE"
            assertRejected sqliteProfile "GRANT SELECT ON t TO u"
        , testCase "PostgreSQL CREATE TABLE AS WITH [NO] DATA and nested data-modifying CTEs" $ do
            ctas <-
                parseSingleChecked postgresqlProfile "CREATE TABLE t AS SELECT pg_catalog.nextval('s') WITH NO DATA"
            case locValue ctas of
                StatementCreate (L _ CreateStmt {createObject = L _ (CreateTableObject ct)}) ->
                    assertEqual "WITH NO DATA" (Just False) (createTableWithData ct)
                other -> assertFailure ("expected CreateTable, got " <> show other)
            cte <-
                parseSingleChecked
                    postgresqlProfile
                    "WITH outer_cte AS (WITH inner_cte AS (INSERT INTO t VALUES (1) RETURNING id) INSERT INTO t VALUES (2) RETURNING id) INSERT INTO t VALUES (3)"
            case locValue cte of
                StatementInsert (L _ ins) -> case insertWith ins of
                    Just (L _ (WithClause False [L _ (WithCte outerCte)])) ->
                        case locValue (cteBody outerCte) of
                            CteStatement (L _ (StatementInsert _)) -> pure ()
                            other -> assertFailure ("expected nested CteStatement Insert, got " <> show other)
                    other -> assertFailure ("expected outer WITH clause, got " <> show other)
                other -> assertFailure ("expected InsertStmt, got " <> show other)
        , testCase "Ordered-set aggregates WITHIN GROUP (ORDER BY ...) and MariaDB OVER requirement" $ do
            forM_ [postgresqlProfile, duckdbProfile] $ \prof -> do
                expr <-
                    expectSelectSingleItemExpr
                        =<< parseSingleChecked prof "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a DESC) FROM t"
                case locValue expr of
                    ExprCall (L _ fc) ->
                        assertEqual "within group order items" 1 (length (functionWithinGroup fc))
                    other -> assertFailure ("expected ExprCall, got " <> show other)
            mariaExpr <-
                expectSelectSingleItemExpr
                    =<< parseSingleChecked
                        mariadbProfile
                        "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a DESC) OVER () FROM t"
            case locValue mariaExpr of
                ExprCall (L _ fc) -> do
                    assertEqual "MariaDB within group order items" 1 (length (functionWithinGroup fc))
                    assertBool "MariaDB within group OVER present" (isJust (functionOver fc))
                other -> assertFailure ("expected ExprCall, got " <> show other)
            assertRejected mariadbProfile "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a DESC) FROM t"
            forM_ [sqliteProfile, mysqlProfile, clickhouseProfile] $ \prof -> do
                assertRejected prof "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a DESC) FROM t"
                assertRejected prof "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a DESC) OVER () FROM t"
        , testCase "PostgreSQL FROM ONLY t and FROM t * markers" $ do
            onlyStmt <- parseSingleChecked postgresqlProfile "SELECT * FROM ONLY t"
            case firstTableRef onlyStmt of
                Just tr -> do
                    assertEqual "tableRefOnly" True (tableRefOnly tr)
                    assertEqual "tableRefIncludeDescendants" False (tableRefIncludeDescendants tr)
                    assertEqual "no spurious alias" Nothing (tableRefAlias tr)
                Nothing -> assertFailure "expected TableRef"
            onlyParenStmt <- parseSingleChecked postgresqlProfile "SELECT * FROM ONLY (s.select) u"
            case firstTableRef onlyParenStmt of
                Just tr -> do
                    assertEqual "paren tableRefOnly" True (tableRefOnly tr)
                    assertEqual "paren tableRefIncludeDescendants" False (tableRefIncludeDescendants tr)
                    assertBool "alias u present" (isJust (tableRefAlias tr))
                Nothing -> assertFailure "expected TableRef"
            starStmt <- parseSingleChecked postgresqlProfile "SELECT * FROM t *"
            case firstTableRef starStmt of
                Just tr -> do
                    assertEqual "tableRefOnly" False (tableRefOnly tr)
                    assertEqual "tableRefIncludeDescendants" True (tableRefIncludeDescendants tr)
                Nothing -> assertFailure "expected TableRef"
            updStmt <- parseSingleChecked postgresqlProfile "UPDATE ONLY (t) SET a = 1"
            case locValue updStmt of
                StatementUpdate (L _ u) -> assertEqual "updateOnly" True (updateOnly u)
                other -> assertFailure ("expected UpdateStmt, got " <> show other)
            delStmt <- parseSingleChecked postgresqlProfile "DELETE FROM ONLY (t)"
            case locValue delStmt of
                StatementDelete (L _ d) -> assertEqual "deleteOnly" True (deleteOnly d)
                other -> assertFailure ("expected DeleteStmt, got " <> show other)
            mrgStmt <-
                parseSingleChecked
                    postgresqlProfile
                    "MERGE INTO ONLY (t) m USING ONLY (u) src ON m.a = src.a WHEN MATCHED THEN DELETE"
            case locValue mrgStmt of
                StatementMerge (L _ m) -> do
                    assertEqual "mergeOnly" True (mergeOnly m)
                    assertEqual "mergeSource only" True (tableRefOnly (locValue (mergeSource m)))
                other -> assertFailure ("expected MergeStmt, got " <> show other)
            truncStmt <-
                parseSingleChecked postgresqlProfile "TRUNCATE t1, ONLY t2, ONLY (t3), t4 *"
            case locValue truncStmt of
                StatementTruncate (L _ tr) ->
                    assertEqual
                        "truncate per-target ONLY flags"
                        [False, True, True, False]
                        (map (truncateTargetOnly . locValue) (truncateTargets tr))
                other -> assertFailure ("expected TruncateStmt, got " <> show other)
            altStmt <- parseSingleChecked postgresqlProfile "ALTER TABLE ONLY (t) ADD COLUMN c INT"
            case locValue altStmt of
                StatementAlter (L _ a) -> assertEqual "alterOnly" True (alterOnly a)
                other -> assertFailure ("expected AlterStmt, got " <> show other)
            tblStmt <- parseSingleChecked postgresqlProfile "TABLE ONLY (t)"
            case locValue tblStmt of
                StatementQuery (L _ q) -> case locValue (queryBody q) of
                    QueryBodyTable _ isOnly -> assertEqual "QueryBodyTable only" True isOnly
                    other -> assertFailure ("expected QueryBodyTable, got " <> show other)
                other -> assertFailure ("expected Query, got " <> show other)
            statStmt <- parseSingleChecked postgresqlProfile "CREATE STATISTICS s ON a FROM ONLY (t)"
            case locValue statStmt of
                StatementCreate (L _ CreateStmt {createObject = L _ (CreateStatisticsObject cs)}) ->
                    assertBool "CREATE STATISTICS FROM present" (isJust (createStatisticsFrom cs))
                other -> assertFailure ("expected CreateStatistics, got " <> show other)
            assertRejected mysqlProfile "SELECT * FROM t *"
        , testCase "MySQL/MariaDB/SQLite UPDATE and DELETE with ORDER BY and LIMIT" $ do
            upd <- parseSingleChecked mysqlProfile "UPDATE t SET a = 1 ORDER BY id LIMIT 5"
            case locValue upd of
                StatementUpdate (L _ u) -> do
                    assertEqual "update ORDER BY count" 1 (length (updateOrderBy u))
                    assertBool "update LIMIT present" (isJust (updateLimit u))
                other -> assertFailure ("expected UpdateStmt, got " <> show other)
            del <- parseSingleChecked sqliteProfile "DELETE FROM t WHERE id = 10 ORDER BY id LIMIT 5"
            case locValue del of
                StatementDelete (L _ d) -> do
                    assertEqual "delete ORDER BY count" 1 (length (deleteOrderBy d))
                    assertBool "delete LIMIT present" (isJust (deleteLimit d))
                other -> assertFailure ("expected DeleteStmt, got " <> show other)
            assertRejected postgresqlProfile "UPDATE t SET a = 1 LIMIT 1"
            assertRejected postgresqlProfile "DELETE FROM t ORDER BY id LIMIT 5"
        , testCase
            "SQLite CREATE INDEX qualifies the index, not its owner, and cannot spell key NULL ordering"
            $ do
                forM_ ["", "IF NOT EXISTS "] $ \conditional -> do
                    assertRejected sqliteProfile ("CREATE INDEX " <> conditional <> "i ON main.t(k)")
                    assertRejected sqliteProfile ("CREATE INDEX " <> conditional <> "main.i ON t(k NULLS FIRST)")
                    assertRejected sqliteProfile ("CREATE INDEX " <> conditional <> "temp.i ON t(k DESC NULLS LAST)")
                    _ <-
                        parseSingleChecked
                            sqliteProfile
                            ("CREATE INDEX " <> conditional <> "main.i ON t(k COLLATE BINARY DESC)")
                    _ <- parseSingleChecked sqliteProfile ("CREATE INDEX " <> conditional <> "temp.i ON [main.t](k)")
                    pure ()
                _ <- parseSingleChecked postgresqlProfile "CREATE INDEX i ON main.t(k DESC NULLS FIRST)"
                _ <- parseSingleChecked duckdbProfile "CREATE INDEX i ON memory.main.t(k)"
                pure ()
        , testCase "DuckDB CREATE INDEX uses an unqualified name and places USING after the owner" $ do
            assertRejected duckdbProfile "CREATE INDEX main.i ON t(k)"
            assertRejected duckdbProfile "CREATE UNIQUE INDEX memory.main.i ON t(k)"
            assertRejected duckdbProfile "CREATE OR REPLACE INDEX i USING ART ON t(k)"
            assertRejected duckdbProfile "CREATE INDEX i ON t(k) USING ART"
            _ <-
                parseSingleChecked
                    duckdbProfile
                    "CREATE UNIQUE INDEX \"main.i\" ON memory.main.t USING ART(k DESC NULLS FIRST)"
            _ <- parseSingleChecked sqliteProfile "CREATE INDEX main.i ON t(k)"
            _ <- parseSingleChecked mysqlProfile "CREATE INDEX i USING BTREE ON t(k)"
            _ <- parseSingleChecked mysqlProfile "CREATE INDEX i ON t(k) USING BTREE"
            pure ()
        , testCase "PostgreSQL CREATE AGGREGATE and CREATE INDEX function call vs MySQL prefix" $ do
            agg <-
                parseSingleChecked postgresqlProfile "CREATE AGGREGATE count(int) (SFUNC = int4pl, STYPE = int)"
            case locValue agg of
                StatementCreate (L _ CreateStmt {createObject = L _ (CreateAggregateObject ca)}) -> do
                    assertEqual "aggregate param count" 1 (length (createAggregateParams ca))
                    assertEqual "aggregate option count" 2 (length (createAggregateOptions ca))
                other -> assertFailure ("expected CreateAggregateObject, got " <> show other)
            pgIdx <- parseSingleChecked postgresqlProfile "CREATE INDEX sk ON t (b(1))"
            case locValue pgIdx of
                StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) ->
                    case map locValue (createIndexKeys ci) of
                        [IndexKeyPart (L _ (ExprCall _)) Nothing Nothing Nothing] -> pure ()
                        other -> assertFailure ("expected PostgreSQL functional index call, got " <> show other)
                other -> assertFailure ("expected CreateIndex, got " <> show other)
            myIdx <- parseSingleChecked mysqlProfile "CREATE INDEX sk ON t (b(1))"
            case locValue myIdx of
                StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) ->
                    case map locValue (createIndexKeys ci) of
                        [IndexKeyPart (L _ (ExprColumn _)) (Just _) Nothing Nothing] -> pure ()
                        other -> assertFailure ("expected MySQL index prefix length, got " <> show other)
                other -> assertFailure ("expected CreateIndex, got " <> show other)
            assertRejected mysqlProfile "CREATE INDEX sk ON t (b(1.5))"
            assertRejected mysqlProfile "CREATE INDEX sk ON t (f(b))"
            assertRejected mariadbProfile "CREATE INDEX sk ON t ((lower(b)))"
            _ <- parseSingleChecked mysqlProfile "CREATE INDEX sk ON t ((lower(b)))"
            pure ()
        , testCase
            "PostgreSQL CREATE/DROP INDEX CONCURRENTLY parses while non-PG preserves concurrently identifier"
            $ do
                pgCreate <-
                    parseSingleChecked postgresqlProfile "CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_u ON t (a)"
                case locValue pgCreate of
                    StatementCreate (L _ CreateStmt {createUnique = isUniq, createObject = L _ (CreateIndexObject ci)}) -> do
                        assertBool "CREATE UNIQUE flag" isUniq
                        assertBool "CREATE INDEX CONCURRENTLY flag" (createIndexConcurrently ci)
                        assertBool "CREATE INDEX IF NOT EXISTS flag" (createIndexIfNotExists ci)
                        assertBool "named index" (isJust (createIndexName ci))
                    other -> assertFailure ("expected CreateIndexObject, got " <> show other)
                pgUnnamed <- parseSingleChecked postgresqlProfile "CREATE INDEX CONCURRENTLY ON t (a)"
                case locValue pgUnnamed of
                    StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) -> do
                        assertBool "unnamed CONCURRENTLY flag" (createIndexConcurrently ci)
                        assertEqual "unnamed index has Nothing name" Nothing (createIndexName ci)
                    other -> assertFailure ("expected unnamed CreateIndexObject, got " <> show other)
                pgQuoted <- parseSingleChecked postgresqlProfile "CREATE INDEX \"concurrently\" ON t (a)"
                case locValue pgQuoted of
                    StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) -> do
                        assertBool "quoted concurrently is name, not modifier" (not (createIndexConcurrently ci))
                        assertBool "quoted name present" (isJust (createIndexName ci))
                    other -> assertFailure ("expected CreateIndexObject, got " <> show other)
                assertRejected postgresqlProfile "CREATE INDEX IF NOT EXISTS ON t (a)"
                assertRejected postgresqlProfile "CREATE INDEX CONCURRENTLY IF NOT EXISTS ON t (a)"

                pgDrop <-
                    parseSingleChecked postgresqlProfile "DROP INDEX CONCURRENTLY IF EXISTS idx1, idx2 CASCADE"
                case locValue pgDrop of
                    StatementDrop (L _ ds) -> do
                        assertEqual "DROP INDEX object" DropIndex (locValue (dropObject ds))
                        assertBool "DROP INDEX CONCURRENTLY flag" (dropConcurrently ds)
                        assertBool "DROP INDEX IF EXISTS flag" (dropIfExists ds)
                        assertEqual "DROP INDEX target count" 2 (length (dropNames ds))
                        assertEqual "DROP INDEX CASCADE" (Just DropCascade) (dropBehavior ds)
                    other -> assertFailure ("expected DropStmt, got " <> show other)
                pgDropQuoted <- parseSingleChecked postgresqlProfile "DROP INDEX \"concurrently\""
                case locValue pgDropQuoted of
                    StatementDrop (L _ ds) -> assertBool "quoted DROP INDEX is not CONCURRENTLY" (not (dropConcurrently ds))
                    other -> assertFailure ("expected DropStmt, got " <> show other)
                assertRejected postgresqlProfile "DROP TABLE CONCURRENTLY t"

                forM_ [sqliteProfile, mysqlProfile, mariadbProfile, duckdbProfile] $ \prof -> do
                    assertRejected prof "CREATE INDEX CONCURRENTLY idx ON t (a)"
                    assertRejected prof "DROP INDEX CONCURRENTLY idx"
                    nonPgCreate <- parseSingleChecked prof "CREATE INDEX concurrently ON t (a)"
                    case locValue nonPgCreate of
                        StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) ->
                            assertBool "non-PG concurrently is identifier" (not (createIndexConcurrently ci))
                        other -> assertFailure ("expected CreateIndexObject, got " <> show other)
                forM_ [sqliteProfile, duckdbProfile] $ \prof -> do
                    nonPgDrop <- parseSingleChecked prof "DROP INDEX concurrently"
                    case locValue nonPgDrop of
                        StatementDrop (L _ ds) ->
                            assertBool "non-PG DROP INDEX concurrently is identifier" (not (dropConcurrently ds))
                        other -> assertFailure ("expected DropStmt, got " <> show other)

                pgCond <- parseSingleChecked postgresqlProfile "CREATE INDEX IF NOT EXISTS idx_c ON t (a)"
                case locValue pgCond of
                    StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) -> do
                        assertBool "PG IF NOT EXISTS without CONCURRENTLY" (createIndexIfNotExists ci)
                        assertBool "PG non-concurrent flag false" (not (createIndexConcurrently ci))
                    other -> assertFailure ("expected CreateIndexObject, got " <> show other)

                pgIfName <- parseSingleChecked postgresqlProfile "CREATE INDEX if ON t (a)"
                case locValue pgIfName of
                    StatementCreate (L _ CreateStmt {createObject = L _ (CreateIndexObject ci)}) -> do
                        assertBool "PG unquoted if index is not IF NOT EXISTS" (not (createIndexIfNotExists ci))
                        assertBool "PG unquoted if index has name" (isJust (createIndexName ci))
                    other -> assertFailure ("expected CreateIndexObject, got " <> show other)

                forM_
                    [ ("REINDEX (CONCURRENTLY) TABLE t", True)
                    , ("REINDEX (CONCURRENTLY true) TABLE t", True)
                    , ("REINDEX (VERBOSE, CONCURRENTLY on) INDEX idx", True)
                    , ("REINDEX (CONCURRENTLY false) TABLE t", False)
                    , ("REINDEX (CONCURRENTLY 0) TABLE t", False)
                    , ("REINDEX (CONCURRENTLY 'no') INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY 'n') INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY 'f') INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY no) INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY \"false\") INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY ' false ') INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY 00) INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY fa) INDEX idx", False)
                    , ("REINDEX (CONCURRENTLY of) INDEX idx", False)
                    ]
                    $ \(sql, expectedConc) -> do
                        rdx <- parseSingleChecked postgresqlProfile sql
                        case locValue rdx of
                            StatementReindex (L _ rs) ->
                                assertEqual ("REINDEX concurrently for " <> show sql) expectedConc (reindexConcurrently rs)
                            other -> assertFailure ("expected ReindexStmt, got " <> show other)
        ]
    where
        parseSingleChecked profile sql = do
            stmt <- parseSingle profile sql
            validateStatementInvariants sql stmt
            pure stmt
        alterActionsOf (L _ (StatementAlter (L _ alt))) = map locValue (alterActions alt)
        alterActionsOf _ = []
        tableElements (L _ (StatementCreate (L _ CreateStmt {createObject = L _ (CreateTableObject table)}))) =
            map locValue (createTableElements table)
        tableElements _ = []
        firstTableRef (L _ (StatementQuery (L _ q))) = case locValue (queryBody q) of
            QueryBodySelect core -> case selectFrom core of
                Just (FromClause (L _ tr : _)) -> Just tr
                _ -> Nothing
            _ -> Nothing
        firstTableRef _ = Nothing

-- ---------------------------------------------------------------------------
-- Scripts, split units, determinism
-- ---------------------------------------------------------------------------

scriptTests :: TestTree
scriptTests =
    testGroup
        "script parsing"
        [ testCase "multi-statement SQLite script preserves comments and semicolons" $ do
            let sql =
                    BSC.pack
                        "-- lead\nCREATE TABLE t (a INTEGER);\nINSERT INTO t VALUES (1); /* gap */\nSELECT /*x*/ a FROM t;\n-- end\n"
            stmts <- parseStatements sqliteProfile sql
            assertEqual "statement count" 3 (length stmts)
            case stmts of
                [createStmt, insertStmt, selectStmt] -> do
                    assertSlice sql (locSpan createStmt) "CREATE TABLE t (a INTEGER)"
                    assertSlice sql (locSpan insertStmt) "INSERT INTO t VALUES (1)"
                    assertSlice sql (locSpan selectStmt) "SELECT /*x*/ a FROM t"
                _ -> assertFailure "expected exactly three statements"
        , testCase "empty and comment-only scripts parse to zero statements" $ do
            assertEqual "empty input" (Right (ParsedScript [])) (parseScript sqliteProfile "")
            assertEqual
                "comment-only input"
                (Right (ParsedScript []))
                (parseScript sqliteProfile "-- only a comment\n/* and a block */\n;\n")
        , testCase "parseUnit consumes exactly one split unit" $ do
            let sql = BSC.pack "SELECT 1; -- c\nSELECT 2;"
            units <- expectRight "unexpected split error" (splitSQL sqliteProfile sql)
            (firstUnit, secondUnit) <- case units of
                [u1, u2] -> pure (u1, u2)
                _ -> assertFailure ("expected two split units, got " <> show (length units))
            firstStmt <- expectRight "parseUnit 1" (parseUnit sqliteProfile firstUnit)
            secondStmt <- expectRight "parseUnit 2" (parseUnit sqliteProfile secondUnit)
            assertEqual "first unit span" (ByteSpan 0 8) (locSpan firstStmt)
            assertEqual "second unit span" (ByteSpan 15 23) (locSpan secondStmt)
            assertSlice sql (locSpan firstStmt) "SELECT 1"
            assertSlice sql (locSpan secondStmt) "SELECT 2"
        , testCase "script parsing is deterministic" $ do
            let sql =
                    BSC.pack
                        "WITH x AS (SELECT 1) SELECT * FROM x UNION ALL SELECT 2;\nSELECT count(*) FROM t;\n"
            assertEqual "repeat parse" (parseScript duckdbProfile sql) (parseScript duckdbProfile sql)
        , testCase "semicolon-only gaps do not create empty statements" $ do
            stmts <- parseStatements sqliteProfile (BSC.pack ";; SELECT 1;;; SELECT 2;;")
            assertEqual "statement count" 2 (length stmts)
        ]

-- ---------------------------------------------------------------------------
-- Real fuzz corpus
-- ---------------------------------------------------------------------------

corpusProfileFor :: FilePath -> Maybe DialectProfile
corpusProfileFor file
    | "pg_" `isPrefixOf` file = Just postgresqlProfile
    | "sqlite_" `isPrefixOf` file = Just sqliteProfile
    | "mysql_" `isPrefixOf` file = Just mysqlProfile
    | "mariadb_" `isPrefixOf` file = Just mariadbProfile
    | "duckdb_" `isPrefixOf` file = Just duckdbProfile
    | "clickhouse_" `isPrefixOf` file = Just clickhouseProfile
    | otherwise = Nothing

realFuzzCorpusTests :: TestTree
realFuzzCorpusTests =
    testCase "all 71 benchmarks/real_fuzz_corpus/*.sql parse with zero errors" $ do
        let dir = "benchmarks/real_fuzz_corpus"
        exists <- doesDirectoryExist dir
        assertBool (dir <> " directory must exist") exists
        entries <- sort . filter ((== ".sql") . takeExtension) <$> listDirectory dir
        assertEqual "expected 71 corpus files" 71 (length entries)
        forM_ entries $ \name -> do
            profile <-
                maybe
                    (assertFailure ("unknown dialect prefix for corpus file " <> name))
                    pure
                    (corpusProfileFor name)
            sql <- BS.readFile (dir </> name)
            case parseScript profile sql of
                Right (ParsedScript stmts) ->
                    assertBool (name <> ": expected at least one parsed statement") (not (null stmts))
                Left err ->
                    assertFailure (name <> ": parseScript failed with " <> show err)
