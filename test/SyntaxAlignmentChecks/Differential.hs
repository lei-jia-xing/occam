-- | Differential syntax properties and targeted SQL grammar generators.
module SyntaxAlignmentChecks.Differential (differentialFuzzTests, grammarRegressionTests) where

import Control.Monad (forM_, guard)
import Data.Aeson (Value (String))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Either (isLeft, isRight)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import ExtraEngineOracles (
    ExtraOracles (..),
    MysqlServer,
    clickhouseSyntaxCheck,
    mysqlSyntaxCheckIsolated,
 )
import Occam.Frontend.Parser (parseScript)
import Occam.Oracle.Sqlite (executeSqliteCandidate)
import Occam.Oracle.Sqlite.FFI (execSqlite, withSqliteMemory)
import Occam.Parser (SQLDialect (..))
import Occam.Parser.Dialect (
    DialectProfile (dialectId),
    clickhouseProfile,
    duckdbProfile,
    mariadbProfile,
    mysqlProfile,
    postgresqlProfile,
    sqliteProfile,
 )
import PgQueryOracle (pgQueryParseCheck)
import SyntaxAlignmentChecks.Engine (
    duckdbExtractOne,
    sqlitePrepareSyntaxCheck,
    sqliteSyntaxCheckWithSchema,
 )
import Test.QuickCheck (Gen, Property, counterexample, elements, forAll, ioProperty, oneof)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- 3. QuickCheck differential syntax fuzzing (PG, DuckDB, SQLite)
-- ---------------------------------------------------------------------------
differentialFuzzTests :: Bool -> ExtraOracles -> TestTree
differentialFuzzTests pgAvail extraOracles =
    testGroup
        "QuickCheck differential syntax fuzzing"
        ( ( if pgAvail
                then
                    [ testProperty "PostgreSQL vs libpg_query: JOIN combinations" (propPgDiff genJoinSql)
                    , testProperty
                        "PostgreSQL vs libpg_query: CREATE modifiers & objects"
                        (propPgDiff (genCreateSql PostgreSQL))
                    , testProperty "PostgreSQL vs libpg_query: row-locking clauses" (propPgDiff genRowLockSql)
                    , testProperty "PostgreSQL vs libpg_query: window & aggregate clauses" (propPgDiff genWindowAggSql)
                    , testProperty "PostgreSQL vs libpg_query: DML tails" (propPgDiff (genDmlTailSql True))
                    , testProperty
                        "PostgreSQL vs libpg_query: expressions & lexical edge cases"
                        (propPgDiff genExprLexSql)
                    , testProperty
                        "PostgreSQL vs libpg_query: special built-ins (valid & malformed)"
                        (propPgDiff (genSpecialBuiltinsSql PostgreSQL))
                    , testProperty
                        "PostgreSQL vs libpg_query: Type/Domain/Statistics DDL & SET syntax"
                        (propPgDiff (genSecondaryAndSetSql PostgreSQL))
                    , testProperty
                        "PostgreSQL vs libpg_query: ONLY (<name>) and relation_expr syntax"
                        (propPgDiff genPgRelationExprSql)
                    ]
                else []
          )
            ++ [ testProperty "DuckDB vs duckdb_extract_statements: JOIN combinations" (propDuckDiff genJoinSql)
               , testProperty
                    "DuckDB vs duckdb_extract_statements: CREATE modifiers & objects"
                    (propDuckDiff (genCreateSql DuckDB))
               , testProperty "DuckDB vs duckdb_extract_statements: row-locking clauses" (propDuckDiff genRowLockSql)
               , testProperty
                    "DuckDB vs duckdb_extract_statements: window & aggregate clauses"
                    (propDuckDiff genWindowAggSql)
               , testProperty "DuckDB vs duckdb_extract_statements: DML tails" (propDuckDiff (genDmlTailSql True))
               , testProperty
                    "DuckDB vs duckdb_extract_statements: expressions & lexical edge cases"
                    (propDuckDiff genExprLexSql)
               , testProperty
                    "DuckDB vs duckdb_extract_statements: special built-ins (valid & malformed)"
                    (propDuckDiff (genSpecialBuiltinsSql DuckDB))
               , testProperty
                    "DuckDB vs duckdb_extract_statements: Type/Domain/Statistics DDL & SET syntax"
                    (propDuckDiff (genSecondaryAndSetSql DuckDB))
               , testProperty "SQLite vs sqlite3_prepare: JOIN combinations" (propSqliteDiff genJoinSql)
               , testProperty
                    "SQLite vs sqlite3_prepare: CREATE modifiers & objects"
                    (propSqliteDiff (genCreateSql SQLite))
               , testProperty "SQLite vs sqlite3_prepare: row-locking clauses" (propSqliteDiff genRowLockSql)
               , testProperty
                    "SQLite vs sqlite3_prepare: window & aggregate clauses"
                    (propSqliteDiff genWindowAggSql)
               , testProperty "SQLite vs sqlite3_prepare: DML tails" (propSqliteDiff (genDmlTailSql False))
               , testProperty
                    "SQLite vs sqlite3_prepare: expressions & lexical edge cases"
                    (propSqliteDiff genExprLexSql)
               , testProperty
                    "SQLite vs sqlite3_prepare: special built-ins (valid & malformed)"
                    (propSqliteDiff (genSpecialBuiltinsSql SQLite))
               , testProperty
                    "SQLite vs sqlite3_prepare: rejects unsupported Type/Domain/Statistics DDL"
                    (propSqliteDiff genSecondaryDdlSql)
               , testCase "SQLite sqlitePrepareSyntaxCheck catches trailing syntax errors and long DDL prefixes" $
                    withSqliteMemory \api db -> do
                        r1 <- sqlitePrepareSyntaxCheck api db "ALTER TABLE missing ADD COLUMN x INT; SELECT (((;"
                        assertBool ("expected trailing syntax error, got " <> show r1) (isLeft r1)
                        assertBool
                            "Occam also rejects"
                            (isLeft (parseScript sqliteProfile "ALTER TABLE missing ADD COLUMN x INT; SELECT (((;"))
                        r2 <-
                            sqlitePrepareSyntaxCheck
                                api
                                db
                                "CREATE TRIGGER tr AFTER INSERT ON missing BEGIN SELECT 1; END; SELECT 2;"
                        assertBool ("trigger body should not fake END syntax error: " <> show r2) (isRight r2)
                        let longCommentDdl = "/* " <> BS.replicate 600 120 <> " */ CREATE TABLE t_long (a INT); SELECT a FROM t_long;"
                        r3 <- sqlitePrepareSyntaxCheck api db longCommentDdl
                        assertBool ("long comment DDL failed: " <> show r3) (isRight r3)
               ]
            ++ ( case oracleMySQL extraOracles of
                    Just srv ->
                        [ testProperty
                            "MySQL 8.4 vs mysqld: JOIN & LATERAL combinations"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genMySQLFamilyJoinSql)
                        , testProperty
                            "MySQL 8.4 vs mysqld: CREATE modifiers, TEMPORARY vs TEMP & objects"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv (genMySQLFamilyCreateSql MySQL))
                        , testProperty
                            "MySQL 8.4 vs mysqld: row-locking clauses"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genRowLockSql)
                        , testProperty
                            "MySQL 8.4 vs mysqld: window, WITHIN GROUP, FILTER & QUALIFY"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genMySQLFamilyWindowSql)
                        , testProperty
                            "MySQL 8.4 vs mysqld: DML tails, RETURNING & VALUES ROW"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genMySQLFamilyDmlSql)
                        , testProperty
                            "MySQL 8.4 vs mysqld: PREPARE ... FROM & expressions"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genMySQLFamilyExprSql)
                        , testProperty
                            "MySQL 8.4 vs mysqld: special built-ins (valid & malformed)"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv (genSpecialBuiltinsSql MySQL))
                        , testProperty
                            "MySQL 8.4 vs mysqld: rejects Type/Domain/Statistics DDL & SET TO"
                            (propMysqlFamilyDiff "MySQL 8.4" mysqlProfile srv genMySqlSetAndSecondarySql)
                        ]
                    Nothing -> []
               )
            ++ ( case oracleMariaDB extraOracles of
                    Just srv ->
                        [ testProperty
                            "MariaDB 11.4 vs mariadbd: JOIN & LATERAL combinations"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genMySQLFamilyJoinSql)
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: CREATE modifiers, TEMPORARY vs TEMP & SEQUENCE"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv (genMySQLFamilyCreateSql MariaDB))
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: row-locking clauses"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genRowLockSql)
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: window, WITHIN GROUP [OVER], FILTER & QUALIFY"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genMySQLFamilyWindowSql)
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: DML tails, RETURNING & VALUES ROW"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genMySQLFamilyDmlSql)
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: PREPARE ... FROM & expressions"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genMySQLFamilyExprSql)
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: special built-ins (valid & malformed)"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv (genSpecialBuiltinsSql MariaDB))
                        , testProperty
                            "MariaDB 11.4 vs mariadbd: rejects Type/Domain/Statistics DDL & SET TO"
                            (propMysqlFamilyDiff "MariaDB 11.4" mariadbProfile srv genMySqlSetAndSecondarySql)
                        ]
                    Nothing -> []
               )
            ++ [ localOption (QuickCheckTests 100) $
                    testGroup
                        "ClickHouse 26.8 vs clickhouse format"
                        [ testProperty
                            "JOIN, ASOF, ARRAY JOIN & LATERAL"
                            (propClickHouseDiff genClickHouseJoinSql)
                        , testProperty
                            "CREATE modifiers, ENGINE, SETTINGS & objects"
                            (propClickHouseDiff genClickHouseCreateSql)
                        , testProperty
                            "row-locking clauses"
                            (propClickHouseDiff genRowLockSql)
                        , testProperty
                            "window, WITHIN GROUP, FILTER & QUALIFY"
                            (propClickHouseDiff genClickHouseWindowSql)
                        , testProperty
                            "PREWHERE, SETTINGS, trailing comma & DML"
                            (propClickHouseDiff genClickHouseQueryDmlSql)
                        , testProperty
                            "::, .:, -> lambdas & lexical edge cases"
                            (propClickHouseDiff genClickHouseExprLexSql)
                        , testProperty
                            "special built-ins (valid & malformed)"
                            (propClickHouseDiff (genSpecialBuiltinsSql ClickHouse))
                        , testProperty
                            "Type/Domain/Statistics DDL & SET syntax"
                            (propClickHouseDiff (genSecondaryAndSetSql ClickHouse))
                        ]
               | oracleClickHouse extraOracles
               ]
        )

grammarRegressionTests :: Maybe ExtraOracles -> TestTree
grammarRegressionTests oracles =
    testGroup
        "Cross-dialect grammar regressions"
        ( [ checkEngine "SQLite" sqliteProfile (sqliteProbe <$ oracles) sqliteAccepted sqliteRejected
          , checkEngine "DuckDB" duckdbProfile (duckdbExtractOne <$ oracles) duckAccepted duckRejected
          , checkEngine
                "PostgreSQL"
                postgresqlProfile
                (pgQueryParseCheck <$ oracles)
                pgAccepted
                pgRejected
          , checkEngine "MySQL" mysqlProfile (mysqlSyntaxCheckIsolated <$> (oracles >>= oracleMySQL)) [] []
          , checkEngine
                "MariaDB"
                mariadbProfile
                (mysqlSyntaxCheckIsolated <$> (oracles >>= oracleMariaDB))
                []
                []
          , checkEngine
                "ClickHouse"
                clickhouseProfile
                (clickhouseSyntaxCheck <$ (oracles >>= guard . oracleClickHouse))
                clickHouseAccepted
                clickHouseRejected
          ]
            ++ [ testCase "SQLite digit separators align with SQLite 3.46 and newer" sqliteNumericSeparators
               | Just _ <- [oracles]
               ]
        )
    where
        checkEngine ::
            (Show err, Show result) =>
            String ->
            DialectProfile ->
            Maybe (ByteString -> IO (Either err result)) ->
            [ByteString] ->
            [ByteString] ->
            TestTree
        checkEngine label profile oracle accepted rejected =
            testGroup
                label
                [ testCase (BSC.unpack sql) $ do
                    let occam = parseScript profile sql
                    forM_ oracle \probe -> do
                        native <- probe sql
                        assertEqual
                            ("engine result: " <> show native <> "\nOccam result: " <> show occam)
                            expected
                            (isRight native)
                    assertEqual ("Occam result: " <> show occam) expected (isRight occam)
                | (expected, sql) <-
                    map (True,) accepted
                        ++ map (False,) (rejected ++ invalidQueryTails)
                        ++ [(dialectId profile `elem` targets, input) | (targets, input) <- dialectExamples]
                ]
        sqliteProbe sql = withSqliteMemory \api db -> do
            execSqlite api db "CREATE TABLE t(a INTEGER PRIMARY KEY,b INT UNIQUE); CREATE INDEX i ON t(b);"
            sqlitePrepareSyntaxCheck api db sql
        sqliteNumericSeparators = withSqliteMemory \api db -> do
            let query = "SELECT 1_000 + 2, 0xA_B, 1e1_0"
                occam = parseScript sqliteProfile query
            assertBool ("Occam result: " <> show occam) (isRight occam)
            version <-
                executeSqliteCandidate "SELECT sqlite_version();" >>= \case
                    Right [[String v]] -> pure v
                    other -> fail ("unexpected sqlite_version() result: " <> show other)
            native <- sqlitePrepareSyntaxCheck api db query
            case traverse (readMaybe . T.unpack) (T.splitOn "." version) of
                Just parts -> assertEqual ("engine result: " <> show native) (parts >= [3, 46, 0 :: Int]) (isRight native)
                Nothing -> assertBool ("unexpected SQLite version: " <> T.unpack version) False
        invalidQueryTails =
            [ "SELECT 1 LIMIT 1 ORDER BY 1"
            , "SELECT 1 ORDER BY 1 ORDER BY 1"
            , "SELECT 1 LIMIT 1 LIMIT 2"
            ]
        dialectExamples =
            [ ([MySQL, MariaDB, ClickHouse], "SELECT 7 DIV 2")
            , ([MySQL, MariaDB, ClickHouse], "SELECT 7 MOD 2")
            , ([MySQL, MariaDB], "SELECT 1 XOR 2")
            , ([PostgreSQL, DuckDB, MySQL, MariaDB], "SELECT 1 ^ 2")
            , ([SQLite], "SELECT 1 IS 1")
            , ([SQLite, DuckDB], "SELECT 'a' GLOB 'a'")
            , ([SQLite, DuckDB], "SELECT 'a' NOT GLOB 'a'")
            , ([PostgreSQL, DuckDB, ClickHouse], "SELECT 'a' NOT ILIKE 'A'")
            , ([SQLite, MySQL, MariaDB, ClickHouse], "SELECT 'a' REGEXP 'a'")
            , ([SQLite, MySQL, MariaDB], "SELECT 'a' NOT REGEXP 'a'")
            , ([MySQL, MariaDB], "SELECT 'a' RLIKE 'a'")
            , ([MySQL, MariaDB], "SELECT 'a' NOT RLIKE 'a'")
            , ([DuckDB], "SELECT 1 AS a UNION ALL BY NAME SELECT 2 AS b")
            , ([DuckDB], "SELECT * FROM (SELECT 1 AS a) x POSITIONAL JOIN (SELECT 2 AS b) y")
            , ([ClickHouse], "SELECT * APPLY(sum) FROM (SELECT 1 AS a) s")
            ]
        parenthesizedRowCounts =
            [ "SELECT 1 FETCH FIRST (1 + 2) ROWS ONLY"
            , "SELECT 1 OFFSET (1 + 2) ROWS"
            , "SELECT 1 OFFSET 1 + 2"
            ]
        compoundRowCounts =
            [ "SELECT 1 FETCH FIRST 1 + 2 ROWS ONLY"
            , "SELECT 1 FETCH FIRST 1::INT ROWS ONLY"
            , "SELECT 1 FETCH FIRST -(1) ROWS ONLY"
            , "SELECT 1 OFFSET 1 + 2 ROWS"
            ]
        sqliteAccepted =
            [ "SELECT 1 IS 1, 1 IS NOT 2, NULL ISNULL, NULL NOTNULL, 1 NOT NULL"
            , "SELECT 1 UNION SELECT 2 INTERSECT SELECT 2"
            , "INSERT INTO t VALUES(1,2) ON CONFLICT(a) DO NOTHING ON CONFLICT(b) DO UPDATE SET b=1"
            , "INSERT INTO t VALUES(1,2) ON CONFLICT(a) DO NOTHING ON CONFLICT DO NOTHING"
            , "SELECT * FROM t INDEXED BY i"
            , "SELECT * FROM t NOT INDEXED"
            , "UPDATE t INDEXED BY i SET (a,b) = (2,3)"
            , "DELETE FROM t NOT INDEXED"
            , "CREATE TABLE opts(a INTEGER PRIMARY KEY) STRICT, WITHOUT ROWID"
            , "CREATE TABLE opts(a INTEGER PRIMARY KEY) WITHOUT ROWID, STRICT"
            ]
        sqliteRejected =
            [ "SELECT 1__000"
            , "SELECT 0x_1"
            , "SELECT 1 OFFSET 0"
            , "SELECT 1 LIMIT ALL"
            , "SELECT 1 INTERSECT ALL SELECT 1"
            , "SELECT * FROM t INDEXED BY"
            , "SELECT * FROM t NOT INDEXED INDEXED BY i"
            , "INSERT INTO t VALUES(1,2) ON CONFLICT DO NOTHING ON CONFLICT(b) DO NOTHING"
            , "CREATE TABLE opts(a INTEGER PRIMARY KEY) STRICT WITHOUT ROWID"
            , "CREATE TABLE opts(a INTEGER PRIMARY KEY) STRICT,"
            ]
        pgAccepted =
            [ "SELECT 'abc' NOT SIMILAR TO 'd%' ESCAPE '!'"
            , "SELECT SUBSTRING('abc' SIMILAR 'a%' ESCAPE '!')"
            , "WITH RECURSIVE x(a) AS (SELECT 1 UNION ALL SELECT a+1 FROM x WHERE a<3) SEARCH DEPTH FIRST BY a SET ord SELECT * FROM x"
            , "WITH RECURSIVE x(a) AS (SELECT 1 UNION ALL SELECT a+1 FROM x WHERE a<3) CYCLE a SET flag TO 'Y' DEFAULT 'N' USING path SELECT * FROM x"
            , "INSERT INTO t (a) OVERRIDING SYSTEM VALUE VALUES (1) RETURNING WITH (OLD AS o, NEW AS n) o.a, n.a"
            , "UPDATE t SET (a,b) = (SELECT 2,3) RETURNING WITH (NEW AS n) n.a"
            , "SELECT * FROM t JOIN u ON t.a=u.a FOR UPDATE OF t FOR SHARE OF u"
            , "SELECT * FROM t FOR UPDATE LIMIT 1"
            , "SELECT 1 OFFSET 0 FETCH FIRST ROW ONLY"
            , "SELECT 1 FETCH FIRST ROW ROWS ONLY"
            , "SELECT 1 FETCH FIRST +2 ROWS ONLY"
            , "SELECT 1 FETCH FIRST (ARRAY[1,2])[1] ROWS ONLY"
            ]
                ++ parenthesizedRowCounts
        pgRejected =
            [ "INSERT t VALUES (1)"
            , "INSERT INTO t OVERRIDING SYSTEM VALUES (1)"
            , "INSERT INTO t VALUES (1) RETURNING WITH (NEW n) n.a"
            , "WITH RECURSIVE x(a) AS (SELECT 1) SEARCH DEPTH FIRST a SET ord SELECT * FROM x"
            , "WITH RECURSIVE x(a) AS (SELECT 1) CYCLE a SET flag path SELECT * FROM x"
            , "SELECT 'a' SIMILAR 'a'"
            , "SELECT 1 FETCH FIRST 2 ONLY"
            , "SELECT 1 FETCH 2 ROWS ONLY"
            , "SELECT 1 LIMIT 3 FETCH FIRST ROW ONLY"
            , "SELECT * FROM t FOR UPDATE NOWAIT SKIP LOCKED"
            ]
                ++ compoundRowCounts
        duckAccepted =
            [ "SELECT 20 // 3 * 2"
            , "SELECT * SIMILAR TO 'b' FROM t"
            , "SELECT 'abc' NOT SIMILAR TO 'd%'"
            , "SELECT (t.* EXCLUDE a) ILIKE 'B' FROM t"
            , "SELECT OVERLAY('abc', 'z', 2)"
            , "SELECT * EXCEPT (t.a, 'b',) REPLACE (1 AS c) FROM t"
            , "SELECT * EXCLUDE (t.a,) FROM t"
            , "SELECT * FROM t EXCEPT ALL (TABLE u)"
            , "CREATE OR REPLACE INDEX idx_new ON t (a)"
            , "CREATE TEMP SCHEMA s_new"
            , "CREATE TEMPORARY SCHEMA s_new"
            , "SELECT list_transform([1, 2], lambda x, i,: x + i)"
            , "SELECT 2 * 3!, -3!, (2 * 3)!"
            , "SELECT OVERLAY(s PLACING 'y' FROM 2) FROM t"
            , "SELECT EXTRACT(TIME FROM d) FROM t"
            , "SELECT EXTRACT(STRUCT FROM d) FROM t"
            , "SELECT POSITION((a = 1) IN s) FROM t"
            , "SELECT SUBSTRING(s FOR 2) FROM t"
            , "SELECT treat FROM (SELECT 1 AS treat)"
            , "SELECT main.treat(1)"
            , "SELECT \"TREAT\"(1)"
            , "SELECT 1 AS a UNION BY NAME SELECT 2 AS b"
            , "INSERT INTO t BY NAME SELECT 1 AS a"
            , "INSERT INTO t BY POSITION (a,b) VALUES (1,2)"
            , "SELECT * FROM (VALUES(1)) x(a) POSITIONAL JOIN (VALUES(2)) y(b)"
            , "UPDATE t SET (a,b) = (2,3)"
            ]
                ++ parenthesizedRowCounts
                ++ compoundRowCounts
        duckRejected =
            [ "SELECT 1 AS a UNION BY NAME ALL SELECT 2 AS b"
            , "SELECT 'abc' NOT SIMILAR TO 'd%' ESCAPE '!'"
            , "SELECT * SIMILAR 'b' FROM t"
            , "SELECT 1 AS a EXCEPT BY NAME SELECT 2 AS b"
            , "SELECT * FROM (SELECT 1 AS a) x POSITIONAL JOIN (SELECT 2 AS b) y ON true"
            , "SELECT TREAT(x AS INT) FROM t"
            , "SELECT EXTRACT()"
            , "SELECT list_transform([1, 2], lambda (x, i): x + i)"
            , "SELECT list_transform([1, 2], lambda : 2)"
            , "SELECT 3!!"
            , "SELECT SUBSTRING()"
            , "SELECT SUBSTRING(s FOR 2 FROM 1) FROM t"
            , "SELECT POSITION(a = 1 IN s) FROM t"
            , "SELECT * EXCEPT () FROM t"
            , "SELECT * EXCEPT (WHERE) FROM t"
            , "SELECT * REPLACE (1 AS a) EXCEPT (b) FROM t"
            , "CREATE OR REPLACE INDEX IF NOT EXISTS idx_new ON t (a)"
            , "SELECT EXTRACT(CASE FROM d) FROM t"
            , "SELECT OVERLAY()"
            , "SELECT OVERLAY(s PLACING 'y', 2) FROM t"
            , "SELECT TREAT(x, INT) FROM t"
            , "SELECT 1 FETCH FIRST 1 + ROWS ONLY"
            ]
        clickHouseAccepted =
            [ "SELECT * APPLY(sum) FROM t"
            , "SELECT t.* APPLY(sum,'prefix') EXCEPT(a) APPLY(x -> x+1) FROM t"
            , "SELECT * FROM t PREWHERE a=1 WHERE b=2"
            ]
        clickHouseRejected =
            [ "SELECT * FROM t WHERE b=2 PREWHERE a=1"
            , "SELECT * APPLY(3) FROM t"
            , "SELECT * APPLY() FROM t"
            , "SELECT * APPLY(sum, 3) FROM t"
            , "SELECT (20 // 3)"
            ]

propPgDiff :: Gen ByteString -> Property
propPgDiff = syntaxProperty "libpg_query" postgresqlProfile pgQueryParseCheck

propDuckDiff :: Gen ByteString -> Property
propDuckDiff = syntaxProperty "DuckDB" duckdbProfile duckdbExtractOne

propSqliteDiff :: Gen ByteString -> Property
propSqliteDiff = syntaxProperty "SQLite" sqliteProfile sqliteSyntaxCheckWithSchema

propMysqlFamilyDiff :: String -> DialectProfile -> MysqlServer -> Gen ByteString -> Property
propMysqlFamilyDiff label profile server =
    syntaxProperty label profile (mysqlSyntaxCheckIsolated server)

propClickHouseDiff :: Gen ByteString -> Property
propClickHouseDiff = syntaxProperty "ClickHouse" clickhouseProfile clickhouseSyntaxCheck

syntaxProperty ::
    (Show err, Show result) =>
    String ->
    DialectProfile ->
    (ByteString -> IO (Either err result)) ->
    Gen ByteString ->
    Property
syntaxProperty label profile oracle gen = forAll gen \sql -> ioProperty do
    let parsed = parseScript profile sql
    native <- oracle sql
    pure $
        counterexample
            ( label
                <> " differential mismatch:\n  SQL: "
                <> BSC.unpack sql
                <> "\n  Occam: "
                <> show parsed
                <> "\n  "
                <> label
                <> ": "
                <> show native
            )
            (isRight parsed == isRight native)

-- ---------------------------------------------------------------------------
-- Targeted SQL grammar surface generators
-- ---------------------------------------------------------------------------

genJoinSql :: Gen ByteString
genJoinSql = do
    aliasPrefix <- elements ["", " AS t1"]
    joinPrefix <-
        elements
            [ "JOIN"
            , "INNER JOIN"
            , "LEFT JOIN"
            , "LEFT OUTER JOIN"
            , "RIGHT JOIN"
            , "FULL OUTER JOIN"
            , "CROSS JOIN"
            , "NATURAL JOIN"
            , "NATURAL INNER JOIN"
            , "NATURAL LEFT JOIN"
            , "NATURAL RIGHT JOIN"
            , "NATURAL FULL JOIN"
            , "ASOF JOIN"
            , "ASOF LEFT JOIN"
            , "ASOF RIGHT JOIN"
            ]
    let lhsRef = if BS.null aliasPrefix then "t" else "t1"
    cond <-
        elements
            [ ""
            , " ON " <> lhsRef <> ".a = u.a"
            , " USING (a)"
            ]
    pure ("SELECT 1 FROM t" <> aliasPrefix <> " " <> joinPrefix <> " u" <> cond <> ";")

genCreateSql :: SQLDialect -> Gen ByteString
genCreateSql dialect = do
    -- DuckDB's PG-derived gram.y accepts UNLOGGED in OptTemp even though DuckDB
    -- rejects unlogged relations at bind time; PG gram.y also shares OptTemp on VIEW.
    modifier <-
        elements $
            ["", "TEMP ", "TEMPORARY ", "OR REPLACE "]
                ++ ["UNLOGGED " | dialect `elem` [PostgreSQL, SQLite]]
    obj <-
        elements $
            [ "TABLE t_new (a INT, b TEXT)"
            , "INDEX idx_new ON t (a)"
            , "SEQUENCE seq_new"
            , "SCHEMA s_new"
            , "STATISTICS st_new ON a, b FROM t"
            , "POLICY p_new ON t FOR SELECT USING (a > 0)"
            , "RULE r_new AS ON INSERT TO t DO NOTHING"
            , "MACRO m_new(x) AS x + 1"
            ]
                ++ ["VIEW v_new AS SELECT a FROM t" | not (dialect == PostgreSQL && modifier == "UNLOGGED ")]
    pure ("CREATE " <> modifier <> obj <> ";")

genRowLockSql :: Gen ByteString
genRowLockSql = do
    orderPart <- elements ["", " ORDER BY a"]
    limitPart <- elements ["", " LIMIT 1"]
    lockClause <-
        elements
            [ ""
            , " FOR UPDATE"
            , " FOR SHARE"
            , " FOR NO KEY UPDATE"
            , " FOR KEY SHARE"
            , " FOR UPDATE NOWAIT"
            , " FOR UPDATE SKIP LOCKED"
            , " FOR SHARE OF t"
            ]
    pure ("SELECT a FROM t" <> orderPart <> limitPart <> lockClause <> ";")

genWindowAggSql :: Gen ByteString
genWindowAggSql =
    oneof
        [ do
            filterPart <- elements ["", " FILTER (WHERE a > 0)"]
            overPart <-
                elements
                    [ ""
                    , " OVER ()"
                    , " OVER (PARTITION BY a ORDER BY b DESC NULLS LAST)"
                    , " OVER (ORDER BY a ASC NULLS FIRST)"
                    ]
            pure ("SELECT count(a)" <> filterPart <> overPart <> " FROM t;")
        , do
            nulls <- elements ["", " NULLS FIRST", " NULLS LAST"]
            pure ("SELECT a, b FROM t ORDER BY a DESC" <> nulls <> ";")
        , do
            qualify <- elements ["", " QUALIFY rn = 1"]
            pure ("SELECT a, row_number() OVER (ORDER BY a) AS rn FROM t" <> qualify <> ";")
        , pure "SELECT percentile_disc(0.5) WITHIN GROUP (ORDER BY a) FROM t;"
        ]

genDmlTailSql :: Bool -> Gen ByteString
genDmlTailSql includeUpdateOrderLimit =
    genDmlTailSqlWith includeUpdateOrderLimit ["", " USING u"]

genDmlTailSqlWith :: Bool -> [ByteString] -> Gen ByteString
genDmlTailSqlWith includeUpdateOrderLimit usingOptions =
    oneof
        [ do
            conflict <-
                elements
                    [ ""
                    , " ON CONFLICT DO NOTHING"
                    , " ON CONFLICT (a) DO UPDATE SET b = excluded.b"
                    ]
            ret <- elements ["", " RETURNING a"]
            pure ("INSERT INTO t (a, b) VALUES (1, 2)" <> conflict <> ret <> ";")
        , do
            fromPart <- elements ["", " FROM u"]
            wherePart <- elements ["", " WHERE t.a = 1"]
            orderLimit <-
                if includeUpdateOrderLimit
                    then elements ["", " ORDER BY a LIMIT 1"]
                    else pure ""
            ret <- elements ["", " RETURNING a"]
            pure ("UPDATE t SET b = 2" <> fromPart <> wherePart <> orderLimit <> ret <> ";")
        , do
            usingPart <- elements usingOptions
            wherePart <- elements ["", " WHERE t.a = 1"]
            orderLimit <-
                if includeUpdateOrderLimit
                    then elements ["", " ORDER BY a LIMIT 1"]
                    else pure ""
            ret <- elements ["", " RETURNING a"]
            pure ("DELETE FROM t" <> usingPart <> wherePart <> orderLimit <> ret <> ";")
        ]

genExprLexSql :: Gen ByteString
genExprLexSql =
    elements
        [ "SELECT CAST(a AS INT) FROM t;"
        , "SELECT TRY_CAST(a AS INT) FROM t;"
        , "SELECT a::INT FROM t;"
        , "SELECT $tag$hello 'world'$tag$;"
        , "SELECT $$plain 'dollar'$$;"
        , "SELECT E'line\\nbreak' || 'x';"
        , "SELECT /* outer /* inner */ still comment */ 1;"
        , "SELECT a || b FROM t;"
        , "SELECT DISTINCT ON (a) a, b FROM t ORDER BY a, b;"
        , "SELECT a FROM t LIMIT 1 OFFSET 0;"
        , "SELECT a FROM t LIMIT 0, 1;"
        , "FROM t SELECT a;"
        , "SELECT * EXCLUDE (a) FROM t;"
        , "SELECT * EXCEPT (a) FROM t;"
        , "SELECT [x + 1 FOR x IN [1, 2] IF x > 0];"
        , "COMMENT ON TABLE t IS 'note';"
        , "REINDEX TABLE t;"
        ]

genMySQLFamilyJoinSql :: Gen ByteString
genMySQLFamilyJoinSql =
    oneof
        [ genJoinSql
        , do
            lat <- elements ["LATERAL ", ""]
            alias <- elements ["s", "AS s"]
            pure ("SELECT 1 FROM t, " <> lat <> "(SELECT 1 AS a) " <> alias <> ";")
        ]

genMySQLFamilyCreateSql :: SQLDialect -> Gen ByteString
genMySQLFamilyCreateSql dialect = do
    modifier <- elements ["", "TEMP ", "TEMPORARY ", "OR REPLACE ", "UNLOGGED "]
    let _ = dialect
    obj <-
        elements
            [ "TABLE t_new (a INT, b TEXT)"
            , "TABLE t_part (id INT) PARTITION BY HASH(id) PARTITIONS 4"
            , "TABLE t_ver (id INT, s TIMESTAMP(6) GENERATED ALWAYS AS ROW START, e TIMESTAMP(6) GENERATED ALWAYS AS ROW END, PERIOD FOR SYSTEM_TIME (s, e)) WITH SYSTEM VERSIONING"
            , "INDEX idx_new ON t (a)"
            , "INDEX idx_expr ON t ((a + 1))"
            , "INDEX idx_call ON t (f(a))"
            , "INDEX idx_float ON t (a(1.5))"
            , "SEQUENCE seq_new"
            , "SCHEMA s_new"
            , "VIEW v_new AS SELECT a FROM t"
            , "MACRO m_new(x) AS x + 1"
            ]
    pure ("CREATE " <> modifier <> obj <> ";")

genMySQLFamilyWindowSql :: Gen ByteString
genMySQLFamilyWindowSql =
    oneof
        [ genWindowAggSql
        , elements
            [ "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a) FROM t;"
            , "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a) OVER () FROM t;"
            , "SELECT percentile_disc(0.5) WITHIN GROUP (ORDER BY a) OVER (PARTITION BY b) FROM t;"
            , "SELECT abs(a) OVER (PARTITION BY b) FROM t;"
            , "SELECT sum(a) OVER (PARTITION BY b) FROM t;"
            ]
        ]

genMySQLFamilyDmlSql :: Gen ByteString
genMySQLFamilyDmlSql =
    oneof
        [ genDmlTailSqlWith True ["", " USING t JOIN u ON t.a = u.a"]
        , do
            wherePart <- elements ["", " WHERE t.a = 1"]
            orderLimit <- elements ["", " ORDER BY a LIMIT 1"]
            ret <- elements ["", " RETURNING a"]
            pure ("DELETE t FROM t JOIN u ON t.a = u.a" <> wherePart <> orderLimit <> ret <> ";")
        , do
            rowKw <- elements ["", "ROW"]
            dup <- elements ["", " ON DUPLICATE KEY UPDATE b = 3"]
            ret <- elements ["", " RETURNING a"]
            pure ("INSERT INTO t (a, b) VALUES " <> rowKw <> "(1, 2)" <> dup <> ret <> ";")
        ]

genMySQLFamilyExprSql :: Gen ByteString
genMySQLFamilyExprSql =
    elements
        [ "SELECT CAST(a AS CHAR) FROM t;"
        , "SELECT a::INT FROM t;"
        , "SELECT /* outer /* inner */ still comment */ 1;"
        , TE.encodeUtf8 "SELECT _utf8mb4'h\xe9llo';"
        , "SELECT a FROM t LIMIT 0, 1;"
        , "SELECT a FROM t LIMIT 1 OFFSET 0;"
        , "PREPARE s1 FROM 'SELECT 1';"
        , "PREPARE s2 FROM CONCAT('SELECT ', 1);"
        , "RESET foreign_key_checks;"
        , "SET GLOBAL @@session.autocommit = 0;"
        , "DO 1 + 1, 2;"
        , "CALL p(1);"
        , "CALL p;"
        , "DROP TABLE IF EXISTS t1_missing, t2_missing;"
        , "SELECT * EXCLUDE (a) FROM t;"
        ]

genClickHouseJoinSql :: Gen ByteString
genClickHouseJoinSql =
    oneof
        [ do
            globalPart <- elements ["", "GLOBAL "]
            strictPart <- elements ["", "ANY ", "ALL ", "SEMI ", "ANTI "]
            joinKind <-
                elements
                    [ "INNER JOIN"
                    , "LEFT JOIN"
                    , "RIGHT JOIN"
                    , "FULL OUTER JOIN"
                    , "CROSS JOIN"
                    , "ASOF JOIN"
                    , "LEFT ASOF JOIN"
                    , "ASOF LEFT JOIN"
                    ]
            cond <- elements ["", " ON t.a = u.a", " USING (a)"]
            pure ("SELECT 1 FROM t " <> globalPart <> strictPart <> joinKind <> " u" <> cond <> ";")
        , elements
            [ "SELECT 1 FROM t NATURAL JOIN u ON t.a = u.a;"
            , "SELECT 1 FROM t NATURAL JOIN u;"
            , "SELECT 1 FROM t, LATERAL (SELECT 1) AS s;"
            , "SELECT a, x FROM t ARRAY JOIN [1, 2] AS x;"
            , "SELECT a, x FROM t LEFT ARRAY JOIN [1, 2] AS x;"
            ]
        ]

genClickHouseCreateSql :: Gen ByteString
genClickHouseCreateSql =
    oneof
        [ do
            modifier <- elements ["", "TEMP ", "TEMPORARY ", "OR REPLACE ", "UNLOGGED "]
            obj <-
                elements
                    [ "TABLE t_ch (a Int32, b String) ENGINE = MergeTree ORDER BY a SETTINGS index_granularity = 8192"
                    , "TABLE t_ch_pk (a Int32 PRIMARY KEY, b String)"
                    , "TABLE t_ch_gen (a Int32, b Int32 MATERIALIZED a + 1 CODEC(LZ4), c Int32 ALIAS a + b) ENGINE = MergeTree ORDER BY a"
                    , "VIEW v_ch AS SELECT a FROM t"
                    , "MATERIALIZED VIEW mv_ch TO t AS SELECT a FROM u"
                    , "DICTIONARY dict_ch (id UInt64, v String) PRIMARY KEY id SOURCE(HTTP(url 'http://localhost')) LAYOUT(FLAT()) LIFETIME(1)"
                    , "SEQUENCE seq_ch"
                    , "DATABASE db_ch"
                    , "FUNCTION fn_ch AS (x) -> x + 1"
                    , "MACRO m_ch(x) AS x + 1"
                    , "TYPE mood_ch AS ENUM ('a', 'b')"
                    ]
            pure ("CREATE " <> modifier <> obj <> ";")
        , elements
            [ "DROP MATERIALIZED VIEW mv_ch;"
            , "DROP VIEW v_ch SYNC;"
            , "DROP DICTIONARY IF EXISTS dict_ch SYNC;"
            , "EXCHANGE TABLES t AND u;"
            , "EXISTS TABLE t;"
            , "DESCRIBE numbers(5);"
            ]
        ]

genClickHouseWindowSql :: Gen ByteString
genClickHouseWindowSql =
    oneof
        [ genWindowAggSql
        , elements
            [ "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a) OVER () FROM t;"
            , "SELECT count(a) FILTER (WHERE b > 0) FROM t;"
            ]
        ]

genClickHouseQueryDmlSql :: Gen ByteString
genClickHouseQueryDmlSql =
    elements
        [ "SELECT a FROM t PREWHERE a > 0 WHERE b > 0 SETTINGS max_threads = 1 FORMAT Null;"
        , "SELECT a, FROM t;"
        , "SELECT a AS x, FROM t;"
        , "SELECT a FROM t LIMIT 0, 1;"
        , "SELECT a FROM t LIMIT 1 OFFSET 0;"
        , "SELECT a, count(*) FROM t GROUP BY a WITH TOTALS LIMIT 2 OFFSET 1 BY a LIMIT 5;"
        , "SELECT a FROM t LIMIT 5 LIMIT 2 BY a;"
        , "FROM t SELECT a;"
        , "INSERT INTO t (a, b) VALUES (1, 2);"
        , "INSERT INTO t (a, b) SETTINGS async_insert = 1 FORMAT Values (1, 2);"
        , "INSERT INTO t (a, b) SELECT a, b FROM u;"
        , "INSERT INTO t (a, b) SELECT a, b FROM u ON CONFLICT DO NOTHING;"
        , "INSERT INTO t (a, b) SELECT a, b FROM u RETURNING a;"
        , "ALTER TABLE t UPDATE b = 2 WHERE a = 1;"
        , "ALTER TABLE t DELETE WHERE a = 1;"
        , "OPTIMIZE TABLE t FINAL;"
        ]

genClickHouseExprLexSql :: Gen ByteString
genClickHouseExprLexSql =
    elements
        [ "SELECT CAST(a, 'Int32') FROM t;"
        , "SELECT a::Int32 FROM t;"
        , "SELECT data.:Int64 FROM t;"
        , "SELECT * EXCEPT (a) FROM t;"
        , "SELECT * EXCLUDE (a) FROM t;"
        , "SELECT * REPLACE (a + 1 AS a) EXCEPT (b) FROM t;"
        , "SELECT arrayMap(x -> x + 1, [1, 2, 3]);"
        , "SELECT arrayMap((x, y) -> x + y, [1, 2], [3, 4]);"
        , "SELECT $tag$hello 'world'$tag$;"
        , "SELECT $$plain 'dollar'$$;"
        , "SELECT E'line\\nbreak';"
        , "SELECT /* outer /* inner */ still comment */ 1;"
        , "SELECT DISTINCT ON (a) a, b FROM t ORDER BY a, b;"
        ]

genSpecialBuiltinsSql :: SQLDialect -> Gen ByteString
genSpecialBuiltinsSql dialect =
    elements $
        [ "SELECT NORMALIZE(s) FROM t;"
        , "SELECT NORMALIZE(s, NFC) FROM t;"
        , "SELECT NORMALIZE(s, BAD_FORM) FROM t;"
        , "SELECT NORMALIZE(s, NFC, 1) FROM t;"
        , "SELECT NORMALIZE() FROM t;"
        , "SELECT 1 FROM t WHERE s IS NOT NFKD NORMALIZED;"
        , "SELECT TREAT(x, y) FROM t;"
        , "SELECT TREAT() FROM t;"
        , "SELECT EXTRACT(YEAR FROM d) FROM t;"
        , "SELECT EXTRACT('YEAR' FROM d) FROM t;"
        , "SELECT EXTRACT(123 FROM d) FROM t;"
        , "SELECT EXTRACT() FROM t;"
        , "SELECT EXTRACT(YEAR) FROM t;"
        , "SELECT EXTRACT(s, 'a.*') FROM t;"
        , "SELECT SUBSTRING(s FROM 1 FOR 3) FROM t;"
        , "SELECT SUBSTRING(s FROM 1) FROM t;"
        , "SELECT SUBSTRING(s FOR 2) FROM t;"
        , "SELECT SUBSTRING(s SIMILAR 'a%' ESCAPE '#') FROM t;"
        , "SELECT SUBSTRING(s SIMILAR 'a%') FROM t;"
        , "SELECT SUBSTRING(s, 1, 2) FROM t;"
        , "SELECT SUBSTRING(s, 1, 2, 3) FROM t;"
        , "SELECT SUBSTRING(s) FROM t;"
        , "SELECT SUBSTR(s FROM 1 FOR 2) FROM t;"
        , "SELECT SUBSTR(s) FROM t;"
        , "SELECT TRIM(LEADING 'x' FROM s) FROM t;"
        , "SELECT TRIM(LEADING FROM s) FROM t;"
        , "SELECT TRIM(FROM s) FROM t;"
        , "SELECT TRIM('x' FROM s) FROM t;"
        , "SELECT TRIM(LEADING FROM s, 'x') FROM t;"
        , "SELECT TRIM('x' FROM s, 'y') FROM t;"
        , "SELECT TRIM(s, 'x') FROM t;"
        , "SELECT TRIM(s) FROM t;"
        , "SELECT OVERLAY(s PLACING 'y' FROM 2 FOR 1) FROM t;"
        , "SELECT OVERLAY(s, 'y', 2) FROM t;"
        , "SELECT OVERLAY() FROM t;"
        , "SELECT POSITION('a', s) FROM t;"
        , "SELECT POSITION() FROM t;"
        , "SELECT POSITION(s) FROM t;"
        , "SELECT XMLSERIALIZE(DOCUMENT s AS text NO INDENT) FROM t;"
        , "SELECT XMLSERIALIZE(DOCUMENT s AS text INDENT) FROM t;"
        , "SELECT XMLSERIALIZE(DOCUMENT s AS text NO) FROM t;"
        , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT PATH 'c' NOT NULL) AS xt;"
        , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT PATH 'c' NOT NULL NULL) AS xt;"
        , "SELECT JSON_OBJECT('k' VALUE v FORMAT JSON) FROM t;"
        , "SELECT JSON_OBJECT('k' VALUE v, 'x') FROM t;"
        , "SELECT JSON_OBJECT('k' VALUE v NULL ON NULL WITH UNIQUE KEYS RETURNING jsonb) FROM t;"
        , "SELECT JSON_OBJECT(RETURNING CHAR) FROM t;"
        , "SELECT JSON_OBJECT(NULL ON NULL) FROM t;"
        , "SELECT JSON_OBJECT('k', v RETURNING jsonb) FROM t;"
        , "SELECT JSON_OBJECT('k', v) FROM t;"
        , "SELECT JSON_ARRAY(1, 2 ABSENT ON NULL) FROM t;"
        , "SELECT JSON_ARRAY(RETURNING CHAR) FROM t;"
        , "SELECT JSON_ARRAY(NULL ON NULL) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' EMPTY ON ERROR) FROM t;"
        , "SELECT JSON_VALUE(doc FORMAT JSON, '$.a' RETURNING INT DEFAULT 0 ON EMPTY ERROR ON ERROR) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a', 1) FROM t;"
        , "SELECT JSON_VALUE(doc) FROM t;"
        , "SELECT JSON_EXISTS(doc, '$.a' FALSE ON ERROR) FROM t;"
        , "SELECT JSON_EXISTS(doc, '$.a' WITH WRAPPER) FROM t;"
        , "SELECT JSON_EXISTS(doc, '$.a' RETURNING INT) FROM t;"
        , "SELECT JSON_EXISTS(doc, '$.a', 1) FROM t;"
        , "SELECT JSON_QUERY(doc FORMAT JSON, '$.*' WITH CONDITIONAL WRAPPER OMIT QUOTES) FROM t;"
        , "SELECT JSON_QUERY(doc, '$.a', 1) FROM t;"
        , "SELECT JSON_OBJECTAGG(k : v FORMAT JSON) FROM t;"
        , "SELECT JSON_OBJECTAGG(k, v) FROM t;"
        , "SELECT JSON_OBJECTAGG(k) FROM t;"
        , "SELECT JSON_ARRAYAGG(v FORMAT JSON) FROM t;"
        , "SELECT JSON_ARRAYAGG(v ORDER BY v) FROM t;"
        , "SELECT JSON_ARRAYAGG(v, a) FROM t;"
        , "SELECT JSON_ARRAYAGG() FROM t;"
        , "SELECT JSON_SCALAR(1) FROM t;"
        , "SELECT JSON_SCALAR(1 RETURNING INT) FROM t;"
        , "SELECT JSON_SCALAR(1, 2) FROM t;"
        , "SELECT JSON_SERIALIZE(doc FORMAT JSON) FROM t;"
        , "SELECT JSON_SERIALIZE(doc, 2) FROM t;"
        , "SELECT EXTRACT(TIME FROM d) FROM t;"
        , "SELECT EXTRACT(FOO FROM d) FROM t;"
        , "SELECT SUBSTRING(s FOR 2 FROM 1) FROM t;"
        , "SELECT SUBSTRING(a = b FROM 1) FROM t;"
        , "SELECT SUBSTRING(DISTINCT s, 1) FROM t;"
        , "SELECT TRIM(DISTINCT s) FROM t;"
        , "SELECT TRIM(LEADING 'x' FROM s, 'y') FROM t;"
        , "SELECT OVERLAY(s, 'y', 2 ORDER BY s) FROM t;"
        , "SELECT ABS(DISTINCT a) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' RETURNING INT) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' RETURNING SIGNED INT) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' ERROR ON ERROR NULL ON EMPTY) FROM t;"
        , "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY DEFAULT 0 ON EMPTY) FROM t;"
        , "SELECT JSON_ARRAYAGG(DISTINCT v ORDER BY v LIMIT 1) FROM t;"
        , "SELECT JSON_ARRAYAGG(ALL v) FROM t;"
        , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT '$.a')) AS jt;"
        , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT EXISTS PATH '$.a' ERROR ON ERROR)) AS jt;"
        , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a') ERROR ON ERROR) AS jt;"
        , "SELECT * FROM XMLTABLE('//a' PASSING doc) AS xt;"
        , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT NOT NULL DEFAULT 0 PATH 'c') AS xt;"
        , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT NOT NULL NULL) AS xt;"
        ]
            -- ClickHouse allows `func(arg AS alias)` in ordinary calls; MySQL/MariaDB reserve INT
            -- as a type keyword in bare argument position; SQLite parses `POSITION('a' IN s)` and
            -- `POSITION(a = 1 IN s)` as `... IN table_s` and checks scalar arity on SUBSTRING()/TRIM()
            -- at prepare time.
            ++ ["SELECT TREAT(x AS INT) FROM t;" | dialect /= ClickHouse]
            ++ ["SELECT TREAT(x, INT) FROM t;" | dialect `notElem` [MySQL, MariaDB]]
            ++ [ sql
               | dialect /= SQLite
               , sql <-
                    [ "SELECT POSITION('a' IN s) FROM t;"
                    , "SELECT POSITION(a = 1 IN s) FROM t;"
                    , "SELECT SUBSTRING() FROM t;"
                    , "SELECT TRIM() FROM t;"
                    , "SELECT GROUP_CONCAT(DISTINCT a ORDER BY b DESC SEPARATOR ';') FROM t;"
                    , "SELECT GROUP_CONCAT(a SEPARATOR ',') FROM t;"
                    , "SELECT GROUP_CONCAT(a SEPARATOR NULL) FROM t;"
                    , "SELECT GROUP_CONCAT(a SEPARATOR 123) FROM t;"
                    , "SELECT GROUP_CONCAT(a SEPARATOR _utf8mb4',') FROM t;"
                    , "SELECT GROUP_CONCAT(a ORDER BY a LIMIT 2) FROM t;"
                    , "SELECT GROUP_CONCAT(a SEPARATOR ',' LIMIT 2 OFFSET 1) FROM t;"
                    , "SELECT GROUP_CONCAT(a LIMIT 2 SEPARATOR ',') FROM t;"
                    , "SELECT MAX(a SEPARATOR ',') FROM t;"
                    ]
               ]
            ++ ["SELECT PASSWORD('abc');" | dialect == MariaDB]
            ++ ["SELECT EXTRACT(DAY FROM d) OVER () FROM t;" | dialect /= PostgreSQL]
            ++ [ "SELECT EXTRACT(DAY FROM d) FILTER (WHERE a > 0) FROM t;"
               | dialect `elem` [MySQL, MariaDB, ClickHouse]
               ]

genSecondaryDdlSql :: Gen ByteString
genSecondaryDdlSql =
    elements
        [ "CREATE TYPE mood AS ENUM ('a', 'b');"
        , "CREATE TYPE IF NOT EXISTS mood AS ENUM ('a');"
        , "CREATE OR REPLACE TEMP TYPE IF NOT EXISTS dyn_e AS ENUM (SELECT a FROM t);"
        , "CREATE TYPE st_t AS STRUCT(a INT, b TEXT);"
        , "CREATE TYPE un_t AS UNION(a INT, b TEXT);"
        , "CREATE TYPE comp AS (a INT, b TEXT);"
        , "CREATE TYPE shell_t;"
        , "ALTER TYPE IF EXISTS mood ADD VALUE 'c';"
        , "ALTER TYPE mood ADD VALUE IF NOT EXISTS 'c' AFTER 'b';"
        , "ALTER TYPE comp ADD ATTRIBUTE c TEXT CASCADE;"
        , "ALTER TYPE mood RENAME VALUE 'a' TO 'b', ADD VALUE 'c';"
        , "DROP TYPE IF EXISTS mood;"
        , "CREATE DOMAIN posint AS INT CHECK (VALUE > 0) NOT NULL;"
        , "CREATE DOMAIN bad_d AS INT CHECK (VALUE > 0) NOT VALID;"
        , "ALTER DOMAIN posint ADD CONSTRAINT c1 CHECK (VALUE < 100) NOT VALID;"
        , "ALTER DOMAIN IF EXISTS posint DROP DEFAULT;"
        , "DROP DOMAIN IF EXISTS d1, d2 CASCADE;"
        , "CREATE STATISTICS IF NOT EXISTS s0 ON a, b FROM t;"
        , "CREATE STATISTICS ON (a + 1), b FROM ONLY t;"
        , "CREATE STATISTICS ON (a + 1), b FROM ONLY (t);"
        , "CREATE STATISTICS s_sel ON a FROM ONLY (s.select);"
        , "CREATE STATISTICS s_bad ON a FROM ONLY (select.t);"
        , "CREATE STATISTICS s_nofrom ON a;"
        , "CREATE STATISTICS ON (a + 1), b FROM t *;"
        , "CREATE STATISTICS ON (a + 1), b FROM ONLY t *;"
        , "ALTER STATISTICS IF EXISTS s0 SET STATISTICS -1;"
        , "ALTER STATISTICS IF EXISTS s0 RENAME TO s1;"
        , "DROP STATISTICS IF EXISTS s0;"
        ]

genSecondaryAndSetSql :: SQLDialect -> Gen ByteString
genSecondaryAndSetSql _dialect =
    oneof
        [ genSecondaryDdlSql
        , elements
            [ "SET SESSION my_var = 1;"
            , "SET LOCAL my_var = 1;"
            , "SET GLOBAL my_var = 1;"
            , "SET my_var TO 1;"
            , "SET my_var = ON;"
            , "SET my_var = OFF;"
            , "SET my_var = YES;"
            , "SET my_var = NO;"
            , "SET my_var = MEMORY;"
            , "SET my_var = ALL;"
            , "SET my_var = NONE;"
            , "SET my_var = 1, other_var = 'ok';"
            ]
        ]

genMySqlSetAndSecondarySql :: Gen ByteString
genMySqlSetAndSecondarySql =
    oneof
        [ genSecondaryDdlSql
        , elements
            [ "SET x TO 1;"
            , "SET GLOBAL @@session.autocommit = 0;"
            ]
        ]

genPgRelationExprSql :: Gen ByteString
genPgRelationExprSql =
    elements
        [ "SELECT * FROM ONLY t;"
        , "SELECT * FROM ONLY (t);"
        , "SELECT * FROM ONLY (s.select);"
        , "SELECT * FROM ONLY (select.t);"
        , "SELECT * FROM ONLY (\"SELECT\");"
        , "SELECT * FROM ONLY t *;"
        , "SELECT * FROM ONLY (t) *;"
        , "SELECT * FROM ONLY f();"
        , "SELECT * FROM ONLY (SELECT 1);"
        , "SELECT * FROM ONLY;"
        , "SELECT * FROM ONLY AS a;"
        , "SELECT * FROM LATERAL ONLY (t);"
        , "TABLE ONLY t;"
        , "TABLE ONLY (t);"
        , "TABLE t *;"
        , "TABLE ONLY t *;"
        , "UPDATE ONLY (t) SET a = 1;"
        , "UPDATE ONLY t * SET a = 1;"
        , "DELETE FROM ONLY (t);"
        , "DELETE FROM ONLY t *;"
        , "MERGE INTO ONLY (t) m USING ONLY (u) src ON m.a = src.a WHEN MATCHED THEN DELETE;"
        , "MERGE INTO t * m USING u src ON m.a = src.a WHEN MATCHED THEN DELETE;"
        , "MERGE INTO ONLY t * m USING u src ON m.a = src.a WHEN MATCHED THEN DELETE;"
        , "TRUNCATE ONLY (t);"
        , "TRUNCATE t1, ONLY t2, ONLY (t3), t4 *;"
        , "TRUNCATE ONLY t *;"
        , "TRUNCATE t1, ONLY (t2) *;"
        , "ALTER TABLE ONLY (t) ADD COLUMN c INT;"
        , "ALTER TABLE IF EXISTS ONLY (t) RENAME TO t2;"
        , "ALTER TABLE t * ADD COLUMN c INT;"
        , "ALTER TABLE ONLY t * ADD COLUMN c INT;"
        , "ANALYZE ONLY t;"
        , "ANALYZE ONLY (t) (a);"
        , "ANALYZE ONLY t *;"
        , "VACUUM ONLY (t);"
        , "VACUUM ONLY t *;"
        , "CREATE INDEX idx ON ONLY (t) (a);"
        , "CREATE INDEX idx ON t * (a);"
        , "CREATE INDEX idx ON ONLY t * (a);"
        , "CREATE INDEX idx ON ONLY (a);"
        , "CREATE STATISTICS s ON a FROM ONLY (t);"
        , "CREATE STATISTICS s ON a;"
        ]
