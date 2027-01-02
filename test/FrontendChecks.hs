module FrontendChecks (tests) where

import Control.Monad (when, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import FrontendAstInvariants (validateStatementInvariants)
import Occam.Frontend.Lexer (
    Keyword (..),
    LexError (..),
    LexErrorKind (..),
    LexResult (..),
    LiteralKind (..),
    QuoteKind (..),
    SpannedToken,
    Token (..),
    TriviaKind (..),
    WordToken (..),
    isCommentToken,
    isWhitespaceToken,
    lexSQL,
    lexSQLStrict,
 )
import Occam.Frontend.OracleProof (
    DuckDBReplayUnit (..),
    duckdbReplayUnits,
    oracleCacheKey,
 )
import Occam.Frontend.Parser (ParsedScript (..), parseScript)
import Occam.Frontend.Span (
    ByteSpan (..),
    Located (..),
    fromCoreSpan,
    isUtf8Boundary,
    isValidSpan,
    mergeSpan,
    sliceSpan,
    spanIsEmpty,
    spanLength,
    toCoreSpan,
    validateUtf8,
 )
import Occam.Frontend.Splitter (SplitUnit (..), splitSQL)
import Occam.Parser (
    DialectProfile (..),
    LexicalProfile (..),
    SQLDialect (..),
    allDialectProfiles,
    dialectProfile,
    nativeDuckDBReplayUnits,
    nativeOracleCacheKey,
 )
import Test.QuickCheck (
    Arbitrary (..),
    Gen,
    Property,
    counterexample,
    elements,
    forAll,
    listOf,
    oneof,
    (.&&.),
    (===),
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
    testGroup
        "Pure-Haskell Frontend"
        [ spanTests
        , lexerTests
        , splitterTests
        , boundaryRegressions
        , oracleProofTests
        , builtinFunctionParserTests
        , ddlAndUtilityParserTests
        , specialBuiltinAndTransactionParserTests
        ]

specialBuiltinAndTransactionParserTests :: TestTree
specialBuiltinAndTransactionParserTests =
    testGroup
        "Special built-ins, call modifiers, SQL/JSON, XMLTABLE, and transactions"
        [ testCase "accepts dialect-specific built-in, JSON, XML, and transaction syntax" $ do
            let acceptValid d sql = do
                    let prof = dialectProfile d
                        bs = BSC.pack sql
                    case parseScript prof bs of
                        Left err -> assertFailure (show d <> " unexpectedly rejected: " <> sql <> " -> " <> show err)
                        Right script -> for_ (parsedScriptStatements script) (validateStatementInvariants bs)
            for_ [PostgreSQL, DuckDB] \d -> do
                acceptValid d "SELECT SUBSTRING(a = b FROM 1) FROM t;"
                acceptValid d "SELECT SUBSTRING(a = b FOR 2) FROM t;"
                acceptValid d "SELECT TRIM(LEADING 'x' FROM s, 'y') FROM t;"
                acceptValid d "SELECT EXTRACT(\"TIME\" FROM d), EXTRACT('YEAR' FROM d), EXTRACT(FOO FROM d) FROM t;"
            acceptValid PostgreSQL "SELECT SUBSTRING(s FOR 2 FROM 1), SUBSTRING() FROM t;"
            for_ [PostgreSQL, ClickHouse] (`acceptValid` "SELECT POSITION(a = 1 IN s) FROM t;")
            acceptValid DuckDB "SELECT POSITION((a = 1) IN s), SUBSTRING(s FOR 2) FROM t;"
            acceptValid
                PostgreSQL
                ( "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY ERROR ON ERROR), "
                    <> "JSON_EXISTS(doc, '$.a' NULL ON ERROR), "
                    <> "JSON_EXISTS(doc, '$.a' DEFAULT 0 ON ERROR) FROM t;"
                )
            acceptValid
                PostgreSQL
                ( "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS ("
                    <> "a INT, "
                    <> "b INT ERROR ON ERROR, "
                    <> "c INT EXISTS, "
                    <> "d INT EXISTS NULL ON ERROR, "
                    <> "e INT EXISTS PATH '$.e' DEFAULT 0 ON ERROR, "
                    <> "NESTED '$.n' COLUMNS (f INT)"
                    <> ") EMPTY ARRAY ON ERROR) AS jt;"
                )
            acceptValid
                PostgreSQL
                "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT NOT NULL DEFAULT 0 PATH 'c', d INT NULL PATH 'd') AS xt;"
            acceptValid
                PostgreSQL
                "SET SESSION CHARACTERISTICS AS TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ ONLY; RELEASE sp;"
            for_
                [ "BEGIN READ ONLY;"
                , "BEGIN WORK READ ONLY;"
                , "BEGIN TRANSACTION READ WRITE;"
                , "START TRANSACTION READ ONLY;"
                ]
                $ acceptValid DuckDB
            for_
                [ "SELECT POSITION(a IN (1, 2)) FROM t;"
                , "SELECT POSITION(1) FROM t;"
                , "SELECT POSITION(a ORDER BY a) FROM t;"
                , "SELECT CAST(x AS SIGNED INT) FROM t;"
                ]
                (acceptValid SQLite)
            for_
                [ "SELECT EXTRACT(SQL_TSI_QUARTER FROM d) FROM t;"
                , "SELECT SUBSTR(a = b FROM 1) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' RETURNING CHAR(10) CHARACTER SET utf8mb4) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' RETURNING SIGNED INT) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' RETURNING UNSIGNED INTEGER) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' RETURNING DECIMAL(10, 2)) FROM t;"
                , "SELECT JSON_ARRAYAGG(ALL v) FROM t;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT EXISTS PATH '$.a' DEFAULT 0 ON EMPTY ERROR ON ERROR, b INT PATH '$.b' ERROR ON ERROR NULL ON EMPTY)) AS jt;"
                , "SELECT CAST(x AS SIGNED INT) FROM t;"
                , "SET GLOBAL TRANSACTION READ ONLY; RELEASE SAVEPOINT sp;"
                ]
                (acceptValid MySQL)
            for_
                [ "SELECT JSON_ARRAYAGG(DISTINCT v ORDER BY v LIMIT 1) FROM t;"
                , "SELECT JSON_ARRAYAGG(DISTINCT v ORDER BY v LIMIT 1, 2) FROM t;"
                , "SELECT JSON_ARRAYAGG(DISTINCT v ORDER BY v LIMIT 2 OFFSET 1) FROM t;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a' ERROR ON ERROR NULL ON EMPTY)) AS jt;"
                , "SELECT CAST(x AS UNSIGNED INTEGER) FROM t;"
                , "RELEASE SAVEPOINT sp;"
                ]
                (acceptValid MariaDB)
            for_
                [ "SELECT EXTRACT(EPOCH FROM d), EXTRACT(TIMEZONE_HOUR FROM d), EXTRACT(SQL_TSI_QUARTER FROM d) FROM t;"
                , "SELECT SUBSTRING(DISTINCT s, 1), SUBSTRING(ALL s, 1), SUBSTRING(a = b FROM 1) FROM t;"
                , "SELECT TRIM(DISTINCT s), TRIM(ALL s), TRIM(LEADING 'x' FROM s, 'y'), TRIM(FROM s, 'y') FROM t;"
                ]
                (acceptValid ClickHouse)
            for_
                [ "SELECT GROUP_CONCAT(DISTINCT a ORDER BY b DESC SEPARATOR ';') FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR 0x2c) FROM t;"
                , "SET SESSION x = 1;"
                , "SET LOCAL x = 1;"
                , "SET GLOBAL x = 1;"
                , "SET x = ON;"
                , "SET x = OFF;"
                , "SET x = YES;"
                , "SET x = NO;"
                , "SET x = MEMORY;"
                , "SET x = ALL;"
                , "SET x = NONE;"
                ]
                (\sql -> acceptValid MySQL sql *> acceptValid MariaDB sql)
            for_
                [ "SELECT GROUP_CONCAT(a SEPARATOR ',' LIMIT 2) FROM t;"
                , "SELECT GROUP_CONCAT(a ORDER BY a LIMIT 1, 2) FROM t;"
                , "SELECT GROUP_CONCAT(a ORDER BY a LIMIT 2 OFFSET 1) FROM t;"
                , "SELECT PASSWORD('abc');"
                ]
                (acceptValid MariaDB)
            for_
                [ "SET SESSION x = 1;"
                , "SET LOCAL x = 1;"
                , "SET x TO 1;"
                , "SET x = ON;"
                , "SET x = OFF;"
                , "SET x = YES;"
                , "SET x = NO;"
                , "SET x = MEMORY;"
                , "SET x = NONE;"
                , "CREATE TYPE shell_t;"
                , "CREATE TYPE comp_t AS (a INT, b TEXT COLLATE \"C\");"
                , "CREATE TYPE empty_comp AS ();"
                , "CREATE TYPE empty_enum AS ENUM ();"
                , "CREATE TYPE flt_range AS RANGE (subtype = float8);"
                , "ALTER TYPE comp_t ADD ATTRIBUTE c mood CASCADE, ALTER ATTRIBUTE a SET DATA TYPE BIGINT;"
                , "ALTER TYPE comp_t DROP ATTRIBUTE IF EXISTS b RESTRICT;"
                , "ALTER TYPE mood ADD VALUE IF NOT EXISTS 'c' BEFORE 'b';"
                , "ALTER TYPE mood RENAME VALUE 'a' TO 'x';"
                , "CREATE DOMAIN d_int INT DEFAULT 0 COLLATE \"C\" CONSTRAINT c1 CHECK (VALUE > 0) NO INHERIT NOT NULL;"
                , "ALTER DOMAIN d_int ADD CONSTRAINT c2 CHECK (VALUE < 100) NOT VALID;"
                , "ALTER DOMAIN d_int RENAME CONSTRAINT c2 TO c2_new;"
                , "ALTER DOMAIN d_int VALIDATE CONSTRAINT c2_new;"
                , "CREATE STATISTICS IF NOT EXISTS s1 (dependencies, ndistinct) ON a, (a + b) FROM ONLY t;"
                , "CREATE STATISTICS IF NOT EXISTS s2 (mcv) ON a, b FROM t *;"
                , "CREATE STATISTICS ON a, b FROM t;"
                , "ALTER STATISTICS IF EXISTS s1 SET STATISTICS -1;"
                , "ALTER STATISTICS IF EXISTS s1 SET STATISTICS DEFAULT;"
                , "ALTER STATISTICS s1 RENAME TO s2;"
                , "DROP TYPE IF EXISTS t1, t2 CASCADE;"
                , "DROP DOMAIN IF EXISTS d1, d2 RESTRICT;"
                , "DROP STATISTICS IF EXISTS s1, s2 CASCADE;"
                , "COMMENT ON TYPE s.mood IS 'enum';"
                , "COMMENT ON DOMAIN d_int IS 'domain';"
                , "COMMENT ON STATISTICS s2 IS 'stats';"
                , "CREATE STATISTICS s_p ON a FROM ONLY (t);"
                , "CREATE STATISTICS s_q ON a FROM ONLY (s.select);"
                , "CREATE STATISTICS s_r ON a FROM ONLY (\"SELECT\");"
                , "SELECT * FROM ONLY (t);"
                , "SELECT * FROM ONLY (s.select) u;"
                , "SELECT * FROM \"ONLY\";"
                , "UPDATE ONLY (t) SET a = 1;"
                , "DELETE FROM ONLY (t);"
                , "MERGE INTO ONLY (t) m USING ONLY (u) src ON m.a = src.a WHEN MATCHED THEN DELETE;"
                , "MERGE INTO t * m USING u src ON m.a = src.a WHEN MATCHED THEN DELETE;"
                , "TRUNCATE ONLY (t);"
                , "TRUNCATE t1, ONLY t2, ONLY (t3), t4 *;"
                , "ALTER TABLE ONLY (t) ADD COLUMN c INT;"
                , "ALTER TABLE IF EXISTS ONLY (t) RENAME TO t2;"
                , "ALTER TABLE t * ADD COLUMN c INT;"
                , "TABLE ONLY t;"
                , "TABLE ONLY (t);"
                , "TABLE t *;"
                , "ANALYZE ONLY t;"
                , "ANALYZE ONLY (t) (a);"
                , "ANALYZE t *;"
                , "VACUUM ONLY t;"
                , "VACUUM ONLY (t) (a);"
                , "VACUUM t *;"
                , "CREATE INDEX idx_only1 ON ONLY t (a);"
                , "CREATE INDEX idx_only2 ON ONLY (t) (a);"
                , "CREATE INDEX idx_star ON t * (a);"
                ]
                (acceptValid PostgreSQL)
            for_
                [ "SELECT * FROM ONLY;"
                , "ALTER TABLE only ADD COLUMN c INT;"
                , "UPDATE only SET a = 1;"
                , "DELETE FROM only;"
                , "CREATE INDEX idx_bare ON only (a);"
                ]
                (\sql -> for_ [MySQL, MariaDB, SQLite] (`acceptValid` sql))
            for_
                [ "TRUNCATE only;"
                , "TABLE only;"
                ]
                (\sql -> for_ [MySQL, MariaDB] (`acceptValid` sql))
            acceptValid ClickHouse "TRUNCATE only;"
            acceptValid ClickHouse "ALTER TABLE only ADD COLUMN c INT;"
            acceptValid DuckDB "TRUNCATE only;"
            acceptValid DuckDB "TABLE only;"
            for_
                [ "SET SESSION x = 1;"
                , "SET GLOBAL x = 1;"
                , "SET x TO 1;"
                , "SET x = OFF;"
                , "SET x = YES;"
                , "SET x = NO;"
                , "SET x = MEMORY;"
                , "SET x = NONE;"
                , "SELECT GROUP_CONCAT(a ORDER BY a) FROM t;"
                , "CREATE OR REPLACE TEMP TYPE dyn_enum AS ENUM (SELECT x FROM tbl);"
                , "CREATE TEMP TYPE IF NOT EXISTS dyn_enum AS ENUM (SELECT x FROM tbl);"
                , "CREATE TYPE st_t AS STRUCT(a INT, b STRUCT(c VARCHAR));"
                , "CREATE TYPE un_t AS UNION(a INT, b TEXT);"
                , "CREATE TYPE dec_alias AS DECIMAL(10, 2);"
                , "CREATE TABLE t_struct (x STRUCT(a INT, b INT[]), y UNION(k TEXT));"
                , "DROP TYPE IF EXISTS st_t CASCADE;"
                ]
                (acceptValid DuckDB)
        , testCase "DuckDB SQL variables preserve their separate syntax" $ do
            let expectSyntax d expected sql =
                    assertEqual (show d <> ": " <> sql) expected $
                        not (isLeft (parseScript (dialectProfile d) (BSC.pack sql)))
            for_
                [ "SET VARIABLE mode = 31;"
                , "SET VARIABLE mode TO (SELECT 4);"
                , "SET VARIABLE \"x-y\" = [1, 2];"
                , "SET VARIABLE mode = DEFAULT;"
                , "RESET VARIABLE mode;"
                , "RESET VARIABLE \"x-y\";"
                , "SET VARIABLE = 3;"
                , "RESET VARIABLE;"
                ]
                (expectSyntax DuckDB True)
            for_
                [ "SET VARIABLE mode.name = 3;"
                , "SET VARIABLE mode = 4, y = 5;"
                , "SET GLOBAL VARIABLE mode = 3;"
                , "RESET VARIABLE ALL;"
                , "RESET VARIABLE mode.name;"
                ]
                (expectSyntax DuckDB False)
            expectSyntax PostgreSQL False "SET VARIABLE mode = 31;"
            expectSyntax PostgreSQL False "RESET VARIABLE mode;"
        , testCase "PostgreSQL index collation suffix is scoped to indexes and inference" $ do
            let accept d sql =
                    case parseScript (dialectProfile d) sql of
                        Left err -> assertFailure (show d <> " unexpectedly rejected: " <> BSC.unpack sql <> " -> " <> show err)
                        Right script -> for_ (parsedScriptStatements script) (validateStatementInvariants sql)
                reject d sql =
                    assertBool
                        (show d <> " unexpectedly accepted: " <> BSC.unpack sql)
                        (isLeft (parseScript (dialectProfile d) sql))
            for_
                [ "CREATE UNIQUE INDEX i ON t (id COLLATE \"C\");"
                , "CREATE UNIQUE INDEX i ON t (id COLLATE pg_catalog.\"C\" DESC NULLS FIRST);"
                , "CREATE UNIQUE INDEX i ON t ((id COLLATE \"C\"));"
                , "CREATE INDEX i ON t ((lower(id)) COLLATE \"C\" ASC NULLS LAST);"
                , "INSERT INTO t VALUES ('a') ON CONFLICT (id COLLATE pg_catalog.\"C\") DO NOTHING;"
                ]
                (accept PostgreSQL)
            for_
                [ "CREATE INDEX i ON t (id COLLATE 'C');"
                , "CREATE INDEX i ON t (id COLLATE \"C\" COLLATE \"C\");"
                , "CREATE TABLE t (id TEXT, UNIQUE (id COLLATE \"C\"));"
                , "ALTER TABLE t ADD CONSTRAINT u UNIQUE (id COLLATE \"C\");"
                ]
                (reject PostgreSQL)
            accept SQLite "CREATE INDEX i ON t (id COLLATE 'NOCASE' DESC);"
            accept SQLite "CREATE TABLE t (id TEXT, UNIQUE (id COLLATE NOCASE));"
            for_ [MySQL, MariaDB, DuckDB, ClickHouse] (`reject` "CREATE INDEX i ON t (id COLLATE c);")
        , testCase "DuckDB permits trailing separators in explicitly delimited lists" $ do
            let accept sql =
                    case parseScript (dialectProfile DuckDB) sql of
                        Left err -> assertFailure (BSC.unpack sql <> " -> " <> show err)
                        Right script -> for_ (parsedScriptStatements script) (validateStatementInvariants sql)
                reject d sql =
                    assertBool
                        (show d <> " unexpectedly accepted: " <> BSC.unpack sql)
                        (isLeft (parseScript (dialectProfile d) sql))
            for_
                [ "SELECT 1 IN (1,);"
                , "SELECT 1 NOT IN (1,2,);"
                , "SELECT 1 IN ();"
                , "SELECT (1,2,), (1,);"
                , "SELECT [1,2,], [1,];"
                , "SELECT greatest(1,2,), abs(-1,);"
                , "SELECT substring('abc',1,), trim(' abc ',), overlay('abc','Z',1,);"
                , "SELECT {'a':1,'b':2,}, MAP {1:2,};"
                , "CREATE TABLE t(a INT,b INT,); INSERT INTO t(a,b,) VALUES (1,2,); SELECT * FROM t;"
                , "SELECT * FROM (VALUES (1,2,),(3,4,)) v(a,b,);"
                , "CREATE TABLE t(a INT PRIMARY KEY,b INT,); CREATE INDEX i ON t(b,); INSERT INTO t VALUES(1,2) ON CONFLICT (a,) DO NOTHING;"
                , "CREATE TYPE ty AS STRUCT(a INT,b INT,); CREATE TYPE mood AS ENUM ('a','b',); CREATE TABLE t(a ty,b mood,c DECIMAL(10,2,));"
                , "CREATE MACRO f(a,b,) AS a + b; SELECT f(1,2,);"
                , "SELECT DISTINCT ON(1,) 1;"
                , "SELECT * FROM (SELECT 1 AS a) t JOIN (SELECT 1 AS a) u USING(a,);"
                , "SELECT CAST(1 AS DECIMAL(10,2,));"
                ]
                accept
            for_
                [ "SELECT 1 IN (,);"
                , "SELECT 1 IN (1,,);"
                , "SELECT (,);"
                , "SELECT (1,,);"
                , "SELECT [1,,];"
                , "SELECT greatest(,1);"
                , "SELECT greatest(1,,);"
                , "SELECT {'a':1,,};"
                , "CREATE TABLE t(,a INT);"
                , "CREATE TABLE t(a INT,,);"
                , "SELECT CAST(1 AS INT,);"
                , "SELECT substring('abc' FROM 1,);"
                ]
                (reject DuckDB)
            for_ [PostgreSQL, SQLite, MySQL, MariaDB, ClickHouse] $ \d ->
                for_
                    [ "SELECT 1 IN (1,);"
                    , "SELECT greatest(1,2,);"
                    , "CREATE TABLE t(a INT,b INT,);"
                    ]
                    (reject d)
        , testCase "rejects newly hardened invalid built-in, modifier, SQL/JSON, XMLTABLE, and tx forms" $ do
            let rejectInvalid d sql =
                    assertBool
                        (show d <> " unexpectedly accepted: " <> sql)
                        (isLeft (parseScript (dialectProfile d) (BSC.pack sql)))
            for_ [PostgreSQL, DuckDB, MySQL, MariaDB, ClickHouse] \d -> do
                when (d /= DuckDB) (rejectInvalid d "SELECT EXTRACT(TIME FROM d) FROM t;")
                rejectInvalid d "SELECT SUBSTRING(s, 1 ORDER BY s) FROM t;"
                rejectInvalid d "SELECT TRIM(s ORDER BY s) FROM t;"
                rejectInvalid d "SELECT OVERLAY(s, 'y', 2 ORDER BY s) FROM t;"
            for_ [PostgreSQL, DuckDB] \d -> do
                when (d /= DuckDB) (rejectInvalid d "SELECT EXTRACT(INTERVAL FROM d) FROM t;")
                rejectInvalid d "SELECT EXTRACT(SELECT FROM d) FROM t;"
                rejectInvalid d "SELECT SUBSTRING(DISTINCT s, 1) FROM t;"
                rejectInvalid d "SELECT SUBSTRING(s, 1) FILTER (WHERE true) FROM t;"
                rejectInvalid d "SELECT SUBSTRING(s, 1) OVER () FROM t;"
                rejectInvalid d "SELECT TRIM(DISTINCT s) FROM t;"
                rejectInvalid d "SELECT OVERLAY(s, 'y', 2) OVER () FROM t;"
            for_
                [ "SELECT JSON_OBJECT('k', v) OVER () FROM t;"
                , "SELECT JSON_ARRAY(1, 2) OVER () FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' ERROR ON ERROR NULL ON EMPTY) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY DEFAULT 0 ON EMPTY) FROM t;"
                , "SELECT JSON_EXISTS(doc, '$.a' ERROR ON ERROR FALSE ON ERROR) FROM t;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT '$.a')) AS jt;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a') EMPTY ARRAY ON EMPTY) AS jt;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a') ERROR ON ERROR EMPTY ARRAY ON ERROR) AS jt;"
                , "SELECT * FROM XMLTABLE('//a' PASSING doc) AS xt;"
                , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT PATH 'c' PATH 'd') AS xt;"
                , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT NOT NULL NULL) AS xt;"
                , "SET GLOBAL TRANSACTION READ ONLY;"
                , "CREATE STATISTICS ON a FROM ONLY t *;"
                , "CREATE STATISTICS s ON a;"
                , "CREATE STATISTICS s ON a FROM ONLY (select.t);"
                , "SELECT * FROM ONLY t *;"
                , "SELECT * FROM ONLY (t) *;"
                , "SELECT * FROM ONLY f();"
                , "SELECT * FROM ONLY (SELECT 1);"
                , "SELECT * FROM ONLY ();"
                , "SELECT * FROM ONLY;"
                , "SELECT * FROM ONLY AS a;"
                , "SELECT * FROM LATERAL ONLY (t);"
                , "UPDATE ONLY t * SET a = 1;"
                , "UPDATE ONLY (t) * SET a = 1;"
                , "DELETE FROM ONLY t *;"
                , "DELETE FROM ONLY (t) *;"
                , "MERGE INTO ONLY t * m USING u src ON m.a = src.a WHEN MATCHED THEN DELETE;"
                , "TRUNCATE ONLY t *;"
                , "TRUNCATE t1, ONLY (t2) *;"
                , "ALTER TABLE ONLY t * ADD COLUMN c INT;"
                , "ALTER TABLE ONLY (t) * ADD COLUMN c INT;"
                , "TABLE ONLY t *;"
                , "ANALYZE ONLY t *;"
                , "VACUUM ONLY t *;"
                , "CREATE INDEX idx ON ONLY t * (a);"
                ]
                (rejectInvalid PostgreSQL)
            for_ [MySQL, MariaDB, SQLite, DuckDB, ClickHouse] \d -> do
                rejectInvalid d "ALTER TABLE ONLY (t) ADD COLUMN c INT;"
                rejectInvalid d "UPDATE ONLY (t) SET a = 1;"
                rejectInvalid d "DELETE FROM ONLY (t);"
                rejectInvalid d "SELECT * FROM t *;"
                rejectInvalid d "CREATE INDEX idx ON ONLY t (a);"
            for_ [MySQL, MariaDB, DuckDB, ClickHouse] (`rejectInvalid` "TRUNCATE ONLY (t);")
            for_ [PostgreSQL, MySQL, MariaDB, DuckDB] (`rejectInvalid` "TABLE ONLY t *;")
            for_ [MySQL, MariaDB, DuckDB] (`rejectInvalid` "TABLE ONLY (t);")
            for_
                [ "BEGIN READ ONLY, READ WRITE;"
                , "START TRANSACTION READ ONLY, READ WRITE;"
                , "SET LOCAL x = 1;"
                , "CREATE OR REPLACE TEMP TYPE IF NOT EXISTS dyn_enum AS ENUM (SELECT x FROM tbl);"
                ]
                $ rejectInvalid DuckDB
            for_ [MySQL, MariaDB] \d -> do
                rejectInvalid d "SELECT EXTRACT(EPOCH FROM d) FROM t;"
                rejectInvalid d "SELECT EXTRACT(FOO FROM d) FROM t;"
                rejectInvalid d "SELECT SUBSTRING(s FOR 2 FROM 1) FROM t;"
                rejectInvalid d "SELECT SUBSTRING(DISTINCT s, 1) FROM t;"
                rejectInvalid d "SELECT TRIM(DISTINCT s) FROM t;"
                rejectInvalid d "SELECT TRIM(LEADING 'x' FROM s, 'y') FROM t;"
                rejectInvalid d "SELECT POSITION(a = 1 IN s) FROM t;"
                rejectInvalid d "SELECT ABS(DISTINCT a) FROM t;"
                rejectInvalid d "SELECT LOWER(ALL s) FROM t;"
                rejectInvalid d "SELECT ABS(a ORDER BY a) FROM t;"
                rejectInvalid d "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT '$.a')) AS jt;"
                rejectInvalid
                    d
                    "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a' EMPTY ARRAY ON EMPTY)) AS jt;"
                rejectInvalid
                    d
                    "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a') ERROR ON ERROR) AS jt;"
                rejectInvalid d "RELEASE sp;"
                rejectInvalid d "START TRANSACTION READ ONLY, READ WRITE;"
            for_
                [ "SELECT JSON_VALUE(doc, '$.a' RETURNING INT) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' RETURNING JSONB) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' ERROR ON ERROR NULL ON EMPTY) FROM t;"
                , "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY DEFAULT 0 ON EMPTY) FROM t;"
                , "SELECT JSON_ARRAYAGG(DISTINCT v) FROM t;"
                , "SELECT JSON_ARRAYAGG(v LIMIT 1) FROM t;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT EXISTS PATH '$.a' FALSE ON ERROR)) AS jt;"
                ]
                (rejectInvalid MySQL)
            for_
                [ "SELECT JSON_ARRAYAGG(ALL v) FROM t;"
                , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT EXISTS PATH '$.a' ERROR ON ERROR)) AS jt;"
                ]
                (rejectInvalid MariaDB)
            for_
                [ "SELECT EXTRACT(FOO FROM d) FROM t;"
                , "SELECT EXTRACT(DAY FROM d) OVER () FROM t;"
                , "SELECT EXTRACT(DAY FROM d) FILTER (WHERE a > 0) FROM t;"
                , "SELECT SUBSTRING(s FOR 2 FROM 1) FROM t;"
                , "SELECT SUBSTRING(s, 1) OVER () FROM t;"
                , "SELECT POSITION('a', s ORDER BY s) FROM t;"
                , "SELECT ABS(a ORDER BY a) FROM t;"
                , "SELECT COUNT(a ORDER BY a) FROM t;"
                , "SELECT GROUP_CONCAT(a ORDER BY b) FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR ',') FROM t;"
                , "SET SESSION a = 1;"
                , "SET LOCAL a = 1;"
                , "SET GLOBAL a = 1;"
                , "SET a TO 1;"
                , "SET a = ON;"
                , "SET a = OFF;"
                , "SET a = YES;"
                , "SET a = NO;"
                , "SET a = MEMORY;"
                , "SET a = ALL;"
                , "SET a = NONE;"
                ]
                (rejectInvalid ClickHouse)
            for_
                [ "SELECT GROUP_CONCAT(a LIMIT 2) FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR ',' LIMIT 2) FROM t;"
                ]
                (rejectInvalid MySQL)
            for_
                [ "SELECT GROUP_CONCAT(a SEPARATOR NULL) FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR 123) FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR _utf8mb4',') FROM t;"
                , "SELECT MAX(a SEPARATOR ',') FROM t;"
                , "SELECT GROUP_CONCAT(a LIMIT 2 SEPARATOR ',') FROM t;"
                , "SET x TO 1;"
                ]
                (\sql -> rejectInvalid MySQL sql *> rejectInvalid MariaDB sql)
            for_
                [ "SET GLOBAL x = 1;"
                , "SET x = ALL;"
                , "CREATE TYPE IF NOT EXISTS t1 AS ENUM ('a');"
                , "CREATE OR REPLACE TYPE t1 AS ENUM ('a');"
                , "CREATE TEMP TYPE t1 AS ENUM ('a');"
                , "ALTER TYPE IF EXISTS mood ADD VALUE 'c';"
                , "ALTER TYPE mood ADD VALUE 123;"
                , "ALTER TYPE mood RENAME VALUE 'a' TO 'b', ADD VALUE 'c';"
                , "CREATE DOMAIN IF NOT EXISTS d1 AS INT;"
                , "CREATE DOMAIN d1 AS INT CHECK (VALUE > 0) NOT VALID;"
                , "ALTER DOMAIN IF EXISTS d1 SET NOT NULL;"
                , "ALTER STATISTICS IF EXISTS s1 RENAME TO s2;"
                , "ALTER STATISTICS IF EXISTS s1 SET SCHEMA s2;"
                , "ALTER STATISTICS IF EXISTS s1 OWNER TO u;"
                , "SELECT GROUP_CONCAT(a SEPARATOR ',') FROM t;"
                ]
                (rejectInvalid PostgreSQL)
            for_
                [ "SET x = ON;"
                , "SET x = ALL;"
                , "SELECT EXTRACT(DAY FROM d) OVER () FROM t;"
                , "SELECT GROUP_CONCAT(a SEPARATOR ',') FROM t;"
                , "SELECT GROUP_CONCAT(a LIMIT 2) FROM t;"
                , "CREATE TYPE comp AS (a INT);"
                , "CREATE TYPE box;"
                , "ALTER TYPE mood ADD VALUE 'c';"
                , "CREATE DOMAIN d1 AS INT;"
                , "DROP DOMAIN d1;"
                , "CREATE STATISTICS s1 ON a FROM t;"
                , "DROP STATISTICS s1;"
                , "DROP TYPE t1, t2;"
                ]
                (rejectInvalid DuckDB)
            for_ [PostgreSQL, DuckDB] (`rejectInvalid` "SET x = 1, y = 2;")
            for_ [MySQL, MariaDB, SQLite, ClickHouse] \d -> do
                rejectInvalid d "CREATE TYPE t1 AS ENUM ('a');"
                rejectInvalid d "DROP TYPE t1;"
                rejectInvalid d "CREATE DOMAIN d1 AS INT;"
                rejectInvalid d "DROP DOMAIN d1;"
                rejectInvalid d "CREATE STATISTICS s1 ON a FROM t;"
                rejectInvalid d "DROP STATISTICS s1;"
        ]

boundaryRegressions :: TestTree
boundaryRegressions =
    testGroup
        "lexer and splitter regressions"
        [ testCase "PostgreSQL FOR and WHILE both close with END LOOP" $ do
            let sql =
                    "CREATE FUNCTION f() RETURNS void AS BEGIN FOR i IN 1..10 LOOP WHILE x > 0 LOOP SELECT i; END LOOP; END LOOP; END; SELECT 1;"
            units <- either (assertFailure . show) pure (splitSQL (dialectProfile PostgreSQL) sql)
            case units of
                [_, trailing] -> assertEqual "trailing statement" "SELECT 1" (sliceUnit sql trailing)
                _ -> assertFailure ("expected 2 statements, got " <> show (length units))
        , testCase "unquoted end alias and column names do not close blocks" $ do
            let sql =
                    "CREATE TRIGGER tr AFTER INSERT ON t BEGIN SELECT end AS end FROM t; INSERT INTO log VALUES (1); END; SELECT 2;"
            units <- either (assertFailure . show) pure (splitSQL (dialectProfile SQLite) sql)
            case units of
                [_, trailing] -> assertEqual "trailing statement" "SELECT 2" (sliceUnit sql trailing)
                _ -> assertFailure ("expected 2 statements, got " <> show (length units))
        , testCase "custom delimiters split attached words without changing ordinary dollar identifiers" $ do
            for_ [MySQL, MariaDB] $ \dialect -> do
                let sql =
                        "SELECT a$$;\nDELIMITER $$\nCREATE PROCEDURE p() BEGIN SELECT '$$'; END$$\nCOMMIT$$\nSELECT a$$\nDELIMITER ;\nSELECT 2;"
                units <- either (assertFailure . show) pure (splitSQL (dialectProfile dialect) sql)
                assertEqual
                    "unit slices"
                    [ "SELECT a$$"
                    , "DELIMITER $$"
                    , "CREATE PROCEDURE p() BEGIN SELECT '$$'; END"
                    , "COMMIT"
                    , "SELECT a"
                    , "DELIMITER ;"
                    , "SELECT 2"
                    ]
                    (map (sliceUnit sql) units)
                assertEqual
                    "delimiter ranges"
                    [Just ";", Nothing, Just "$$", Just "$$", Just "$$", Nothing, Just ";"]
                    (map (splitUnitDelimiterSpan >=> (`sliceSpan` sql)) units)
        , testCase "leading decimals and tuple indices have distinct tokens" $ do
            let LexResult tokens err = lexSQL (dialectProfile ClickHouse) "tup.1.2, .1, 1.2"
            assertEqual "lex error" Nothing err
            assertEqual
                "tokens"
                [ TokWord (WordToken "tup" Nothing Nothing)
                , TokDot
                , TokLiteral LitNumber "1"
                , TokDot
                , TokLiteral LitNumber "2"
                , TokComma
                , TokLiteral LitNumber ".1"
                , TokComma
                , TokLiteral LitNumber "1.2"
                ]
                (map locValue (filter (not . isWhitespaceToken . locValue) (V.toList tokens)))
        , testCase "quoted MySQL variables retain their opening byte and spelling" $ do
            let profile = dialectProfile MySQL
                LexResult tokens err = lexSQL profile "@@`sql_mode` @@global.`time_zone`"
            assertEqual "lex error" Nothing err
            assertEqual
                "variables"
                [TokSysVar "@@`sql_mode`", TokSysVar "@@global.`time_zone`"]
                (map locValue (filter (not . isWhitespaceToken . locValue) (V.toList tokens)))
            for_ ["@'bad", "@\"bad", "@`bad", "@@global.`bad"] $ \broken -> do
                let sql = "SELECT 1; " <> broken
                units <- either (assertFailure . show) pure (splitSQL profile sql)
                case units of
                    [_, failed] -> do
                        assertEqual "trailing unit starts at @" broken (sliceUnit sql failed)
                        assertEqual "error offset" (Just 10) (lexErrorOffset <$> splitUnitLexError failed)
                    _ -> assertFailure (show units)
        , testCase "custom lexical flags and keyword sets are honored" $ do
            let postgres = dialectProfile PostgreSQL
                profile =
                    postgres
                        { dialectKeywords = Set.singleton "CUSTOMWORD"
                        , dialectLexical =
                            (dialectLexical postgres)
                                { lexNamedParameters = True
                                , lexNumberedQuestionParameters = True
                                , lexQuestionOperators = False
                                }
                        }
                LexResult tokens err = lexSQL profile "customword @arg :arg ?12 ?|"
            assertEqual "lex error" Nothing err
            assertEqual
                "tokens from the supplied profile"
                [ TokWord (WordToken "customword" Nothing (Just (KwDialect "CUSTOMWORD")))
                , TokParam "@arg"
                , TokParam ":arg"
                , TokParam "?12"
                , TokQuestion
                , TokOperator "|"
                ]
                (map locValue (filter (not . isWhitespaceToken . locValue) (V.toList tokens)))
        ]

-- ---------------------------------------------------------------------------
-- Span & UTF-8 tests
-- ---------------------------------------------------------------------------

spanTests :: TestTree
spanTests =
    testGroup
        "Occam.Frontend.Span"
        [ testCase "ByteSpan merge, length, emptiness, and Core conversion" $ do
            let a = ByteSpan 2 5
                b = ByteSpan 7 12
                emptySp = ByteSpan 4 4
            assertEqual "mergeSpan convex hull" (ByteSpan 2 12) (mergeSpan a b)
            assertEqual "Semigroup (<>) is commutative" (a <> b) (b <> a)
            assertEqual "spanLength" 3 (spanLength a)
            assertEqual "empty spanLength" 0 (spanLength (ByteSpan 5 2))
            assertBool "spanIsEmpty on zero width" (spanIsEmpty emptySp)
            assertBool "non-empty span" (not (spanIsEmpty a))
            assertEqual "toCoreSpan/fromCoreSpan round-trip" a (fromCoreSpan (toCoreSpan a))
        , testCase "UTF-8 validation accepts valid sequences and pinpoints invalid offsets" $ do
            assertEqual "empty" (Right ()) (validateUtf8 "")
            assertEqual "ASCII + NUL" (Right ()) (validateUtf8 "abc\0xyz")
            assertEqual "2/3/4-byte valid UTF-8" (Right ()) (validateUtf8 (TE.encodeUtf8 "café中😀"))
            -- Stray continuation byte
            assertEqual "stray continuation at 3" (Left 3) (validateUtf8 "abc\x80def")
            -- Overlong 2-byte (0xC0, 0xC1)
            assertEqual "overlong 0xC0 at 1" (Left 1) (validateUtf8 "a\xc0\xafb")
            assertEqual "overlong 0xC1 at 0" (Left 0) (validateUtf8 "\xc1\x80")
            -- Overlong 3-byte (0xE0 0x80..0x9F)
            assertEqual "overlong 3-byte at 2" (Left 2) (validateUtf8 (TE.encodeUtf8 "é" <> "\xe0\x80\xaf"))
            -- UTF-16 surrogate U+D800 (0xED 0xA0 0x80) after 4-byte emoji
            assertEqual
                "surrogate after emoji at 4"
                (Left 4)
                (validateUtf8 (TE.encodeUtf8 "😀" <> "\xed\xa0\x80"))
            -- Overlong 4-byte (0xF0 0x80..0x8F)
            assertEqual "overlong 4-byte at 0" (Left 0) (validateUtf8 "\xf0\x80\x80\x80")
            -- Codepoint > U+10FFFF (0xF4 0x90 0x80 0x80)
            assertEqual "above U+10FFFF at 1" (Left 1) (validateUtf8 "x\xf4\x90\x80\x80")
            -- Truncated 3-byte sequence at EOF
            assertEqual "truncated 3-byte at 3" (Left 3) (validateUtf8 (TE.encodeUtf8 "中" <> "\xe4\xb8"))
            -- Invalid byte 0xFF
            assertEqual "0xFF at 6" (Left 6) (validateUtf8 "SELECT\xff")
        , testCase "isUtf8Boundary and sliceSpan enforce UTF-8 character boundaries" $ do
            let bs = TE.encodeUtf8 "a中😀b"
            -- Bytes: 'a'=[0..1), '中'=[1..4), '😀'=[4..8), 'b'=[8..9)
            assertEqual "valid boundaries" [True, True, False, False, True, False, False, False, True, True] $
                map (isUtf8Boundary bs) [0 .. 9]
            assertEqual "slice 中" (Just (TE.encodeUtf8 "中")) (sliceSpan (ByteSpan 1 4) bs)
            assertEqual "slice 😀" (Just (TE.encodeUtf8 "😀")) (sliceSpan (ByteSpan 4 8) bs)
            assertEqual "mid-char slice fails" Nothing (sliceSpan (ByteSpan 2 4) bs)
            assertEqual "out-of-bounds fails" Nothing (sliceSpan (ByteSpan 0 10) bs)
            assertBool "isValidSpan rejects mid-char" (not (isValidSpan bs (ByteSpan 1 5)))
        ]

-- ---------------------------------------------------------------------------
-- Lexer tests
-- ---------------------------------------------------------------------------

substantiveTokens :: LexResult -> [SpannedToken]
substantiveTokens = filter (not . isWhitespaceToken . locValue) . V.toList . lexTokens

nonTriviaTokens :: LexResult -> [SpannedToken]
nonTriviaTokens =
    filter (not . isWhitespaceToken . locValue)
        . filter (not . isCommentToken . locValue)
        . V.toList
        . lexTokens

lexerTests :: TestTree
lexerTests =
    testGroup
        "Occam.Frontend.Lexer"
        [ testCase "exact ByteSpan round-trip and UTF-8 multi-byte inputs across all dialects" $ do
            let sql = TE.encodeUtf8 "SELECT café, \"naïve😀\", '你好\\n' /* 块注释 */ -- 行注释\nFROM 表名;"
            for_ allDialectProfiles $ \prof -> do
                let res = lexSQL prof sql
                assertEqual ("no lex error for " <> show (dialectId prof)) Nothing (lexError res)
                let toks = V.toList (lexTokens res)
                    reconstructed = BS.concat [unsafeSlice sql sp | L sp _ <- toks]
                assertEqual ("exact byte round-trip for " <> show (dialectId prof)) sql reconstructed
                assertBool
                    ("every span valid UTF-8 for " <> show (dialectId prof))
                    (all (\(L sp _) -> isValidSpan sql sp && not (spanIsEmpty sp)) toks)
        , testCase "lexical error offsets are exact for invalid UTF-8 and unterminated literals/comments" $ do
            assertEqual
                "invalid UTF-8 after multi-byte prefix"
                (Left (LexError LexInvalidUtf8 10 "SQL input is not valid UTF-8"))
                (lexSQLStrict (dialectProfile PostgreSQL) ("SELECT " <> TE.encodeUtf8 "中" <> "\xff;"))
            assertEqual
                "unterminated single-quoted string"
                (Just (LexError LexUnterminatedString 7 "unterminated single-quoted string literal"))
                (lexError (lexSQL (dialectProfile SQLite) "SELECT 'unterminated"))
            assertEqual
                "unterminated escape string in PG"
                (Just (LexError LexUnterminatedString 7 "unterminated escape string literal"))
                (lexError (lexSQL (dialectProfile PostgreSQL) "SELECT E'abc\\'"))
            assertEqual
                "unterminated double-quoted identifier"
                (Just (LexError LexUnterminatedIdent 7 "unterminated double-quoted identifier"))
                (lexError (lexSQL (dialectProfile DuckDB) "SELECT \"col"))
            assertEqual
                "unterminated backtick identifier in MySQL"
                (Just (LexError LexUnterminatedIdent 7 "unterminated backtick-quoted identifier"))
                (lexError (lexSQL (dialectProfile MySQL) "SELECT `col"))
            assertEqual
                "unterminated bracket identifier in SQLite"
                (Just (LexError LexUnterminatedIdent 7 "unterminated bracket-quoted identifier"))
                (lexError (lexSQL (dialectProfile SQLite) "SELECT [col"))
            assertEqual
                "unterminated dollar-quoted string in PG"
                (Just (LexError LexUnterminatedDollarString 7 "unterminated dollar-quoted string literal"))
                (lexError (lexSQL (dialectProfile PostgreSQL) "SELECT $tag$body$wrong$"))
            assertEqual
                "unterminated nested block comment in PG reports outer start"
                (Just (LexError LexUnterminatedComment 7 "unterminated block comment"))
                (lexError (lexSQL (dialectProfile PostgreSQL) "SELECT /* a /* b */ c"))
            assertEqual
                "unterminated conditional comment in MySQL"
                (Just (LexError LexUnterminatedComment 7 "unterminated conditional block comment"))
                (lexError (lexSQL (dialectProfile MySQL) "SELECT /*!50000 1"))
        , testCase "dialect isolation: $$tag$$ dollar-quoting in PostgreSQL, DuckDB, and ClickHouse" $ do
            let sql = "SELECT $tag$a;b$tag$, $$x$$;"
            for_ [PostgreSQL, DuckDB, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) sql))
                assertBool
                    (show d <> " lexes LitDollarString")
                    ( TokLiteral LitDollarString "$tag$a;b$tag$" `elem` toks
                        && TokLiteral LitDollarString "$$x$$" `elem` toks
                    )
            for_ [MySQL, MariaDB, SQLite] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) sql))
                assertBool
                    (show d <> " must NOT lex LitDollarString")
                    (not (any isDollarLit toks))
        , testCase "dialect isolation: # line comments only in MySQL and MariaDB" $ do
            let sql = "SELECT 1 # comment\n, 2;"
            for_ [MySQL, MariaDB] $ \d -> do
                let res = lexSQL (dialectProfile d) sql
                    comments = filter (isCommentToken . locValue) (V.toList (lexTokens res))
                    vals = map locValue (nonTriviaTokens res)
                assertEqual
                    (show d <> " sees # as line comment")
                    [TokTrivia TriviaLineComment]
                    (map locValue comments)
                assertBool (show d <> " omits comment word") (not (any (isWordRaw "comment") vals))
            for_ [PostgreSQL, SQLite, DuckDB, ClickHouse] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) sql))
                assertBool (show d <> " sees # as operator, not comment") (TokOperator "#" `elem` vals)
                assertBool (show d <> " keeps token after #") (any (isWordRaw "comment") vals)
        , testCase "dialect isolation: [bracket] identifiers only in SQLite" $ do
            let sql = "SELECT [my col], X'deadbeef';"
                sqliteToks = map locValue (nonTriviaTokens (lexSQL (dialectProfile SQLite) sql))
            assertBool
                "SQLite lexes [my col] as QuoteBracket and X'...' as LitHexString"
                ( TokWord (WordToken "[my col]" (Just QuoteBracket) Nothing) `elem` sqliteToks
                    && TokLiteral LitHexString "X'deadbeef'" `elem` sqliteToks
                )
            for_ [PostgreSQL, MySQL, MariaDB, DuckDB, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) sql))
                assertBool
                    (show d <> " must lex [ and ] separately")
                    (TokLBracket `elem` toks && TokRBracket `elem` toks)
        , testCase
            "dialect isolation: backticks, nested /* */, conditional /*! */, E'...', @user, ClickHouse ops"
            $ do
                -- Backticks
                for_ [MySQL, MariaDB, SQLite, ClickHouse] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT `a``b`;"))
                    assertBool (show d <> " supports backtick ident") $
                        TokWord (WordToken "`a``b`" (Just QuoteBacktick) Nothing) `elem` toks
                for_ [PostgreSQL, DuckDB] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT `a`;"))
                    assertBool (show d <> " rejects backtick ident") $
                        TokUnknown "`" `elem` toks
                -- Nested block comments (PG / DuckDB / ClickHouse)
                let nested = "/* outer /* inner */ still */ SELECT 1;"
                for_ [PostgreSQL, DuckDB, ClickHouse] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) nested))
                    assertEqual (show d <> " skips entire nested comment") 3 (length toks)
                for_ [MySQL, MariaDB, SQLite] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) nested))
                    assertBool (show d <> " closes block comment at first */") (any (isWordRaw "still") toks)
                -- Conditional comments (MySQL / MariaDB only)
                for_ [MySQL, MariaDB] $ \d -> do
                    let toks = map locValue (substantiveTokens (lexSQL (dialectProfile d) "/*!50000 SELECT 1 */"))
                    assertEqual (show d <> " tags conditional comment") [TokTrivia TriviaConditionalComment] toks
                for_ [PostgreSQL, SQLite, DuckDB, ClickHouse] $ \d -> do
                    let toks = map locValue (substantiveTokens (lexSQL (dialectProfile d) "/*!50000 SELECT 1 */"))
                    assertEqual (show d <> " treats /*! as regular block comment") [TokTrivia TriviaBlockComment] toks
                -- E'...' escape strings (PG / DuckDB only)
                for_ [PostgreSQL, DuckDB] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT E'a\\'b';"))
                    assertBool (show d <> " lexes E'...' as LitEscapeString") $
                        TokLiteral LitEscapeString "E'a\\'b'" `elem` toks
                for_ [MySQL, MariaDB, SQLite, ClickHouse] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT E'a';"))
                    assertBool (show d <> " lexes E as word before 'a'") $
                        any (isWordRaw "E") toks && TokLiteral LitString "'a'" `elem` toks
                -- MySQL/MariaDB @user / @@sys vs PG $1 / ClickHouse operators
                for_ [MySQL, MariaDB] $ \d -> do
                    let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT @u, @@global.mode;"))
                    assertBool (show d <> " lexes @user and @@sys") $
                        TokUserVar "@u" `elem` toks && TokSysVar "@@global.mode" `elem` toks
                let pgToks = map locValue (nonTriviaTokens (lexSQL (dialectProfile PostgreSQL) "SELECT $1, a @> b;"))
                assertBool "PG lexes $1 param and @> operator" $
                    TokParam "$1" `elem` pgToks && TokOperator "@>" `elem` pgToks
                let chToks =
                        map
                            locValue
                            ( nonTriviaTokens
                                (lexSQL (dialectProfile ClickHouse) "SELECT data.:Int64, x::Int32, j->'a', j->>'b', @v := 1;")
                            )
                assertBool "ClickHouse operators ::, .:, ->, ->>, := present" $
                    all (`elem` chToks) [TokDotColon, TokDoubleColon, TokArrow, TokDoubleArrow, TokColonEq]
        , testCase "dialect isolation: dialect-specific keywords are isolated" $ do
            let pgRes = map locValue (nonTriviaTokens (lexSQL (dialectProfile PostgreSQL) "SELECT ilike, qualify;"))
                duckRes = map locValue (nonTriviaTokens (lexSQL (dialectProfile DuckDB) "SELECT ilike, qualify;"))
            assertEqual
                "ILIKE is keyword in PG, QUALIFY is ident in PG"
                [ Just KwSelect
                , Just KwIlike
                , Nothing
                , Nothing
                , Nothing
                ]
                (map wordKw pgRes)
            assertEqual
                "ILIKE is ident in DuckDB, QUALIFY is keyword in DuckDB"
                [ Just KwSelect
                , Nothing
                , Nothing
                , Just KwQualify
                , Nothing
                ]
                (map wordKw duckRes)
        , testCase "numeric, range, hex, and exponent edge cases lex with valid spans" $ do
            let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile PostgreSQL) "1..2, 1.e2, 0x, 1e+a"))
            assertEqual
                "numeric boundary tokens"
                [ TokLiteral LitNumber "1"
                , TokOperator ".."
                , TokLiteral LitNumber "2"
                , TokComma
                , TokLiteral LitNumber "1.e2"
                , TokComma
                , TokLiteral LitNumber "0"
                , TokWord (WordToken "x" Nothing Nothing)
                , TokComma
                , TokLiteral LitNumber "1"
                , TokWord (WordToken "e" Nothing Nothing)
                , TokPlus
                , TokWord (WordToken "a" Nothing Nothing)
                ]
                toks
        , testCase "dialect isolation: MySQL/MariaDB -- requires whitespace, control char, or EOF" $ do
            for_ [MySQL, MariaDB] $ \d -> do
                let noSpace = lexSQL (dialectProfile d) "SELECT 1--1"
                    noSpaceToks = map locValue (nonTriviaTokens noSpace)
                    noSpaceComments = filter (isCommentToken . locValue) (V.toList (lexTokens noSpace))
                assertEqual (show d <> " SELECT 1--1 has no comment") [] noSpaceComments
                assertEqual
                    (show d <> " SELECT 1--1 splits minus ops")
                    [ TokWord (WordToken "SELECT" Nothing (Just KwSelect))
                    , TokLiteral LitNumber "1"
                    , TokMinus
                    , TokMinus
                    , TokLiteral LitNumber "1"
                    ]
                    noSpaceToks
                for_ ["SELECT 1-- c\n, 2", "SELECT 1--\t c\n, 2", "SELECT 1--"] $ \commented -> do
                    let res = lexSQL (dialectProfile d) commented
                        comments = filter (isCommentToken . locValue) (V.toList (lexTokens res))
                    assertEqual
                        (show d <> " comment token for " <> show commented)
                        [TokTrivia TriviaLineComment]
                        (map locValue comments)
            for_ [PostgreSQL, SQLite, DuckDB, ClickHouse] $ \d -> do
                let res = lexSQL (dialectProfile d) "SELECT 1--1"
                    toks = map locValue (nonTriviaTokens res)
                    comments = filter (isCommentToken . locValue) (V.toList (lexTokens res))
                assertEqual (show d <> " always comments --1") [TokTrivia TriviaLineComment] (map locValue comments)
                assertEqual
                    (show d <> " omits --1 from tokens")
                    [TokWord (WordToken "SELECT" Nothing (Just KwSelect)), TokLiteral LitNumber "1"]
                    toks
        , testCase "dialect isolation: literal prefixes X', B', N', and PG U&'...' / U&\"...\"" $ do
            for_ [PostgreSQL, MySQL, MariaDB, SQLite, DuckDB, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT X'0a'"))
                assertEqual
                    (show d <> " lexes X'0a'")
                    [TokWord (WordToken "SELECT" Nothing (Just KwSelect)), TokLiteral LitHexString "X'0a'"]
                    toks
            for_ [PostgreSQL, MySQL, MariaDB, DuckDB, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT B'01'"))
                assertEqual
                    (show d <> " lexes B'01'")
                    [TokWord (WordToken "SELECT" Nothing (Just KwSelect)), TokLiteral LitBitString "B'01'"]
                    toks
            assertEqual
                "SQLite does not treat B'01' as bit string"
                [ TokWord (WordToken "SELECT" Nothing (Just KwSelect))
                , TokWord (WordToken "B" Nothing Nothing)
                , TokLiteral LitString "'01'"
                ]
                (map locValue (nonTriviaTokens (lexSQL (dialectProfile SQLite) "SELECT B'01'")))
            for_ [PostgreSQL, MySQL, MariaDB, DuckDB] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT N'abc'"))
                assertEqual
                    (show d <> " lexes N'abc'")
                    [TokWord (WordToken "SELECT" Nothing (Just KwSelect)), TokLiteral LitNationalString "N'abc'"]
                    toks
            for_ [SQLite, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT N'abc'"))
                assertEqual
                    (show d <> " does not treat N'abc' as national string")
                    [ TokWord (WordToken "SELECT" Nothing (Just KwSelect))
                    , TokWord (WordToken "N" Nothing Nothing)
                    , TokLiteral LitString "'abc'"
                    ]
                    toks
            let pgToks =
                    map locValue (nonTriviaTokens (lexSQL (dialectProfile PostgreSQL) "SELECT U&'a!0061', U&\"col\""))
            assertEqual
                "PostgreSQL lexes U&'...' and U&\"...\""
                [ TokWord (WordToken "SELECT" Nothing (Just KwSelect))
                , TokLiteral LitUnicodeString "U&'a!0061'"
                , TokComma
                , TokWord (WordToken "U&\"col\"" (Just QuoteUnicodeDouble) Nothing)
                ]
                pgToks
            for_ [MySQL, MariaDB, SQLite, DuckDB, ClickHouse] $ \d -> do
                let toks = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT U&'a', U&\"b\""))
                assertBool
                    (show d <> " must not lex LitUnicodeString or QuoteUnicodeDouble")
                    ( not
                        ( any
                            ( \case
                                TokLiteral LitUnicodeString _ -> True
                                TokWord WordToken {wordQuote = Just QuoteUnicodeDouble} -> True
                                _ -> False
                            )
                            toks
                        )
                    )
        , testCase "dialect isolation: // line comment, .: tuple op, => named args, and $foo params" $ do
            let chSlash = lexSQL (dialectProfile ClickHouse) "SELECT 1 // note\n, 2"
            assertEqual
                "ClickHouse treats // as line comment"
                [ TokWord (WordToken "SELECT" Nothing (Just KwSelect))
                , TokLiteral LitNumber "1"
                , TokComma
                , TokLiteral LitNumber "2"
                ]
                (map locValue (nonTriviaTokens chSlash))
            for_ [PostgreSQL, MySQL, MariaDB, SQLite, DuckDB] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT 1 // note\n, 2"))
                assertBool (show d <> " preserves token after //") (any (isWordRaw "note") vals)
            let chDotColon = map locValue (nonTriviaTokens (lexSQL (dialectProfile ClickHouse) "SELECT tup.:1"))
            assertBool "ClickHouse lexes TokDotColon" (TokDotColon `elem` chDotColon)
            for_ [PostgreSQL, MySQL, MariaDB, SQLite, DuckDB] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT tup.:1"))
                assertBool
                    (show d <> " splits .: into TokDot and TokColon")
                    (TokDot `elem` vals && TokColon `elem` vals && TokDotColon `notElem` vals)
            for_ [PostgreSQL, DuckDB] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT f(a => 1)"))
                assertBool (show d <> " lexes TokEqualsGreater") (TokEqualsGreater `elem` vals)
            for_ [MySQL, MariaDB, SQLite, ClickHouse] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT f(a => 1)"))
                assertBool
                    (show d <> " splits => into TokEq and '>'")
                    (TokEqualsGreater `notElem` vals && TokEq `elem` vals)
            for_ [SQLite, DuckDB] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT $foo"))
                assertBool (show d <> " lexes named $foo parameter") (TokParam "$foo" `elem` vals)
            for_ [PostgreSQL, MySQL, MariaDB, ClickHouse] $ \d -> do
                let vals = map locValue (nonTriviaTokens (lexSQL (dialectProfile d) "SELECT $foo"))
                assertBool (show d <> " does not lex named $foo parameter") (TokParam "$foo" `notElem` vals)
        , testCase "parser + invariants: U&'...' UESCAPE '!', named => args, and gated rejections" $ do
            let pgSql = "SELECT U&'a!0061' UESCAPE '!', U&\"my col\", f(a => 1);"
            case parseScript (dialectProfile PostgreSQL) pgSql of
                Left err -> assertFailure ("PostgreSQL parse failed: " <> show err)
                Right parsed -> do
                    assertEqual "PG stmt count" 1 (length (parsedScriptStatements parsed))
                    for_ (parsedScriptStatements parsed) (validateStatementInvariants pgSql)
            let duckSql = "SELECT f(a => 1);"
            case parseScript (dialectProfile DuckDB) duckSql of
                Left err -> assertFailure ("DuckDB parse failed: " <> show err)
                Right parsed -> for_ (parsedScriptStatements parsed) (validateStatementInvariants duckSql)
            for_ [MySQL, MariaDB] $ \d ->
                assertBool (show d <> " parses SELECT 1--1;") $
                    case parseScript (dialectProfile d) "SELECT 1--1;" of
                        Right p -> length (parsedScriptStatements p) == 1
                        Left _ -> False
            for_ [PostgreSQL, MySQL, MariaDB, SQLite, DuckDB, ClickHouse] $ \d ->
                assertBool
                    (show d <> " rejects SELECT 1 => 2;")
                    (isLeft (parseScript (dialectProfile d) "SELECT 1 => 2;"))
            assertBool "SQLite rejects B'01'" (isLeft (parseScript (dialectProfile SQLite) "SELECT B'01';"))
            for_ [SQLite, ClickHouse] $ \d ->
                assertBool (show d <> " rejects N'abc'") (isLeft (parseScript (dialectProfile d) "SELECT N'abc';"))
        , testProperty
            "lexSQL round-trips arbitrary generated SQL snippets across all dialects"
            propLexRoundTrip
        ]
    where
        unsafeSlice bs (ByteSpan s e) = BS.take (e - s) (BS.drop s bs)
        isDollarLit (TokLiteral LitDollarString _) = True
        isDollarLit _ = False
        isWordRaw target (TokWord WordToken {wordRaw = raw}) = raw == target
        isWordRaw _ _ = False
        wordKw (TokWord WordToken {wordKeyword = mKw}) = mKw
        wordKw _ = Nothing

-- ---------------------------------------------------------------------------
-- Splitter tests
-- ---------------------------------------------------------------------------

splitterTests :: TestTree
splitterTests =
    testGroup
        "Occam.Frontend.Splitter"
        [ testCase "ignores empty, comment-only, and semicolon-only inputs" $ do
            for_ ["", "   \n\t ", "; ;; ;", "-- comment\n/* block */"] $ \sql ->
                assertEqual ("empty units for " <> show sql) (Right []) (splitSQL (dialectProfile PostgreSQL) sql)
        , testCase "preserves semicolons inside strings, quoted idents, comments, and parens" $ do
            let sql = "SELECT 'a;b', \"c;d\", /* x;y */ (1; SELECT 2;) /* trail;comment */; -- eol;comment\nSELECT 3;"
            case splitSQL (dialectProfile PostgreSQL) sql of
                Left err -> assertFailure (show err)
                Right [u0, u1] -> do
                    assertEqual
                        "first unit slice excludes trailing comment"
                        "SELECT 'a;b', \"c;d\", /* x;y */ (1; SELECT 2;)"
                        (sliceUnit sql u0)
                    assertEqual "second unit slice" "SELECT 3" (sliceUnit sql u1)
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
        , testCase "tracks BEGIN ... END, nested CASE ... END, and transactions" $ do
            let sqliteSql =
                    "BEGIN; INSERT INTO t VALUES (1); COMMIT;\n"
                        <> "CREATE TRIGGER tr AFTER INSERT ON t BEGIN "
                        <> "SELECT CASE WHEN NEW.x > 0 THEN 1 ELSE 0 END; "
                        <> "INSERT INTO log VALUES (NEW.x); "
                        <> "END;\n"
                        <> "SELECT 99;"
            case splitSQL (dialectProfile SQLite) sqliteSql of
                Left err -> assertFailure (show err)
                Right [u0, u1, u2, u3, u4] -> do
                    assertEqual "tx begin" "BEGIN" (sliceUnit sqliteSql u0)
                    assertEqual "tx insert" "INSERT INTO t VALUES (1)" (sliceUnit sqliteSql u1)
                    assertEqual "tx commit" "COMMIT" (sliceUnit sqliteSql u2)
                    assertBool
                        "trigger kept whole"
                        ( BSC.isPrefixOf "CREATE TRIGGER tr" (sliceUnit sqliteSql u3)
                            && BSC.isSuffixOf "END" (sliceUnit sqliteSql u3)
                        )
                    assertEqual "trailing select" "SELECT 99" (sliceUnit sqliteSql u4)
                Right units -> assertFailure ("expected 5 units, got " <> show (length units))
            -- MySQL / MariaDB nested IF / CASE / LOOP / WHILE / REPEAT inside BEGIN ... END
            let mysqlSql =
                    "CREATE PROCEDURE p() BEGIN "
                        <> "IF x > 0 THEN SELECT 1; ELSE SELECT 2; END IF; "
                        <> "CASE x WHEN 1 THEN SELECT 3; END CASE; "
                        <> "LOOP SELECT 4; END LOOP; "
                        <> "WHILE x > 0 DO SELECT 5; END WHILE; "
                        <> "REPEAT SELECT 6; UNTIL x > 0 END REPEAT; "
                        <> "END; SELECT 7;"
            case splitSQL (dialectProfile MariaDB) mysqlSql of
                Left err -> assertFailure (show err)
                Right [_, u1] -> assertEqual "trailing select" "SELECT 7" (sliceUnit mysqlSql u1)
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
            -- BEGIN / END inside parens in CREATE TABLE do not push blocks
            let colsSql = "CREATE TABLE t (begin INT, end INT); SELECT 1;"
            case splitSQL (dialectProfile PostgreSQL) colsSql of
                Left err -> assertFailure (show err)
                Right units -> assertEqual "2 statements" 2 (length units)
            -- Unclosed expression CASE does not swallow following statement
            let brokenCase = "SELECT CASE WHEN 1 THEN 2; SELECT 3;"
            case splitSQL (dialectProfile PostgreSQL) brokenCase of
                Left err -> assertFailure (show err)
                Right units -> assertEqual "broken expr CASE splits at ;" 2 (length units)
        , testCase "does not misclassify BEGIN as compound block or REPEAT()/CURSOR FOR inside procedures" $ do
            for_ [PostgreSQL, MySQL, MariaDB] $ \d -> do
                let sqlId = "SELECT begin FROM t; CREATE TABLE begin (x INT); SELECT 1 AS begin; SELECT 2;"
                case splitSQL (dialectProfile d) sqlId of
                    Left err -> assertFailure (show err)
                    Right units ->
                        assertEqual
                            (show d <> " splits BEGIN identifier statements")
                            [ "SELECT begin FROM t"
                            , "CREATE TABLE begin (x INT)"
                            , "SELECT 1 AS begin"
                            , "SELECT 2"
                            ]
                            (map (sliceUnit sqlId) units)
            for_ [MySQL, MariaDB] $ \d -> do
                let procSql =
                        "CREATE PROCEDURE p() lbl: BEGIN "
                            <> "DECLARE c CURSOR FOR SELECT 1; "
                            <> "SELECT REPEAT('x', 5); "
                            <> "SELECT a FROM t FOR UPDATE; "
                            <> "END lbl; SELECT 42;"
                case splitSQL (dialectProfile d) procSql of
                    Left err -> assertFailure (show err)
                    Right [u0, u1] -> do
                        assertBool
                            (show d <> " proc kept whole")
                            (BSC.isPrefixOf "CREATE PROCEDURE p()" (sliceUnit procSql u0))
                        assertEqual (show d <> " trailing select isolated") "SELECT 42" (sliceUnit procSql u1)
                    Right units -> assertFailure (show d <> " expected 2 units, got " <> show (length units))
            let trigBeginTbl =
                    "CREATE TRIGGER tr AFTER INSERT ON begin BEGIN INSERT INTO log VALUES (1); END; SELECT 2;"
            case splitSQL (dialectProfile SQLite) trigBeginTbl of
                Left err -> assertFailure (show err)
                Right [u0, u1] -> do
                    assertBool
                        "trigger on table named begin kept whole"
                        (BSC.isPrefixOf "CREATE TRIGGER tr" (sliceUnit trigBeginTbl u0))
                    assertEqual "trailing select after trigger on begin" "SELECT 2" (sliceUnit trigBeginTbl u1)
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
            let pgAtomic =
                    "CREATE FUNCTION f() RETURNS int LANGUAGE SQL BEGIN ATOMIC SELECT 1; RETURN 2; END; SELECT 3;"
            case splitSQL (dialectProfile PostgreSQL) pgAtomic of
                Left err -> assertFailure (show err)
                Right [u0, u1] -> do
                    assertBool
                        "PG BEGIN ATOMIC kept whole"
                        (BSC.isPrefixOf "CREATE FUNCTION f()" (sliceUnit pgAtomic u0))
                    assertEqual "PG trailing select" "SELECT 3" (sliceUnit pgAtomic u1)
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
            let mariaAnon = "BEGIN NOT ATOMIC SELECT 1; SELECT 2; END; SELECT 3;"
            case splitSQL (dialectProfile MariaDB) mariaAnon of
                Left err -> assertFailure (show err)
                Right [_, u1] -> assertEqual "MariaDB BEGIN NOT ATOMIC trailing select" "SELECT 3" (sliceUnit mariaAnon u1)
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
        , testCase "supports MySQL/MariaDB client DELIMITER directives" $ do
            let sql =
                    "DELIMITER //\n"
                        <> "CREATE PROCEDURE p() BEGIN SELECT 1; SELECT 2; END//\n"
                        <> "DELIMITER ;\n"
                        <> "SELECT delimiter FROM t;"
            for_ [MySQL, MariaDB] $ \d ->
                case splitSQL (dialectProfile d) sql of
                    Left err -> assertFailure (show err)
                    Right [u0, u1, u2, u3] -> do
                        assertEqual "delimiter //" "DELIMITER //" (sliceUnit sql u0)
                        assertEqual
                            "procedure body"
                            "CREATE PROCEDURE p() BEGIN SELECT 1; SELECT 2; END"
                            (sliceUnit sql u1)
                        assertEqual "delimiter ;" "DELIMITER ;" (sliceUnit sql u2)
                        assertEqual "ordinary delimiter ident" "SELECT delimiter FROM t" (sliceUnit sql u3)
                    Right units -> assertFailure (show d <> " expected 4 units, got " <> show (length units))
            let wordDelim = "DELIMITER GO\nSELECT 1 GO\nSELECT GOOD FROM t GO\nDELIMITER ;\nSELECT 3;"
            case splitSQL (dialectProfile MySQL) wordDelim of
                Left err -> assertFailure (show err)
                Right [u0, u1, u2, u3, u4] -> do
                    assertEqual "delimiter GO" "DELIMITER GO" (sliceUnit wordDelim u0)
                    assertEqual "stmt 1" "SELECT 1" (sliceUnit wordDelim u1)
                    assertEqual "stmt 2 with GOOD" "SELECT GOOD FROM t" (sliceUnit wordDelim u2)
                    assertEqual "delimiter ;" "DELIMITER ;" (sliceUnit wordDelim u3)
                    assertEqual "stmt 3" "SELECT 3" (sliceUnit wordDelim u4)
                Right units -> assertFailure ("expected 5 units for DELIMITER GO, got " <> show (length units))
        , testCase "lexical-error suffix isolation preserves prior top-level boundaries" $ do
            let sql1 = "SELECT 1; SELECT 'unterminated"
            case splitSQL (dialectProfile SQLite) sql1 of
                Left err -> assertFailure (show err)
                Right [u0, u1] -> do
                    assertEqual "first unit clean" "SELECT 1" (sliceUnit sql1 u0)
                    assertEqual "first unit no error" Nothing (splitUnitLexError u0)
                    assertEqual "second unit covers error tail" "SELECT 'unterminated" (sliceUnit sql1 u1)
                    assertBool "second unit records LexUnterminatedString" $
                        fmap lexErrorKind (splitUnitLexError u1) == Just LexUnterminatedString
                Right units -> assertFailure ("expected 2 units, got " <> show (length units))
            -- Lexical error inside compound BEGIN ... END must roll back to before CREATE TRIGGER, NOT inner semicolon!
            let sql2 =
                    "SELECT 1; CREATE TRIGGER tr AFTER INSERT ON t BEGIN "
                        <> "INSERT INTO a VALUES (1); INSERT INTO b VALUES ('unterminated"
            case splitSQL (dialectProfile SQLite) sql2 of
                Left err -> assertFailure (show err)
                Right [u0, u1] -> do
                    assertEqual "first unit" "SELECT 1" (sliceUnit sql2 u0)
                    assertBool "second unit starts at CREATE TRIGGER" $
                        BSC.isPrefixOf "CREATE TRIGGER" (sliceUnit sql2 u1)
                Right units ->
                    assertFailure
                        ("expected 2 units (does not split inside broken trigger), got " <> show (length units))
        , testCase
            "dialect isolation: BEGIN ATOMIC (PG), anonymous BEGIN (MariaDB), and non-compound CREATE targets"
            $ do
                let atomicSql = "BEGIN ATOMIC SELECT 1; SELECT 2; END; SELECT 3;"
                case splitSQL (dialectProfile PostgreSQL) atomicSql of
                    Left err -> assertFailure (show err)
                    Right [u0, u1] -> do
                        assertEqual "PG atomic block" "BEGIN ATOMIC SELECT 1; SELECT 2; END" (sliceUnit atomicSql u0)
                        assertEqual "PG trailing stmt" "SELECT 3" (sliceUnit atomicSql u1)
                    Right units -> assertFailure ("PG expected 2 units for BEGIN ATOMIC, got " <> show (length units))
                for_ [SQLite, MySQL] $ \d ->
                    case splitSQL (dialectProfile d) atomicSql of
                        Left err -> assertFailure (show err)
                        Right units -> assertEqual (show d <> " splits BEGIN ATOMIC on semicolons") 4 (length units)
                let mariaAnon = "BEGIN NOT ATOMIC SELECT 1; SELECT 2; END; SELECT 3;"
                case splitSQL (dialectProfile MariaDB) mariaAnon of
                    Left err -> assertFailure (show err)
                    Right [u0, u1] -> do
                        assertEqual
                            "MariaDB anonymous BEGIN block"
                            "BEGIN NOT ATOMIC SELECT 1; SELECT 2; END"
                            (sliceUnit mariaAnon u0)
                        assertEqual "MariaDB trailing stmt" "SELECT 3" (sliceUnit mariaAnon u1)
                    Right units -> assertFailure ("MariaDB expected 2 units, got " <> show (length units))
                case splitSQL (dialectProfile MySQL) mariaAnon of
                    Left err -> assertFailure (show err)
                    Right units -> assertEqual "MySQL splits top-level BEGIN NOT ATOMIC" 4 (length units)
                for_
                    [ (DuckDB, "CREATE SECRET begin; SELECT 2;")
                    , (ClickHouse, "CREATE DICTIONARY begin; SELECT 2;")
                    , (PostgreSQL, "CREATE CONVERSION begin; SELECT 2;")
                    , (PostgreSQL, "CREATE TABLESPACE begin; SELECT 2;")
                    , (PostgreSQL, "CREATE PUBLICATION begin; SELECT 2;")
                    ]
                    $ \(d, sql) ->
                        case splitSQL (dialectProfile d) sql of
                            Left err -> assertFailure (show err)
                            Right units -> assertEqual (show d <> " non-compound " <> BSC.unpack sql) 2 (length units)
        ]

builtinFunctionParserTests :: TestTree
builtinFunctionParserTests =
    testGroup
        "Built-in function syntax & AST invariants"
        [ testCase
            "PostgreSQL special keyword functions, XML, SQL/JSON, VARIADIC, and named args pass + validate invariants"
            $ do
                let sql =
                        BSC.unlines
                            [ "SELECT EXTRACT(YEAR FROM d), SUBSTRING(s FROM 1 FOR 3), SUBSTRING(s SIMILAR 'a%' ESCAPE '#'), TRIM(LEADING 'x' FROM s), OVERLAY(s PLACING 'y' FROM 2 FOR 1), NORMALIZE(s, NFC), s IS NOT NFKD NORMALIZED, TREAT(j AS json) FROM t;"
                            , "SELECT XMLELEMENT(NAME row, XMLATTRIBUTES(id AS attr), name), XMLFOREST(a AS x, b), XMLPARSE(DOCUMENT '<a/>' STRIP WHITESPACE), XMLPI(NAME php, 'echo 1'), XMLROOT(x, VERSION '1.0', STANDALONE YES), XMLSERIALIZE(DOCUMENT x AS text NO INDENT) FROM t;"
                            , "SELECT JSON_OBJECT('k' VALUE v NULL ON NULL WITH UNIQUE KEYS RETURNING jsonb), JSON_ARRAY(SELECT a FROM t), JSON_EXISTS(doc, '$.a' PASSING 1 AS p FALSE ON ERROR), JSON_QUERY(doc, '$.*' WITH UNCONDITIONAL WRAPPER KEEP QUOTES EMPTY ARRAY ON EMPTY), JSON_VALUE(doc, '$.n' RETURNING INT DEFAULT 0 ON EMPTY NULL ON ERROR), JSON_OBJECTAGG(k VALUE v NULL ON NULL), JSON_ARRAYAGG(v ORDER BY v NULL ON NULL), JSON_SCALAR(1), JSON_SERIALIZE(doc RETURNING text) FROM t;"
                            , "SELECT jt.x, xt.y FROM JSON_TABLE(doc, '$.items[*]' COLUMNS (id FOR ORDINALITY, x INT PATH '$.x' DEFAULT 0 ON EMPTY)) AS jt, XMLTABLE('/root/item' PASSING xml_doc COLUMNS y TEXT PATH '@name' NOT NULL) AS xt;"
                            , "SELECT f(VARIADIC ARRAY[1, 2]), f(1, a => 2, b := 3);"
                            ]
                case parseScript (dialectProfile PostgreSQL) sql of
                    Left err -> assertFailure ("PostgreSQL built-in parse failed: " <> show err)
                    Right parsed -> do
                        assertEqual "PG statement count" 5 (length (parsedScriptStatements parsed))
                        for_ (parsedScriptStatements parsed) (validateStatementInvariants sql)
        , testCase
            "dialect named-arg, VARIADIC, curried, NULLS treatment, and keyword built-in gates reject invalid dialects"
            $ do
                let acceptValid d sql =
                        case parseScript (dialectProfile d) sql of
                            Left err -> assertFailure (show d <> " failed on valid " <> BSC.unpack sql <> ": " <> show err)
                            Right parsed -> for_ (parsedScriptStatements parsed) (validateStatementInvariants sql)
                    rejectInvalid d sql =
                        assertBool
                            (show d <> " must reject " <> BSC.unpack sql)
                            (isLeft (parseScript (dialectProfile d) sql))

                acceptValid DuckDB "SELECT f(VARIADIC [1, 2]);"
                acceptValid
                    DuckDB
                    "SELECT f(a := 1, b => 2), first_value(x IGNORE NULLS) OVER () FROM t;"
                rejectInvalid DuckDB "SELECT s IS NORMALIZED FROM t;"
                rejectInvalid PostgreSQL "SELECT f(VARIADIC xs, 1);"
                for_ [MySQL, MariaDB, SQLite, ClickHouse] $ \d -> do
                    rejectInvalid d "SELECT f(VARIADIC xs);"
                    rejectInvalid d "SELECT f(a => 1);"
                    rejectInvalid d "SELECT f(a := 1);"

                acceptValid
                    MySQL
                    "SELECT (@u := 1), EXTRACT(YEAR FROM d), TRIM(BOTH ' ' FROM s), FIRST_VALUE(x) RESPECT NULLS OVER (), JSON_VALUE(doc, '$.x' RETURNING SIGNED DEFAULT 0 ON EMPTY) FROM t, JSON_TABLE(doc, '$[*]' COLUMNS (a INT PATH '$.a')) AS jt;"
                acceptValid
                    MariaDB
                    "SELECT (@u := 1), MEDIAN(x) WITHIN GROUP (ORDER BY x) OVER (), x FROM t, JSON_TABLE(doc, '$[*]' COLUMNS (a INT PATH '$.a')) AS jt;"
                rejectInvalid MariaDB "SELECT SUM(x) WITHIN GROUP (ORDER BY x) OVER () FROM t;"
                rejectInvalid MariaDB "SELECT FIRST_VALUE(x) RESPECT NULLS OVER () FROM t;"
                rejectInvalid PostgreSQL "SELECT FIRST_VALUE(x) RESPECT NULLS OVER () FROM t;"
                rejectInvalid SQLite "SELECT FIRST_VALUE(x) RESPECT NULLS OVER () FROM t;"

                acceptValid
                    ClickHouse
                    "SELECT quantile(0.5)(x), sumIf(x, p), any(x) RESPECT NULLS, EXTRACT(YEAR FROM d), extract(s, 'a.*') FROM t;"
                rejectInvalid PostgreSQL "SELECT quantile(0.5)(x) FROM t;"
                rejectInvalid DuckDB "SELECT quantile(0.5)(x) FROM t;"

                for_
                    [ "SELECT EXTRACT(YEAR FROM d);"
                    , "SELECT SUBSTRING(s FROM 1 FOR 2);"
                    , "SELECT TRIM(LEADING 'a' FROM s);"
                    , "SELECT OVERLAY(s PLACING 'a' FROM 1);"
                    , "SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a')) AS jt;"
                    ]
                    $ \sql ->
                        rejectInvalid SQLite sql

                acceptValid
                    PostgreSQL
                    "SELECT NORMALIZE(s), JSON_OBJECT(RETURNING jsonb), JSON_OBJECT('k' VALUE v FORMAT JSON), JSON_VALUE(doc FORMAT JSON, '$.a' NULL ON EMPTY ERROR ON ERROR), JSON_QUERY(doc FORMAT JSON, '$.a' RETURNING jsonb), JSON_OBJECTAGG(k : v FORMAT JSON), JSON_ARRAYAGG(v FORMAT JSON), JSON_SERIALIZE(doc FORMAT JSON), XMLSERIALIZE(DOCUMENT x AS text INDENT) FROM t;"
                acceptValid DuckDB "SELECT JSON_ARRAYAGG(v ORDER BY v), SUBSTRING(s FOR 2) FROM t;"
                acceptValid
                    MariaDB
                    "SELECT JSON_ARRAYAGG(v ORDER BY v), SUBSTR(s FROM 1 FOR 2), JSON_OBJECTAGG(k, v) FROM t;"
                acceptValid
                    MySQL
                    "SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY), SUBSTR(s FROM 1 FOR 2), JSON_OBJECTAGG(k, v) FROM t;"
                acceptValid
                    ClickHouse
                    "SELECT POSITION('a' IN s), POSITION('a', s), EXTRACT(), TRIM(FROM s) FROM t;"

                for_
                    [ "SELECT NORMALIZE(s, BAD_FORM) FROM t;"
                    , "SELECT NORMALIZE() FROM t;"
                    , "SELECT TREAT(x, INT) FROM t;"
                    , "SELECT TREAT() FROM t;"
                    , "SELECT EXTRACT(123 FROM d) FROM t;"
                    , "SELECT EXTRACT() FROM t;"
                    , "SELECT SUBSTRING(s SIMILAR 'a%') FROM t;"
                    , "SELECT TRIM() FROM t;"
                    , "SELECT POSITION('a', s) FROM t;"
                    , "SELECT XMLSERIALIZE(DOCUMENT s AS text NO) FROM t;"
                    , "SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT PATH 'c' NOT NULL NULL) AS xt;"
                    , "SELECT JSON_OBJECT('k' VALUE v, 'x') FROM t;"
                    , "SELECT JSON_OBJECT(NULL ON NULL) FROM t;"
                    , "SELECT JSON_ARRAY(NULL ON NULL) FROM t;"
                    , "SELECT JSON_VALUE(doc, '$.a', 1) FROM t;"
                    , "SELECT JSON_EXISTS(doc, '$.a' WITH WRAPPER) FROM t;"
                    , "SELECT JSON_EXISTS(doc, '$.a' RETURNING INT) FROM t;"
                    , "SELECT JSON_OBJECTAGG(k, v) FROM t;"
                    , "SELECT JSON_ARRAYAGG(v, a) FROM t;"
                    , "SELECT JSON_SCALAR(1 RETURNING INT) FROM t;"
                    , "SELECT JSON_SERIALIZE(doc, 2) FROM t;"
                    ]
                    $ \sql ->
                        rejectInvalid PostgreSQL sql
                for_
                    [ "SELECT TREAT(x, INT) FROM t;"
                    , "SELECT OVERLAY() FROM t;"
                    , "SELECT SUBSTRING(s SIMILAR 'a%' ESCAPE '#') FROM t;"
                    , "SELECT POSITION('a', s) FROM t;"
                    , "COMMIT AND CHAIN;"
                    ]
                    $ \sql ->
                        rejectInvalid DuckDB sql
                for_
                    [ "SELECT EXTRACT('YEAR' FROM d) FROM t;"
                    , "SELECT SUBSTRING(s) FROM t;"
                    , "SELECT TRIM(FROM s) FROM t;"
                    , "SELECT TRIM(s, 'x') FROM t;"
                    , "SELECT JSON_VALUE(doc, '$.a' EMPTY ON ERROR) FROM t;"
                    , "SELECT JSON_ARRAYAGG(v ORDER BY v) FROM t;"
                    , "SELECT JSON_OBJECTAGG(k) FROM t;"
                    , "BEGIN TRANSACTION;"
                    , "END;"
                    ]
                    $ \sql ->
                        rejectInvalid MySQL sql
                for_
                    [ "SELECT TRIM('x' FROM s) FROM t;"
                    , "SELECT TRIM(LEADING FROM s) FROM t;"
                    , "SELECT POSITION() FROM t;"
                    , "SELECT JSON_ARRAYAGG(v ORDER BY v) FROM t;"
                    , "BEGIN;"
                    , "END;"
                    ]
                    $ \sql ->
                        rejectInvalid ClickHouse sql
                rejectInvalid SQLite "START TRANSACTION;"
        ]

ddlAndUtilityParserTests :: TestTree
ddlAndUtilityParserTests =
    testGroup
        "Dialect DDL, utility, and transaction grammar invariants"
        [ testCase "ABORT accepts only the dialect's full rollback forms" $ do
            let accepts dialect sql =
                    assertBool (show dialect <> " accepts " <> BSC.unpack sql) $
                        not (isLeft (parseScript (dialectProfile dialect) sql))
                rejects dialect sql =
                    assertBool (show dialect <> " rejects " <> BSC.unpack sql) $
                        isLeft (parseScript (dialectProfile dialect) sql)
            for_ [DuckDB, PostgreSQL] $ \dialect -> do
                for_
                    [ "ABORT;"
                    , "ABORT WORK;"
                    , "ABORT TRANSACTION;"
                    , "CREATE TABLE abort(k INT); SELECT k AS abort FROM abort;"
                    ]
                    $ accepts dialect
                for_ ["ABORT TO SAVEPOINT s;", "ABORT WORK TRANSACTION;", "ABORT AND RELEASE;"] $
                    rejects dialect
            accepts PostgreSQL "ABORT AND CHAIN;"
            accepts PostgreSQL "ABORT WORK AND NO CHAIN;"
            rejects DuckDB "ABORT AND CHAIN;"
            rejects DuckDB "ABORT AND NO CHAIN;"
            for_ [SQLite, MySQL, MariaDB, ClickHouse] $ \dialect -> rejects dialect "ABORT;"
            accepts SQLite "INSERT OR ABORT INTO t VALUES(1);"
        , testCase "DuckDB START uses the same optional spelling as BEGIN" $ do
            let accepts dialect sql = not (isLeft (parseScript (dialectProfile dialect) sql))
            for_
                [ "START;"
                , "START WORK;"
                , "START TRANSACTION;"
                , "START READ ONLY;"
                , "START WORK READ WRITE;"
                , "CREATE TABLE start(k INT); SELECT k AS start FROM start;"
                ]
                $ \sql ->
                    assertBool (BSC.unpack sql) (accepts DuckDB sql)
            for_
                [ "START TRANSACTION WORK;"
                , "START IMMEDIATE;"
                , "START WITH CONSISTENT SNAPSHOT;"
                , "START READ ONLY READ WRITE;"
                ]
                $ \sql ->
                    assertBool (BSC.unpack sql) (not (accepts DuckDB sql))
            for_ [PostgreSQL, MySQL, MariaDB] $ \dialect -> do
                assertBool "existing START TRANSACTION" (accepts dialect "START TRANSACTION;")
                for_ ["START;", "START WORK;", "START READ ONLY;"] $ \sql ->
                    assertBool "other dialects still require TRANSACTION" (not (accepts dialect sql))
        , testCase
            "wildcard modifiers, list comprehensions, LIMIT BY, and WITH TOTALS parse and gate strictly"
            do
                let acceptValid d sql =
                        case parseScript (dialectProfile d) sql of
                            Left err -> assertFailure (show d <> " failed on valid " <> BSC.unpack sql <> ": " <> show err)
                            Right parsed -> for_ (parsedScriptStatements parsed) (validateStatementInvariants sql)
                    rejectInvalid d sql =
                        assertBool
                            (show d <> " must reject " <> BSC.unpack sql)
                            (isLeft (parseScript (dialectProfile d) sql))

                acceptValid DuckDB "SELECT * EXCLUDE (a), t.* EXCLUDE b REPLACE (a + 1 AS a) FROM t;"
                acceptValid DuckDB "SELECT [x + 1 FOR x IN [1, 2, 3] IF x > 1];"
                acceptValid DuckDB "SELECT * EXCEPT (t.a, 'b',) REPLACE (c + 1 AS c) FROM t;"
                acceptValid DuckDB "SELECT * FROM t EXCEPT (TABLE u);"
                acceptValid DuckDB "SELECT * EXCLUDE (t.a,) FROM t;"
                rejectInvalid DuckDB "SELECT * EXCEPT () FROM t;"
                rejectInvalid DuckDB "SELECT * EXCEPT (WHERE) FROM t;"
                rejectInvalid DuckDB "SELECT * EXCLUDE (a) EXCEPT (b) FROM t;"
                rejectInvalid DuckDB "SELECT * REPLACE (a + 1 AS a) EXCLUDE (b) FROM t;"
                rejectInvalid DuckDB "SELECT ARRAY[x FOR x IN [1, 2]];"

                acceptValid DuckDB "SELECT * RENAME a AS x, t.* RENAME (t.a AS x, 'b' AS y,) FROM t;"
                acceptValid DuckDB "SELECT * EXCLUDE (c) REPLACE (b + 1 AS b) RENAME (a AS x) FROM t;"
                acceptValid DuckDB "SELECT * EXCLUDE (s.a) RENAME (u.a AS x) FROM s, u;"
                acceptValid DuckDB "SELECT * RENAME (a AS x, a AS y, b AS y) FROM t;"
                acceptValid DuckDB "SELECT CoLuMnS(* EXCEPT(c) REPLACE (a+1 AS a) RENAME (b AS z)) FROM t;"
                acceptValid DuckDB "SELECT COLUMNS(t.* RENAME (t.b AS z)) FROM t;"
                rejectInvalid DuckDB "SELECT COLUMNS(* EXCLUDE b RENAME (b AS z)) FROM t;"
                rejectInvalid DuckDB "SELECT COLUMNS(* RENAME ()) FROM t;"
                rejectInvalid PostgreSQL "SELECT COLUMNS(* RENAME (b AS z)) FROM t;"
                rejectInvalid DuckDB "SELECT * RENAME () FROM t;"
                rejectInvalid DuckDB "SELECT * RENAME (a AS t.x) FROM t;"
                rejectInvalid DuckDB "SELECT * RENAME (a AS 'x') FROM t;"
                rejectInvalid DuckDB "SELECT * RENAME (a AS SELECT) FROM t;"
                rejectInvalid DuckDB "SELECT * RENAME (a AS x) REPLACE (b + 1 AS b) FROM t;"
                rejectInvalid DuckDB "SELECT * EXCLUDE ('A') RENAME (s.a AS x) FROM s;"
                rejectInvalid DuckDB "SELECT * REPLACE (a + 1 AS \"A\") RENAME (s.a AS x) FROM s;"
                rejectInvalid PostgreSQL "SELECT * RENAME (a AS x) FROM t;"
                rejectInvalid ClickHouse "SELECT * RENAME (a AS x) FROM t;"

                acceptValid
                    ClickHouse
                    "SELECT * EXCEPT (a), t.* EXCEPT 'b', * REPLACE (a + 1 AS a) EXCEPT (c) FROM t;"
                acceptValid
                    ClickHouse
                    "SELECT a, count(*) FROM t GROUP BY a WITH TOTALS LIMIT 2 OFFSET 1 BY a LIMIT 5;"
                acceptValid ClickHouse "SELECT a FROM t LIMIT 1, 2 BY a;"
                rejectInvalid ClickHouse "SELECT * EXCLUDE (a) FROM t;"
                rejectInvalid ClickHouse "SELECT a FROM t LIMIT 5 LIMIT 2 BY a;"
                rejectInvalid ClickHouse "SELECT [x FOR x IN [1, 2]];"

                for_ [PostgreSQL, MySQL, MariaDB, SQLite] \d -> do
                    rejectInvalid d "SELECT * EXCLUDE (a) FROM t;"
                    rejectInvalid d "SELECT * EXCEPT (a) FROM t;"
                    rejectInvalid d "SELECT [x FOR x IN [1, 2]];"
                    rejectInvalid d "SELECT a FROM t LIMIT 2 BY a;"
                    rejectInvalid d "SELECT a FROM t GROUP BY a WITH TOTALS;"
        , testCase "DDL and utility statements enforce dialect gating and invariants" do
            let acceptValid d sql =
                    case parseScript (dialectProfile d) sql of
                        Left err -> assertFailure (show d <> " failed on valid " <> BSC.unpack sql <> ": " <> show err)
                        Right parsed -> for_ (parsedScriptStatements parsed) (validateStatementInvariants sql)
                rejectInvalid d sql =
                    assertBool
                        (show d <> " must reject " <> BSC.unpack sql)
                        (isLeft (parseScript (dialectProfile d) sql))

            acceptValid
                ClickHouse
                "CREATE TABLE t (a Int32, b Int32 MATERIALIZED a + 1 CODEC(LZ4) TTL d + INTERVAL 1 DAY, c Int32 ALIAS a + b) ENGINE = MergeTree ORDER BY a;"
            acceptValid ClickHouse "INSERT INTO t (a, b) SETTINGS async_insert = 1 FORMAT Values (1, 2);"
            acceptValid ClickHouse "INSERT INTO t FORMAT JSONEachRow {\"a\": 1};"
            acceptValid
                ClickHouse
                "CREATE DICTIONARY d (id UInt64, v String) PRIMARY KEY id SOURCE(HTTP(url 'http://localhost')) LAYOUT(FLAT()) LIFETIME(1);"
            acceptValid ClickHouse "DROP DICTIONARY IF EXISTS d ON CLUSTER c1 SYNC;"
            acceptValid ClickHouse "DROP TABLE IF EXISTS t1, t2 ON CLUSTER c1 SYNC;"
            acceptValid ClickHouse "TRUNCATE TABLE IF EXISTS t1 ON CLUSTER c1 SYNC;"
            acceptValid ClickHouse "EXCHANGE TABLES a AND b ON CLUSTER c1;"
            acceptValid ClickHouse "EXCHANGE DICTIONARIES d1 AND d2;"
            acceptValid ClickHouse "EXISTS TEMPORARY TABLE t1;"
            acceptValid ClickHouse "EXISTS DICTIONARY d1;"
            acceptValid ClickHouse "SYSTEM RELOAD DICTIONARY d1 ON CLUSTER c1;"
            acceptValid ClickHouse "DESCRIBE numbers(5);"
            acceptValid ClickHouse "DESCRIBE TABLE t FORMAT Null;"
            rejectInvalid ClickHouse "CREATE TYPE mood AS ENUM ('a', 'b');"

            acceptValid DuckDB "CREATE OR REPLACE SECRET s (TYPE S3);"
            acceptValid DuckDB "CREATE PERSISTENT SECRET IF NOT EXISTS (TYPE S3);"
            rejectInvalid DuckDB "CREATE OR REPLACE SECRET IF NOT EXISTS s (TYPE S3);"
            acceptValid DuckDB "DROP PERSISTENT SECRET IF EXISTS s FROM local_storage;"
            acceptValid DuckDB "CREATE TYPE mood AS ENUM ('a', 'b');"
            acceptValid DuckDB "COMMENT ON TABLE t IS 'doc';"
            acceptValid DuckDB "COMMENT ON COLUMN t.a IS NULL;"
            acceptValid DuckDB "FORCE INSTALL httpfs; LOAD 'httpfs';"
            acceptValid DuckDB "DESCRIBE;"
            acceptValid DuckDB "SUMMARIZE t;"
            rejectInvalid DuckDB "SUMMARIZE;"
            rejectInvalid DuckDB "CALL f;"
            rejectInvalid DuckDB "REINDEX TABLE t;"
            rejectInvalid DuckDB "DO 1;"

            acceptValid PostgreSQL "CREATE TYPE mood AS ENUM ('a', 'b');"
            acceptValid PostgreSQL "DROP TYPE IF EXISTS mood CASCADE;"
            acceptValid PostgreSQL "DROP TABLE IF EXISTS t1, t2 CASCADE;"
            acceptValid PostgreSQL "COMMENT ON POLICY p ON t IS 'rls';"
            acceptValid PostgreSQL "DO LANGUAGE plpgsql $$ BEGIN NULL; END $$;"
            acceptValid PostgreSQL "CALL p(1, 'a');"
            acceptValid PostgreSQL "REINDEX INDEX CONCURRENTLY idx;"
            acceptValid PostgreSQL "REINDEX TABLE t;"
            acceptValid PostgreSQL "REFRESH MATERIALIZED VIEW CONCURRENTLY mv WITH NO DATA;"

            acceptValid MySQL "DO 1, 2;"
            acceptValid MySQL "CALL p(); CALL p;"
            acceptValid MySQL "DROP TABLE IF EXISTS t1, t2;"
            acceptValid
                MySQL
                "CREATE TABLE t (id INT, s DATETIME(6), e DATETIME(6)) PARTITION BY HASH(id) PARTITIONS 4;"
            rejectInvalid
                MySQL
                "CREATE TABLE t (id INT, s DATETIME(6), e DATETIME(6), PERIOD FOR SYSTEM_TIME (s, e)) WITH SYSTEM VERSIONING;"

            acceptValid
                MariaDB
                "CREATE TABLE t (id INT, s TIMESTAMP(6) GENERATED ALWAYS AS ROW START, e TIMESTAMP(6) GENERATED ALWAYS AS ROW END, PERIOD FOR SYSTEM_TIME (s, e)) WITH SYSTEM VERSIONING;"
            acceptValid MariaDB "DO 1 + 1; CALL p;"
            acceptValid MariaDB "DROP SEQUENCE IF EXISTS s1, s2;"

            acceptValid SQLite "REINDEX; REINDEX main.t;"
            rejectInvalid SQLite "DROP TABLE t1, t2;"
            rejectInvalid SQLite "CALL p();"
        ]

sliceUnit :: ByteString -> SplitUnit -> ByteString
sliceUnit bs u =
    let ByteSpan s e = splitUnitSpan u
     in BS.take (e - s) (BS.drop s bs)

-- ---------------------------------------------------------------------------
-- OracleProof parity tests
-- ---------------------------------------------------------------------------

oracleProofTests :: TestTree
oracleProofTests =
    testGroup
        "Occam.Frontend.OracleProof"
        [ testCase "oracleCacheKey dialect gating, whitespace normalization, and comment sensitivity" $ do
            for_ [PostgreSQL, MySQL, MariaDB, ClickHouse] $ \d ->
                assertEqual (show d <> " returns Nothing") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1 AS a;"
            for_ [SQLite, DuckDB] $ \d -> do
                k1 <-
                    nativeOracleCacheKey
                        d
                        "SELECT 1 AS a, 'x;y' AS b, -42 AS c, +7 AS d, NULL AS e, TRUE AS f, FALSE AS g;"
                k2 <-
                    nativeOracleCacheKey
                        d
                        " \n\tSELECT\t1\r\nAS a , 'x;y' AS b,-42 AS c,+7 AS d,NULL AS e,TRUE AS f,FALSE AS g ; "
                assertBool (show d <> " produces key") (isJust k1)
                assertEqual (show d <> " normalizes inter-token whitespace") k1 k2
                assertEqual (show d <> " rejects line comments") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1 AS a -- c\n;"
                assertEqual (show d <> " rejects block comments") Nothing
                    =<< nativeOracleCacheKey d "SELECT /* c */ 1 AS a;"
                assertEqual (show d <> " rejects quoted alias") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1 AS \"a\";"
                assertEqual (show d <> " rejects keyword alias") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1 AS select;"
                assertEqual (show d <> " rejects non-ASCII alias") Nothing
                    =<< nativeOracleCacheKey d (TE.encodeUtf8 "SELECT 1 AS café;")
                assertEqual (show d <> " rejects decimal number") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1.5 AS a;"
                assertEqual (show d <> " rejects hex/escape strings") Nothing
                    =<< nativeOracleCacheKey d "SELECT X'01' AS a;"
                assertEqual (show d <> " rejects NUL byte") Nothing
                    =<< nativeOracleCacheKey d "SELECT '\0' AS a;"
                assertEqual (show d <> " rejects multi-statement") Nothing
                    =<< nativeOracleCacheKey d "SELECT 1 AS a; SELECT 2 AS b;"
        , testCase "duckdbReplayUnits parity across create/insert/query/other and UTF-8 offsets" $ do
            let sql =
                    TE.encodeUtf8 $
                        "CREATE TABLE My_Tbl (a INT, b BIGINT, c VARCHAR, d BOOLEAN, e TINYINT, f SMALLINT, g INTEGER, h HUGEINT);\n"
                            <> "INSERT INTO My_Tbl VALUES (1, 'café'), (-2, NULL), (TRUE, FALSE);\n"
                            <> "SELECT COUNT(*), SUM(a) AS total FROM My_Tbl;\n"
                            <> "SELECT 42 AS answer;\n"
                            <> "CREATE TABLE raw_txt (s TEXT);\n"
                            <> "SELECT * FROM My_Tbl"
            units <- nativeDuckDBReplayUnits sql
            let expectedOffsets = map (+ 1) (BS.findIndices (== 59) sql)
                expected =
                    zipWith
                        (\off (kind, tbl) -> DuckDBReplayUnit off kind tbl)
                        (map Just expectedOffsets ++ [Nothing])
                        [ ("create", Just "my_tbl")
                        , ("insert", Just "my_tbl")
                        , ("query", Just "my_tbl")
                        , ("query", Nothing)
                        , ("other", Nothing)
                        , ("other", Nothing)
                        ]
            assertEqual "replay units match expected classification and byte offsets" expected units
            for_ (zip [0 ..] units) $ \(idx, u) -> case replayUnitEnd u of
                Nothing -> pure ()
                Just endOff ->
                    assertBool
                        ("unit " <> show (idx :: Int) <> " ends right after ';'")
                        (endOff >= 1 && endOff <= BS.length sql && BS.index sql (endOff - 1) == 59)
            assertEqual "NUL byte returns empty replay units" [] (duckdbReplayUnits "SELECT 1;\0")
            assertEqual "lex error returns empty replay units" [] (duckdbReplayUnits "SELECT 'unterminated")
            assertEqual
                "pure oracleCacheKey matches IO wrapper"
                (oracleCacheKey (dialectProfile SQLite) "SELECT 1 AS a;")
                =<< nativeOracleCacheKey SQLite "SELECT 1 AS a;"
        ]

-- ---------------------------------------------------------------------------
-- QuickCheck Generators & Properties
-- ---------------------------------------------------------------------------

newtype GenDialect = GenDialect SQLDialect
    deriving (Show)

instance Arbitrary GenDialect where
    arbitrary = GenDialect <$> elements [minBound .. maxBound]

genSqlChunk :: SQLDialect -> Gen ByteString
genSqlChunk d =
    oneof $
        [ elements
            [ "SELECT "
            , "FROM "
            , "CREATE TABLE t (a INT, b VARCHAR); "
            , "INSERT INTO t VALUES (1, 'a;b'); "
            , TE.encodeUtf8 "café "
            , TE.encodeUtf8 "表名 "
            , TE.encodeUtf8 "'你好😀' "
            , "\"q\"\"ident\" "
            , "-- line\n"
            , "/* block */ "
            , "123.45e-2 "
            , "0xdeadbeef "
            , "+ - * / = <> <= >= :: := -> ->> "
            , "( ) , ; "
            , "   \t\r\n"
            ]
        ]
            ++ [ elements ["$$body$$ ", "$tag$x;y$tag$ ", "E'a\\'b' ", "/* a /* b */ c */ ", "$1 "]
               | d `elem` [PostgreSQL, DuckDB]
               ]
            ++ [ elements ["# hash\n", "`bt``x` ", "/*!50000 1*/ ", "@u ", "@@version "] | d `elem` [MySQL, MariaDB]
               ]
            ++ [elements ["[br ident] ", "X'01AF' ", "$p ", ":p ", "@p ", "?1 "] | d == SQLite]
            ++ [elements ["`ch` ", "data.:Int64 ", "/* n /* m */ o */ "] | d == ClickHouse]

propLexRoundTrip :: GenDialect -> Property
propLexRoundTrip (GenDialect d) =
    forAll (BS.concat <$> listOf (genSqlChunk d)) $ \sql ->
        let prof = dialectProfile d
            res = lexSQL prof sql
            toks = V.toList (lexTokens res)
            reconstructed = BS.concat [BS.take (e - s) (BS.drop s sql) | L (ByteSpan s e) _ <- toks]
            contiguous = and [spanEnd sp1 == spanStart sp2 | (L sp1 _, L sp2 _) <- zip toks (drop 1 toks)]
            startsAtZero = null toks || spanStart (locSpan (head' toks)) == 0
            allValidUtf8 = all (\(L sp _) -> isValidSpan sql sp && not (spanIsEmpty sp)) toks
         in case lexError res of
                Just err -> counterexample ("unexpected lex error: " <> show err) False
                Nothing ->
                    counterexample ("dialect=" <> show d <> " sql=" <> show sql) $
                        (reconstructed === sql)
                            .&&. counterexample "contiguous" contiguous
                            .&&. counterexample "startsAtZero" startsAtZero
                            .&&. counterexample "allValidUtf8" allValidUtf8
    where
        head' (x : _) = x
        head' [] = error "unreachable"
