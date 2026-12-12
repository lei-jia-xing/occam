{- | Strict, unfiltered native conformance entry point. The same required
dialects drive preflight and both coverage stages.
-}
module NativeEngineChecks (run, contractTests, selectNative) where

import Control.Exception.Safe (SomeException, displayException, fromException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..))
import Data.Char (isDigit)
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import DependencyChecks.NativeSliceChecks (duckdbNativeSliceChecks)
import DuckDBOracleChecks qualified
import ExtraEngineOracles (
    ExtraOracles (..),
    clickhouseLocalQuery,
    clickhouseSyntaxCheck,
    mysqlClientExecIsolated,
    withExtraOracles,
 )
import FrontendSeedChecks qualified
import Occam.Oracle.DuckDB (executeDuckDBCandidate)
import Occam.Oracle.Sqlite (executeSqliteCandidate)
import Occam.Parser (SQLDialect (..))
import PgQueryOracle (pgQuerySplitCheck, pgQueryVersion)
import SemanticAlignmentChecks qualified
import SyntaxAlignmentChecks qualified
import System.Exit (exitFailure)
import System.IO.Error (ioeGetErrorString)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.Ingredients (tryIngredients)
import Test.Tasty.Runners (consoleTestReporter, installSignalHandlers, testsNames)

selectNative :: [String] -> Either String Bool
selectNative ["--native"] = Right True
selectNative args
    | "--native" `elem` args =
        Left "--native runs every required check; do not combine it with test filters or listing options"
    | otherwise = Right False

requiredDialects :: [SQLDialect]
requiredDialects = [PostgreSQL, SQLite, DuckDB, ClickHouse, MySQL, MariaDB]

run :: IO ()
run = do
    installSignalHandlers
    putStrLn "Strict native preflight (no skipped required engines):"
    withExtraOracles \oracles -> do
        results <- forM requiredDialects \dialect -> do
            result <- try (probe oracles dialect) :: IO (Either SomeException Text)
            case result of
                Left err ->
                    putStrLn
                        ( "  "
                            <> show dialect
                            <> " FAILED: "
                            <> maybe (displayException err) ioeGetErrorString (fromException err)
                        )
                Right version -> putStrLn ("  " <> show dialect <> ": " <> T.unpack version)
            pure result
        when (any isLeft results) exitFailure

        corpus <- FrontendSeedChecks.loadCorpus
        syntax <- requiredGroups (const "syntax") (FrontendSeedChecks.engineTests corpus oracles)
        semantic <- requiredGroups semanticStage (SemanticAlignmentChecks.engineTests oracles)
        syntaxOK <- runPhase "Strict native syntax" (syntax ++ [SyntaxAlignmentChecks.tests oracles])
        semanticOK <-
            runPhase
                "Strict semantic alignment (PostgreSQL model only)"
                (semantic ++ [DuckDBOracleChecks.tests, duckdbNativeSliceChecks])
        unless (syntaxOK && semanticOK) exitFailure

semanticStage :: SQLDialect -> String
semanticStage PostgreSQL = "modeled semantics"
semanticStage _ = "live semantics"

requiredGroups :: (SQLDialect -> String) -> (SQLDialect -> Maybe TestTree) -> IO [TestTree]
requiredGroups stage tree =
    forM requiredDialects \dialect -> do
        let label = show dialect <> " " <> stage dialect
        (group, cases) <- requireStage label (tree dialect)
        putStrLn ("  " <> label <> ": " <> show cases <> " required cases")
        pure (testGroup label [group])

requireStage :: String -> Maybe TestTree -> IO (TestTree, Int)
requireStage label group = do
    tree <- require ("missing " <> label <> " test group") group
    let cases = length (testsNames mempty tree)
    when (cases == 0) (fail ("zero " <> label <> " cases"))
    pure (tree, cases)

runPhase :: String -> [TestTree] -> IO Bool
runPhase name groups =
    -- This mode deliberately does not parse Tasty CLI/env options. The
    -- reported required case counts are all selected and executed on success.
    case tryIngredients [consoleTestReporter] mempty (testGroup name groups) of
        Nothing -> fail ("no reporter available for " <> name)
        Just action -> action

probe :: ExtraOracles -> SQLDialect -> IO Text
probe oracles dialect = do
    result <- timeout 15000000 go
    require "probe timed out" result
    where
        go = case dialect of
            PostgreSQL -> do
                count <- mustSucceed "libpg_query splitter" =<< pgQuerySplitCheck "SELECT 1;"
                unless (count == 1) (fail "libpg_query did not split SELECT 1 into one statement")
                version <- pgQueryVersion
                unless (version >= 10000) (fail "libpg_query returned an unknown PG_VERSION_NUM")
                pure ("libpg_query parser PG_VERSION_NUM=" <> T.pack (show version))
            SQLite ->
                versionRows "SQLite"
                    =<< mustSucceed "SQLite query"
                    =<< executeSqliteCandidate "SELECT sqlite_version(), 4242;"
            DuckDB -> do
                version <-
                    versionRows "DuckDB"
                        =<< mustSucceed "DuckDB query"
                        =<< executeDuckDBCandidate "SELECT version(), 4242;"
                unless (version == "v2.0.1") $
                    fail ("expected DuckDB v2.0.1 for strict conformance, loaded " <> T.unpack version)
                pure version
            ClickHouse -> do
                unless (oracleClickHouse oracles) (fail "ClickHouse binary not found; set OCCAM_CLICKHOUSE_BIN")
                _ <- mustSucceed "clickhouse format" =<< clickhouseSyntaxCheck "SELECT 1;"
                rejectsBad <- isLeft <$> clickhouseSyntaxCheck "SELECT (((;"
                unless rejectsBad (fail "clickhouse format accepted an invalid SQL probe")
                versionLine "clickhouse local"
                    =<< mustSucceed "clickhouse local"
                    =<< clickhouseLocalQuery "SELECT version(), 4242;"
            MySQL ->
                mysqlVersion False
                    =<< require
                        "mysqld not configured; set OCCAM_MYSQLD_BIN and OCCAM_MYSQL_CLIENT_BIN"
                        (oracleMySQL oracles)
            MariaDB ->
                mysqlVersion True
                    =<< require
                        "mariadbd not configured; set OCCAM_MARIADBD_BIN and OCCAM_MARIADB_CLIENT_BIN"
                        (oracleMariaDB oracles)

        mysqlVersion maria srv = do
            version <-
                versionLine "MySQL-family client"
                    =<< mustSucceed "client query"
                    =<< mysqlClientExecIsolated srv [] "SELECT VERSION(), 4242;"
            unless (("mariadb" `T.isInfixOf` T.toLower version) == maria) $
                fail ("wrong server family in client result: " <> T.unpack version)
            pure version

versionRows :: String -> [[Value]] -> IO Text
versionRows label [[String version, Number 4242]] = checkVersion label version
versionRows label other = fail (label <> " probe returned unexpected rows: " <> show other)

versionLine :: String -> Text -> IO Text
versionLine label output =
    case T.splitOn "\t" (T.strip output) of
        [version, "4242"] -> checkVersion label version
        _ -> fail (label <> " probe returned unexpected output: " <> show output)

checkVersion :: String -> Text -> IO Text
checkVersion label version
    | major : minor : _ <- T.splitOn "." (fromMaybe version (T.stripPrefix "v" version))
    , numeric major
    , not (T.null (T.takeWhile isDigit minor)) =
        pure version
    | otherwise = fail (label <> " reported an unknown version: " <> show version)
    where
        numeric chunk = not (T.null chunk) && T.all isDigit chunk

require :: String -> Maybe a -> IO a
require message = maybe (fail message) pure

mustSucceed :: (Show e) => String -> Either e a -> IO a
mustSucceed label = either (fail . ((label <> " failed: ") <>) . show) pure

contractTests :: TestTree
contractTests =
    testGroup
        "strict native runner contract"
        [ testCase "strict mode cannot be filtered or listed" do
            assertEqual "ordinary selections unchanged" (Right False) (selectNative ["-p", "parser"])
            assertEqual "strict entry point" (Right True) (selectNative ["--native"])
            forM_
                [["--native", "-p", "parser"], ["--list-tests", "--native"]]
                (assertBool "narrow selection rejected" . isLeft . selectNative)
        , testCase "missing and empty required groups are errors" do
            forM_ [Nothing, Just (testGroup "empty" [])] \group -> do
                result <- try (requireStage "test engine syntax" group) :: IO (Either SomeException (TestTree, Int))
                assertBool "no zero-case success" (isLeft result)
            (_, count) <- requireStage "test engine syntax" (Just (testCase "one check" (pure ())))
            assertEqual "non-empty group" 1 count
        , testCase "wrong or unknown version and no-op runner output are errors" do
            forM_ ["", "4242\n", "unknown\t4242", "8.4.11\t123"] \output -> do
                result <- try (versionLine "test client" output) :: IO (Either SomeException Text)
                assertBool "no unusable runner success" (isLeft result)
            assertEqual "a genuine probe result has version and the expected data" "8.4.11"
                =<< versionLine "test client" "8.4.11\t4242\n"
        ]
