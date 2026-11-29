-- | Contract checks for @harness/sqlancer_driver.sh@ and @harness/squirrel_driver.sh@.
module FuzzerDriverChecks (tests) where

import BatchRunnerChecks.Support (
    getTextField,
    readJsonFile,
    readStrictText,
    requireBinary,
    shellSingleQuote,
    withTempDir,
    writeExec,
 )
import Control.Monad (forM_, void)
import Data.Aeson (Value (..), encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isSpace)
import Data.List (elemIndex, find, findIndex, isInfixOf, isPrefixOf, isSuffixOf, tails)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
 )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Process (CreateProcess (cwd, env), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "Fuzzer Driver Contracts"
        [ testCase
            "SQUIRREL loads compiled config from outside the checkout"
            testSquirrelConfigOutsideCheckout
        , testCase
            "SQLancer help and argument validation"
            testSqlancerHelpAndValidation
        , testCase
            "SQLancer PostgreSQL defaults and option ordering"
            testSqlancerPostgresDefaults
        , testCase
            "SQLancer ClickHouse HTTP port and embedded SQLite"
            testSqlancerClickhouseAndSqlite
        , testCase
            "SQLancer mock execution creates test database and runs in out-dir"
            testSqlancerMockExecution
        , testCase
            "SQUIRREL validation and multi-DBMS dry run"
            testSquirrelValidationAndDryRun
        , testCase
            "SQUIRREL mock execution exports AFL environment"
            testSquirrelMockExecution
        , testCase
            "SQLancer skips sources and javadoc jars in target dir"
            testSqlancerJarFiltering
        , testCase
            "SQUIRREL MySQL and MariaDB server command and mapsize"
            testSquirrelMysqlAndMariadb
        ]

-- ---------------------------------------------------------------------------
-- Shared process and assertion helpers
-- ---------------------------------------------------------------------------

runScript ::
    Maybe FilePath ->
    [(String, String)] ->
    FilePath ->
    [String] ->
    IO (ExitCode, String, String)
runScript mCwd envList script args =
    readCreateProcessWithExitCode
        (proc script args) {cwd = mCwd, env = Just envList}
        ""

cleanEnv :: IO [(String, String)]
cleanEnv = filter ((`notElem` clearedKeys) . fst) <$> getEnvironment

clearedKeys :: [String]
clearedKeys =
    [ "DBMS"
    , "PGHOST"
    , "PGPORT"
    , "PGUSER"
    , "PGPASSWORD"
    , "MYSQL_HOST"
    , "MYSQL_TCP_PORT"
    , "MYSQL_USER"
    , "MYSQL_PWD"
    , "MARIADB_HOST"
    , "MARIADB_TCP_PORT"
    , "MARIADB_USER"
    , "MARIADB_PWD"
    , "CLICKHOUSE_HOST"
    , "CLICKHOUSE_HTTP_PORT"
    , "CLICKHOUSE_USER"
    , "CLICKHOUSE_PASSWORD"
    , "SQLANCER_JAR"
    , "SQUIRREL_HOME"
    , "AFL_MAP_SIZE"
    , "NUM_THREADS"
    ]

baseEnv :: FilePath -> IO [(String, String)]
baseEnv extraBin = do
    parentEnv <- getEnvironment
    let keepKeys = ["PATH", "HOME", "LANG", "LC_ALL", "TERM", "TMPDIR"]
        kept = [(k, v) | (k, v) <- parentEnv, k `elem` keepKeys]
        oldPath = fromMaybe "/usr/bin:/bin" (lookup "PATH" parentEnv)
    pure (("PATH", extraBin <> ":" <> oldPath) : filter ((/= "PATH") . fst) kept)

setEnv :: String -> String -> [(String, String)] -> [(String, String)]
setEnv key value envList = (key, value) : filter ((/= key) . fst) envList

removeEnv :: String -> [(String, String)] -> [(String, String)]
removeEnv key = filter ((/= key) . fst)

withEnv :: [(String, String)] -> [(String, String)] -> [(String, String)]
withEnv base overrides = overrides <> filter ((`notElem` map fst overrides) . fst) base

assertContains :: String -> String -> IO ()
assertContains needle haystack =
    assertBool
        ("expected " <> show needle <> " in:\n" <> haystack)
        (needle `isInfixOf` haystack)

assertNotContains :: String -> String -> IO ()
assertNotContains needle haystack =
    assertBool
        ("did not expect " <> show needle <> " in:\n" <> haystack)
        (not (needle `isInfixOf` haystack))

assertSucceeded :: String -> ExitCode -> String -> IO ()
assertSucceeded ctx ec stderrText =
    assertEqual (ctx <> " failed: " <> stderrText) ExitSuccess ec

assertExitCode :: String -> Int -> ExitCode -> IO ()
assertExitCode ctx expected = assertEqual ctx (ExitFailure expected)

indexOf :: String -> String -> IO Int
indexOf needle haystack =
    maybe
        (assertFailure ("missing " <> show needle <> " in " <> haystack))
        pure
        (findIndex (isPrefixOf needle) (tails haystack))

-- ---------------------------------------------------------------------------
-- JSON config mutation helpers
-- ---------------------------------------------------------------------------

requireArrayField :: Text -> KM.KeyMap Value -> IO [Value]
requireArrayField field obj =
    case KM.lookup (Key.fromText field) obj of
        Just (Array arr) -> pure (V.toList arr)
        _ -> assertFailure ("missing array field " <> T.unpack field)

updateObjectField ::
    Text -> KM.KeyMap Value -> (KM.KeyMap Value -> KM.KeyMap Value) -> IO (KM.KeyMap Value)
updateObjectField field obj f =
    case KM.lookup (Key.fromText field) obj of
        Just (Object inner) ->
            pure (KM.insert (Key.fromText field) (Object (f inner)) obj)
        _ -> assertFailure ("missing object field " <> T.unpack field)

customizeConfig :: Value -> IO Value
customizeConfig (Object root) = do
    squirrelSpecs <- requireArrayField "squirrel" root
    dbmsSpecs <- requireArrayField "dbms" root
    let isSqlite (Object spec) = getTextField "dbms" spec == Just "sqlite"
        isSqlite _ = False
        addRequired (Object spec) =
            let requiredKey = Key.fromText "required"
                withRequired = case KM.lookup requiredKey spec of
                    Just required -> KM.insert requiredKey (appendRequired required) spec
                    Nothing -> spec
             in Object withRequired
        addRequired other = other
        dropSqlancerSubcommand (Object spec) =
            Object (KM.delete (Key.fromText "sqlancer_subcommand") spec)
        dropSqlancerSubcommand other = other
    case find isSqlite squirrelSpecs of
        Nothing -> assertFailure "missing squirrel sqlite spec"
        Just _ -> pure ()
    let squirrelSpecs' = map (\spec -> if isSqlite spec then addRequired spec else spec) squirrelSpecs
        dbmsSpecs' = case dbmsSpecs of
            (first : rest) -> dropSqlancerSubcommand first : rest
            [] -> []
        withSquirrel = KM.insert "squirrel" (Array (V.fromList squirrelSpecs')) root
        withDbms = KM.insert "dbms" (Array (V.fromList dbmsSpecs')) withSquirrel
    withOracle <- updateObjectField "oracle" withDbms (KM.insert "timeout_secs" (Number 0.25))
    withPlans <- updateObjectField "plans" withOracle setSmokePlan
    pure (Object withPlans)
customizeConfig other =
    assertFailure ("expected harness config object, got " <> show other)

appendRequired :: Value -> Value
appendRequired (Array arr) = Array (V.snoc arr (String "输入"))
appendRequired other = other

setSmokePlan :: KM.KeyMap Value -> KM.KeyMap Value
setSmokePlan plans =
    KM.insert "smoke" (Object (KM.union smokeOverrides oldSmoke)) plans
    where
        oldSmoke = case KM.lookup (Key.fromText "smoke") plans of
            Just (Object smoke) -> smoke
            _ -> KM.empty
        smokeOverrides =
            KM.fromList
                [ (Key.fromText "timeout_secs", Number 1.25)
                , (Key.fromText "budget_secs", Number 12.5)
                , (Key.fromText "max_oracle_executions", Number 42)
                ]

-- ---------------------------------------------------------------------------
-- 1. SQUIRREL compiled config outside the checkout
-- ---------------------------------------------------------------------------

testSquirrelConfigOutsideCheckout :: IO ()
testSquirrelConfigOutsideCheckout = do
    root <- getCurrentDirectory
    harnessBin <- requireBinary "OCCAM_HARNESS_BIN" "occam-harness"
    config <- customizeConfig =<< readJsonFile (root </> "config" </> "generated" </> "harness.json")
    let squirrelDriver = root </> "harness" </> "squirrel_driver.sh"
        driverArgs = ["sqlite", "--squirrel-home", "/opt/squirrel", "--dry-run"]
    withTempDir "occam-fuzzer-config" \td -> do
        let configPath = td </> "custom harness.json"
        BSL.writeFile configPath (encode config)
        env <- cleanEnv
        (checkEc, _, checkErr) <-
            runScript (Just td) env harnessBin ["check-config", configPath]
        assertSucceeded "check-config" checkEc checkErr
        let envWithoutHarness =
                removeEnv "OCCAM_HARNESS_JSON" (removeEnv "OCCAM_HARNESS_BIN" env)
            parentPath = fromMaybe "/usr/bin:/bin" (lookup "PATH" env)
            env' = setEnv "PATH" (takeDirectory harnessBin <> ":" <> parentPath) envWithoutHarness
            sources =
                [ ("checkout", [])
                , ("primary", [("OCCAM_HARNESS_BIN", harnessBin), ("OCCAM_HARNESS_JSON", configPath)])
                ]
        forM_ sources \(name, overrides) -> do
            let outDir = td </> name
            (ec, _, err) <-
                runScript (Just td) (withEnv env' overrides) squirrelDriver (driverArgs <> ["--output-dir", outDir])
            assertSucceeded ("SQUIRREL " <> name) ec err
            rendered <- readStrictText (outDir </> "squirrel_config_sqlite.yml")
            if name == "checkout"
                then assertContains "db: sqlite" rendered
                else assertContains "\"输入\"" rendered

        let yamlPath = td </> "custom.yml"
        writeFile yamlPath "---\ndb: sqlite\n"
        (explicitEc, explicitOut, explicitErr) <-
            runScript
                (Just td)
                (setEnv "OCCAM_HARNESS_BIN" (td </> "missing") env')
                squirrelDriver
                (driverArgs <> ["--config", yamlPath, "--output-dir", td </> "explicit"])
        assertSucceeded "SQUIRREL explicit config" explicitEc explicitErr
        assertContains yamlPath explicitOut

-- ---------------------------------------------------------------------------
-- 2. SQLancer help and argument validation
-- ---------------------------------------------------------------------------

testSqlancerHelpAndValidation :: IO ()
testSqlancerHelpAndValidation = do
    root <- getCurrentDirectory
    env <- cleanEnv
    let sqlancerDriver = root </> "harness" </> "sqlancer_driver.sh"
    (helpEc, helpOut, _) <- runScript Nothing env sqlancerDriver ["--help"]
    assertSucceeded "SQLancer --help" helpEc ""
    assertContains "--dbms" helpOut
    forM_
        [ ("missing --dbms", [])
        , ("unsupported dbms", ["--dbms", "mssql"])
        , ("zero threads", ["--dbms", "sqlite", "--num-threads", "0"])
        ]
        \(label, args) -> do
            (ec, _, _) <- runScript Nothing env sqlancerDriver args
            assertExitCode ("SQLancer " <> label) 2 ec

-- ---------------------------------------------------------------------------
-- 3. SQLancer PostgreSQL defaults and ordering
-- ---------------------------------------------------------------------------

testSqlancerPostgresDefaults :: IO ()
testSqlancerPostgresDefaults = do
    root <- getCurrentDirectory
    let sqlancerDriver = root </> "harness" </> "sqlancer_driver.sh"
    withTempDir "occam-sqlancer-postgres" \td -> do
        let jar = td </> "sqlancer.jar"
            outDir = td </> "out"
        writeFile jar "jar"
        env <-
            setEnv "MYSQL_HOST" "wrong-mysql-host"
                . setEnv "PGHOST" "/var/run/postgresql"
                <$> cleanEnv
        (ec, out, err) <-
            runScript
                Nothing
                env
                sqlancerDriver
                [ "--dbms"
                , "postgres"
                , "--sqlancer-jar"
                , jar
                , "--out-dir"
                , outDir
                , "--num-threads"
                , "2"
                , "--oracle"
                , "QUERY_PARTITIONING"
                , "--dry-run"
                , "--"
                , "--test-collations=false"
                ]
        assertSucceeded "SQLancer PostgreSQL dry run" ec err
        assertContains "DBMS=postgres" out
        -- Unix socket paths normalize to TCP 127.0.0.1 and never borrow MYSQL_HOST.
        assertContains "--host 127.0.0.1" out
        assertNotContains "wrong-mysql-host" out
        assertContains "--port 5432" out
        assertContains "--username postgres" out
        cmdLine <-
            maybe
                (assertFailure ("missing CMD= line in:\n" <> out))
                pure
                (find ("CMD=" `isPrefixOf`) (lines out))
        -- MainOptions must precede the DBMS subcommand; oracle/extra args follow it.
        idxHost <- indexOf "--host" cmdLine
        idxThreads <- indexOf "--num-threads" cmdLine
        idxSubcommand <- indexOf " postgres " cmdLine
        idxOracle <- indexOf "--oracle" cmdLine
        idxExtra <- indexOf "--test-collations" cmdLine
        assertBool "host before subcommand" (idxHost < idxSubcommand)
        assertBool "threads before subcommand" (idxThreads < idxSubcommand)
        assertBool "subcommand before oracle" (idxSubcommand < idxOracle)
        assertBool "oracle before extra args" (idxOracle < idxExtra)

-- ---------------------------------------------------------------------------
-- 4. SQLancer ClickHouse and SQLite
-- ---------------------------------------------------------------------------

testSqlancerClickhouseAndSqlite :: IO ()
testSqlancerClickhouseAndSqlite = do
    root <- getCurrentDirectory
    let sqlancerDriver = root </> "harness" </> "sqlancer_driver.sh"
    withTempDir "occam-sqlancer-engines" \td -> do
        let jar = td </> "sqlancer.jar"
        writeFile jar "jar"
        env <- cleanEnv
        (chEc, chOut, chErr) <-
            runScript
                Nothing
                env
                sqlancerDriver
                [ "--dbms"
                , "clickhouse"
                , "--sqlancer-jar"
                , jar
                , "--out-dir"
                , td </> "ch"
                , "--dry-run"
                ]
        assertSucceeded "SQLancer ClickHouse dry run" chEc chErr
        assertContains "--port 8123" chOut
        assertContains "--username default" chOut
        (sqEc, sqOut, sqErr) <-
            runScript
                Nothing
                env
                sqlancerDriver
                [ "--dbms"
                , "sqlite"
                , "--sqlancer-jar"
                , jar
                , "--oracle"
                , "NoREC"
                , "--out-dir"
                , td </> "sq"
                , "--dry-run"
                ]
        assertSucceeded "SQLancer SQLite dry run" sqEc sqErr
        assertContains " sqlite3 --oracle NoREC" sqOut
        assertNotContains "--host" sqOut

-- ---------------------------------------------------------------------------
-- 5. SQLancer mock execution
-- ---------------------------------------------------------------------------

testSqlancerMockExecution :: IO ()
testSqlancerMockExecution = do
    root <- getCurrentDirectory
    let sqlancerDriver = root </> "harness" </> "sqlancer_driver.sh"
    withTempDir "occam-sqlancer-mock" \td -> do
        let jar = td </> "sqlancer.jar"
            outDir = td </> "run_out"
            psqlLog = td </> "psql_calls.txt"
            javaCwd = td </> "java_cwd.txt"
            javaArgs = td </> "java_args.txt"
        writeFile jar "jar"
        void $
            writeExec td "psql" $
                unlines
                    [ "#!/bin/sh"
                    , "set -e"
                    , "printf '%s\\n' \"$*\" >> " <> shellSingleQuote psqlLog
                    , "exit 0"
                    ]
        mockJava <-
            writeExec td "java" $
                unlines
                    [ "#!/bin/sh"
                    , "set -e"
                    , "pwd > " <> shellSingleQuote javaCwd
                    , "printf '%s\\n' \"$@\" > " <> shellSingleQuote javaArgs
                    , "exit 0"
                    ]
        env <- cleanEnv
        let parentPath = fromMaybe "" (lookup "PATH" env)
            env' = setEnv "PATH" (td <> ":" <> parentPath) env
        (ec, _, err) <-
            runScript
                Nothing
                env'
                sqlancerDriver
                [ "--dbms"
                , "postgres"
                , "--sqlancer-jar"
                , jar
                , "--java-bin"
                , mockJava
                , "--out-dir"
                , outDir
                , "--num-queries"
                , "50"
                ]
        assertSucceeded "SQLancer mock execution" ec err
        recordedCwd <- canonicalizePath . strip =<< readStrictText javaCwd
        expectedCwd <- canonicalizePath outDir
        assertEqual "java runs inside out-dir" expectedCwd recordedCwd
        psqlText <- readStrictText psqlLog
        assertContains "CREATE DATABASE test;" psqlText

-- ---------------------------------------------------------------------------
-- 6. SQUIRREL validation and multi-DBMS dry run
-- ---------------------------------------------------------------------------

testSquirrelValidationAndDryRun :: IO ()
testSquirrelValidationAndDryRun = do
    root <- getCurrentDirectory
    harnessBin <- requireBinary "OCCAM_HARNESS_BIN" "occam-harness"
    let squirrelDriver = root </> "harness" </> "squirrel_driver.sh"
    withTempDir "occam-squirrel-dry" \td -> do
        let sqHome = td </> "squirrel"
        createDirectoryIfMissing True (sqHome </> "data" </> "fuzz_root")
        writeFile (sqHome </> "mapsize.postgresql") "65536\n"
        env <- setEnv "OCCAM_HARNESS_BIN" harnessBin <$> cleanEnv
        (badEc, _, _) <-
            runScript Nothing env squirrelDriver ["--dbms", "clickhouse"]
        assertExitCode "SQUIRREL unsupported dbms" 2 badEc
        let outSq = td </> "out_sq"
        (sqEc, sqOut, sqErr) <-
            runScript
                Nothing
                env
                squirrelDriver
                [ "--dbms"
                , "sqlite"
                , "--squirrel-home"
                , sqHome
                , "--output-dir"
                , outSq
                , "--timeout-secs"
                , "120"
                , "--dry-run"
                ]
        assertSucceeded "SQUIRREL SQLite dry run" sqEc sqErr
        assertContains "libsqlite_mutator.so" sqOut
        assertContains "-V 120" sqOut
        assertContains "sqlite_ossfuzz @@" sqOut
        let cfgSq = outSq </> "squirrel_config_sqlite.yml"
        cfgExists <- doesFileExist cfgSq
        assertBool "SQLite config written" cfgExists
        assertContains "db: sqlite" =<< readStrictText cfgSq

        -- MariaDB shares libmysql_mutator.so but renders db: mysql.
        let outMd = td </> "out_md"
        (mdEc, mdOut, mdErr) <-
            runScript
                Nothing
                env
                squirrelDriver
                [ "--dbms"
                , "mariadb"
                , "--squirrel-home"
                , sqHome
                , "--output-dir"
                , outMd
                , "--password"
                , "p'w"
                , "--dry-run"
                ]
        assertSucceeded "SQUIRREL MariaDB dry run" mdEc mdErr
        assertContains "libmysql_mutator.so" mdOut
        assertContains "-t 60000 -- " mdOut
        assertContains "db_driver" mdOut
        mdYaml <- readStrictText (outMd </> "squirrel_config_mariadb.yml")
        assertContains "db: mysql" mdYaml
        assertContains "passwd: 'p''w'" mdYaml

        -- PostgreSQL picks up mapsize.postgresql.
        let outPg = td </> "out_pg"
        (pgEc, pgOut, pgErr) <-
            runScript
                Nothing
                env
                squirrelDriver
                [ "--dbms"
                , "postgres"
                , "--squirrel-home"
                , sqHome
                , "--output-dir"
                , outPg
                , "--dry-run"
                ]
        assertSucceeded "SQUIRREL PostgreSQL dry run" pgEc pgErr
        assertContains "DBMS=postgresql" pgOut
        assertContains "AFL_MAP_SIZE=65536" pgOut
        assertContains "libpostgresql_mutator.so" pgOut

-- ---------------------------------------------------------------------------
-- 7. SQUIRREL mock execution exports AFL environment
-- ---------------------------------------------------------------------------

testSquirrelMockExecution :: IO ()
testSquirrelMockExecution = do
    root <- getCurrentDirectory
    harnessBin <- requireBinary "OCCAM_HARNESS_BIN" "occam-harness"
    let squirrelDriver = root </> "harness" </> "squirrel_driver.sh"
    withTempDir "occam-squirrel-mock" \td -> do
        let sqHome = td </> "squirrel"
            inDir = sqHome </> "data" </> "fuzz_root" </> "input"
            envOut = td </> "afl_env.txt"
            mutPath = sqHome </> "build" </> "libsqlite_mutator.so"
            outDir = td </> "out"
        createDirectoryIfMissing True inDir
        createDirectoryIfMissing True (sqHome </> "build")
        createDirectoryIfMissing True (sqHome </> "bin")
        createDirectoryIfMissing True (sqHome </> "AFLplusplus")
        writeFile mutPath "so"
        void $ writeExec (sqHome </> "bin") "sqlite_ossfuzz" "#!/bin/sh\nexit 0\n"
        void $
            writeExec (sqHome </> "AFLplusplus") "afl-fuzz" $
                unlines
                    [ "#!/bin/sh"
                    , "set -e"
                    , "printf '%s\\n' \"ONLY=$AFL_CUSTOM_MUTATOR_ONLY\" \"NOTRIM=$AFL_DISABLE_TRIM\" \"NOUI=$AFL_NO_UI\" \"LIB=$AFL_CUSTOM_MUTATOR_LIBRARY\" \"CFG=$SQUIRREL_CONFIG\" > "
                        <> shellSingleQuote envOut
                    , "exit 0"
                    ]
        env <- setEnv "OCCAM_HARNESS_BIN" harnessBin <$> cleanEnv
        (ec, _, err) <-
            runScript
                Nothing
                env
                squirrelDriver
                [ "--dbms"
                , "sqlite"
                , "--squirrel-home"
                , sqHome
                , "--output-dir"
                , outDir
                ]
        assertSucceeded "SQUIRREL mock execution" ec err
        envText <- readStrictText envOut
        assertContains "ONLY=1" envText
        assertContains "NOTRIM=1" envText
        assertContains "NOUI=1" envText
        assertContains ("LIB=" <> mutPath) envText
        assertContains ("CFG=" <> (outDir </> "squirrel_config_sqlite.yml")) envText

-- ---------------------------------------------------------------------------
-- 8. SQLancer jar filtering
-- ---------------------------------------------------------------------------

testSqlancerJarFiltering :: IO ()
testSqlancerJarFiltering = do
    root <- getCurrentDirectory
    let sqlancerDriver = root </> "harness" </> "sqlancer_driver.sh"
    withTempDir "occam-sqlancer-jars" \td -> do
        let binDir = td </> "bin"
            argvLog = td </> "java_argv.txt"
            cwdLog = td </> "java_cwd.txt"
            targetDir = td </> "target"
            outDir = td </> "out"
        void $
            writeExec binDir "java" $
                unlines
                    [ "#!/bin/sh"
                    , "set -e"
                    , "pwd -P > " <> shellSingleQuote cwdLog
                    , "printf '%s\\n' \"$@\" > " <> shellSingleQuote argvLog
                    , "exit 0"
                    ]
        createDirectoryIfMissing True targetDir
        forM_
            [ "sqlancer-2.0.0-javadoc.jar"
            , "sqlancer-2.0.0-sources.jar"
            , "sqlancer-2.0.0-tests.jar"
            , "sqlancer-2.0.0.jar"
            ]
            \name -> writeFile (targetDir </> name) "stub\n"
        env <- setEnv "SQLANCER_HOME" (td </> "no_sqlancer_home") <$> baseEnv binDir
        (ec, out, err) <-
            runScript
                (Just td)
                env
                sqlancerDriver
                [ "--dbms"
                , "sqlite"
                , "--output-dir"
                , outDir
                , "--timeout-seconds"
                , "5"
                ]
        assertSucceeded ("SQLancer jar filtering failed:\n" <> out) ec err
        recordedCwd <- canonicalizePath . strip =<< readStrictText cwdLog
        expectedCwd <- canonicalizePath outDir
        assertEqual "java runs inside out-dir" expectedCwd recordedCwd
        argLines <-
            filter (not . null) . map (T.unpack . T.strip) . T.lines . T.pack
                <$> readStrictText argvLog
        assertBool "--output-dir is not passed to Java" ("--output-dir" `notElem` argLines)
        assertBool "--timeout-seconds is passed to Java" ("--timeout-seconds" `elem` argLines)
        assertBool "-jar is passed to Java" ("-jar" `elem` argLines)
        jarIdx <- maybe (assertFailure "missing -jar argument") pure (elemIndex "-jar" argLines)
        case drop (jarIdx + 1) argLines of
            (jarPath : _) ->
                assertEqual "shaded jar selected" "sqlancer-2.0.0.jar" (takeFileName jarPath)
            [] -> assertFailure "missing jar path after -jar"
        produced <- listDirectory outDir
        assertBool
            ("missing sqlancer log in " <> show produced)
            (any (\name -> "sqlancer_sqlite_" `isPrefixOf` name && ".log" `isSuffixOf` name) produced)

-- ---------------------------------------------------------------------------
-- 9. SQUIRREL MySQL and MariaDB server command and mapsize
-- ---------------------------------------------------------------------------

testSquirrelMysqlAndMariadb :: IO ()
testSquirrelMysqlAndMariadb = do
    root <- getCurrentDirectory
    harnessBin <- requireBinary "OCCAM_HARNESS_BIN" "occam-harness"
    let squirrelDriver = root </> "harness" </> "squirrel_driver.sh"
        cases =
            [ ("mysql", "targets" </> "mysql" </> "bin" </> "mysqld", "mysqld")
            , ("mariadb", "targets" </> "mariadb" </> "bin" </> "mariadbd", "mariadbd")
            ]
    forM_ cases \(dbms, binRel, serverName) ->
        withTempDir ("occam-squirrel-" <> dbms) \td -> do
            let binDir = td </> "bin"
                sqHome = td </> "squirrel"
                outDir = td </> "out"
                envLog = td </> "afl_env.txt"
                serverPath = sqHome </> binRel
                mutPath = sqHome </> "build" </> "libmysql_mutator.so"
                dataLib = sqHome </> "data" </> "fuzz_root" </> "mysql_init_lib"
                inputDir = sqHome </> "data" </> "fuzz_root" </> "mysql_input"
                mapsizeFile = sqHome </> "mapsize." <> dbms
            void $
                writeExec (sqHome </> "AFLplusplus") "afl-fuzz" $
                    unlines
                        [ "#!/bin/sh"
                        , "set -e"
                        , "printf 'MAP=%s\\nARGS=%s\\n' \"${AFL_MAP_SIZE-UNSET}\" \"$*\" > "
                            <> shellSingleQuote envLog
                        , "exit 0"
                        ]
            void $ writeExec (takeDirectory serverPath) (takeFileName serverPath) "#!/bin/sh\nexit 0\n"
            void $ writeExec (sqHome </> "build") "db_driver" "#!/bin/sh\nexit 0\n"
            void $ writeExec (takeDirectory mutPath) (takeFileName mutPath) "stub"
            createDirectoryIfMissing True dataLib
            writeFile (dataLib </> "seed.sql") "SELECT 1;\n"
            createDirectoryIfMissing True inputDir
            writeFile (inputDir </> "seed.sql") "SELECT 1;\n"
            writeFile mapsizeFile ""
            env <-
                setEnv "OCCAM_HARNESS_BIN" harnessBin
                    . setEnv "SQUIRREL_INIT_LIB" dataLib
                    . setEnv "SQUIRREL_MUTATOR_LIB" mutPath
                    <$> baseEnv binDir
            (ec, out, err) <-
                runScript
                    Nothing
                    env
                    squirrelDriver
                    [ "--dbms"
                    , dbms
                    , "--squirrel-home"
                    , sqHome
                    , "--output-dir"
                    , outDir
                    , "--port"
                    , "13306"
                    ]
            assertSucceeded ("SQUIRREL " <> dbms <> " run failed:\n" <> out) ec err
            aflText <- readStrictText envLog
            assertContains "MAP=UNSET\n" aflText
            let cfgPath = outDir </> "squirrel_config_" <> dbms <> ".yml"
            cfgText <- readStrictText cfgPath
            assertContains serverPath cfgText
            assertContains serverName cfgText
            realOutDir <- canonicalizePath outDir
            assertContains (realOutDir </> "server" </> "err_log.err") cfgText
            assertContains "--port=13306" cfgText
            assertContains "port: 13306" cfgText
            assertContains "while true; do" cfgText
            writeFile mapsizeFile "262144\n"
            (ec2, out2, err2) <-
                runScript
                    Nothing
                    env
                    squirrelDriver
                    [ "--dbms"
                    , dbms
                    , "--squirrel-home"
                    , sqHome
                    , "--output-dir"
                    , outDir
                    ]
            assertSucceeded ("SQUIRREL " <> dbms <> " mapsize run failed:\n" <> out2) ec2 err2
            aflText2 <- readStrictText envLog
            assertContains "MAP=262144\n" aflText2

strip :: String -> String
strip = dropWhile isSpace . reverse . dropWhile isSpace . reverse
