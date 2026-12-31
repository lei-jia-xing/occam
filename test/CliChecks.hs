{-# LANGUAGE OverloadedRecordDot #-}

module CliChecks (tests) where

import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (filterM, forM_, unless, when, (>=>))
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isSpace)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf, subsequences)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core (
    BarrierReason (UnsupportedTriggerBodyBarrier),
    Ident (..),
    OracleOutcome (OracleAccepted, OracleRejected),
    ScopedBarrier (barrierReason),
    StatementId (..),
 )
import Occam.Dependency (
    DependencyGraph (graphEdges, graphStmts),
    DependencyWitness (..),
    analyzeStatements,
    analyzeStatementsWithBarriers,
    analyzeStatementsWithWitnesses,
    buildRelaxedGraph,
    buildRelaxedGraphWithTargets,
    captureRelaxedWitnesses,
 )
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationStatus (..),
    MinimalityClaim (..),
    StatementDeletionBounds (..),
 )
import Occam.Facts (StatementUnit (unitStatement))
import Occam.Oracle.Sqlite (generateSqliteContractTimeout, sqliteContractOracleTimeout)
import Occam.Parser (ParsedSQL (..), SQLDialect (..), defaultParseOptions, dialectName, parseSQL)
import Occam.Slicer (backwardSlice)
import Occam.Trace
import OracleChecks qualified
import System.Directory (
    createDirectory,
    createDirectoryIfMissing,
    createFileLink,
    doesFileExist,
    findExecutable,
    getTemporaryDirectory,
    removeDirectoryRecursive,
    removeFile,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (hClose, openTempFile)
import System.Process (
    CreateProcess (..),
    StdStream (..),
    proc,
    readCreateProcessWithExitCode,
    readProcess,
    readProcessWithExitCode,
    shell,
    terminateProcess,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import TraceChecks (checkTrace)

getOccamBinary :: IO FilePath
getOccamBinary = resolveBinary "OCCAM_BIN" "occam"

-- | Env override, then PATH, then `cabal list-bin`; "cabal" means `cabal run`.
resolveBinary :: String -> String -> IO FilePath
resolveBinary envVar name = do
    mEnv <- lookupEnv envVar
    case mEnv of
        Just p -> do
            exists <- doesFileExist p
            if exists then pure p else fromPath
        Nothing -> fromPath
    where
        fromPath = do
            mPath <- findExecutable name
            maybe fromListBin pure mPath
        fromListBin = do
            mPath <- tryListBin name
            maybe (pure "cabal") pure mPath

tryListBin :: String -> IO (Maybe FilePath)
tryListBin name = do
    result <- try (readProcess "cabal" ["list-bin", name] "") :: IO (Either SomeException String)
    case result of
        Left _ -> pure Nothing
        Right out -> do
            let path = stripEnd out
            exists <- doesFileExist path
            pure (if exists then Just path else Nothing)

runOccamCLI :: [String] -> IO (ExitCode, String, String)
runOccamCLI cliArgs = runOccamCLIWithStdin cliArgs ""

runNativeExact :: String -> FilePath -> FilePath -> IO (ExitCode, String, String)
runNativeExact dialect input output =
    runOccamCLI
        [ input
        , "-d"
        , dialect
        , "--result-oracle"
        , "--strategy"
        , "exact"
        , "--out"
        , output
        , "--log-level"
        , "info"
        , "--log-format"
        , "json"
        ]

runOccamCLIWithStdin :: [String] -> String -> IO (ExitCode, String, String)
runOccamCLIWithStdin cliArgs stdinData = do
    bin <- getOccamBinary
    if bin == "cabal"
        then readProcessWithExitCode "cabal" (["run", "-v0", "occam", "--"] ++ cliArgs) stdinData
        else readProcessWithExitCode bin cliArgs stdinData

assertContains :: String -> String -> String -> IO ()
assertContains label needle actual = assertBool (label ++ ": " ++ actual) (needle `isInfixOf` actual)

withCLIInput :: BS.ByteString -> (FilePath -> FilePath -> IO a) -> IO a
withCLIInput sql action =
    bracket create cleanup $ \input -> do
        BS.writeFile input sql
        action input (input ++ ".min.sql")
    where
        create = do
            directory <- getTemporaryDirectory
            (path, handle) <- openTempFile directory "occam-cli-"
            hClose handle
            pure path
        cleanup path = do
            removeFile path
            exists <- doesFileExist (path ++ ".min.sql")
            when exists (removeFile (path ++ ".min.sql"))

stripEnd :: String -> String
stripEnd = reverse . dropWhile isSpace . reverse

-- | Minimal probe into the CLI's stats.json (whose Stats type lives in app/).
data CliStats = CliStats
    { cliStatus :: !EvaluationStatus
    , cliBudget :: !EvaluationConfig
    , cliMetrics :: !EvaluationMetrics
    , cliStrategy :: !T.Text
    , cliAttempts :: !Int
    }

instance FromJSON CliStats where
    parseJSON = withObject "CliStats" $ \stats -> do
        settings <- stats .: "reduction_settings"
        strategy <- withObject "reduction_settings" (.: "strategy") settings
        CliStats
            <$> stats .: "status"
            <*> stats .: "evaluation_budget"
            <*> stats .: "evaluation_metrics"
            <*> pure strategy
            <*> stats .: "oracle_attempts"

dependencyJoinSQL :: BS.ByteString
dependencyJoinSQL =
    BSC.unlines
        [ "CREATE TABLE a(k INT,p TEXT);"
        , "INSERT INTO a VALUES(1,'a');"
        , "CREATE TABLE b(k INT,q TEXT);"
        , "INSERT INTO b VALUES(2,'b');"
        , "UPDATE b SET k=1;"
        , "CREATE TABLE noise(n INT);"
        , "SELECT a.p,b.q FROM a JOIN b USING(k);"
        ]

dependencyTriggerSQL :: BS.ByteString
dependencyTriggerSQL =
    BSC.unlines
        [ "CREATE TABLE t(x INT);"
        , "INSERT INTO t VALUES(1);"
        , "CREATE TABLE log(v INT);"
        , "CREATE TABLE noise(n INT);"
        , "CREATE TRIGGER tr AFTER UPDATE ON t BEGIN INSERT INTO log VALUES(NEW.x); UPDATE OR IGNORE log SET v=v; END;"
        , "UPDATE t SET x=2;"
        , "SELECT v FROM log;"
        ]

explainSliceTests :: TestTree
explainSliceTests =
    testGroup
        "CLI explain-slice"
        [ testCase "a USING key has a direct dependency witness; an unrelated table does not"
            $ withCLIInput
                dependencyJoinSQL
            $ \input _ -> do
                out <- success [input, "-d", "sqlite", "--explain-slice", "7:5"] ""
                assertContains "retained and direct path" "Statement #5 is retained" out
                assertContains "selected root" "#7 [163,200) SELECT a.p,b.q FROM a JOIN b USING(k)" out
                assertContains "unprojected key writer" "-> #5 [118,134) UPDATE b SET k=1" out
                outside <- success [input, "-d", "sqlite", "--explain-slice", "7:6"] ""
                assertContains "no path is not a deletion verdict" "outside the static backward slice" outside
                assertContains "read-only" "No oracle was run" outside
        , testCase "requested typed witnesses do not change the graph" $ do
            let sql = "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES(1,2); SELECT a FROM t;"
                root = StatementId 3
                target = StatementId 2
                requests = Map.singleton root (Set.fromList [target, StatementId 99])
            parsedResult <- parseSQL (defaultParseOptions SQLite) sql
            parsed <- either (assertFailure . show) pure parsedResult
            let session = parsedInitialSession parsed
                units = parsedUnits parsed
                (graph, witnesses) = analyzeStatementsWithWitnesses session units requests
            assertEqual "capturing reasons does not change the graph" (analyzeStatements session units) graph
            assertEqual
                "capture is limited to requested existing edges"
                [target]
                (Map.keys (Map.findWithDefault Map.empty root witnesses))
            case Map.lookup root witnesses >>= Map.lookup target of
                Just [RelationReadWitness _ _ columns] -> assertBool "requested column in typed read" (Ident "a" `elem` columns)
                other -> assertFailure ("expected modeled relation read, got " ++ show other)
            out <- success ["-d", "sqlite", "--explain-slice", "3:2", "-"] (BSC.unpack sql)
            assertContains "read witness shown" "#3 -> #2: modeled relation read:" out
            assertContains "requested column shown" "requested columns: a" out
            name <-
                success
                    ["-d", "sqlite", "--explain-slice", "4:3", "-"]
                    "CREATE TABLE t(a INT); CREATE TEMP TABLE t(a INT); DROP TABLE temp.t; SELECT a FROM t;"
            assertContains "name binding witness shown" "#4 -> #3: modeled name binding history" name
            tx <- success ["-d", "postgresql", "--explain-slice", "3:1", "-"] "BEGIN; SELECT 1; COMMIT;"
            assertContains "transaction witness shown" "#3 -> #1: transaction context" tx
        , testCase "schema and attachment witnesses preserve strict graph; other edges remain unattributed" $ do
            forM_
                [ (PostgreSQL, "BEGIN; SELECT 1; COMMIT;", StatementId 3, [TransactionWitness])
                , (PostgreSQL, "SELECT 1; SELECT INTERVAL '1' DAY TO 7;", StatementId 2, [BarrierHistoryWitness])
                , (PostgreSQL, "CREATE SCHEMA s; CREATE TABLE s.t(a INT);", StatementId 2, [SchemaBindingWitness])
                ,
                    ( SQLite
                    , "ATTACH DATABASE ':memory:' AS aux; CREATE TABLE aux.t(a INT);"
                    , StatementId 2
                    , [AttachmentHistoryWitness]
                    )
                ,
                    ( DuckDB
                    , "ATTACH ':memory:' AS aux; CREATE TABLE aux.t(a INT);"
                    , StatementId 2
                    , [AttachmentHistoryWitness]
                    )
                , (PostgreSQL, "CREATE TABLE t(a INT); CREATE INDEX idx ON t(a);", StatementId 2, [])
                ]
                $ \(dialect, sql, root, expected) -> do
                    let target = StatementId 1
                    parsedResult <- parseSQL (defaultParseOptions dialect) sql
                    parsed <- either (assertFailure . show) pure parsedResult
                    let session = parsedInitialSession parsed
                        units = parsedUnits parsed
                        (graph, witnesses) = analyzeStatementsWithWitnesses session units (Map.singleton root (Set.singleton target))
                        observed = fromMaybe [] (Map.lookup root witnesses >>= Map.lookup target)
                    assertEqual "capture preserves graph" (analyzeStatements session units) graph
                    assertBool
                        "requested edge exists"
                        (Set.member target (Map.findWithDefault Set.empty root (graphEdges graph)))
                    if null expected
                        then assertEqual "unattributed edge" [] observed
                        else assertBool ("expected contributions in " ++ show observed) (all (`elem` observed) expected)
            out <-
                success
                    ["-d", "postgresql", "--explain-slice", "2:1", "-"]
                    "CREATE SCHEMA s; CREATE TABLE s.t(a INT);"
            assertContains
                "schema evidence shown"
                "#2 -> #1: modeled schema binding history"
                out
            unavailable <-
                success
                    ["-d", "postgresql", "--explain-slice", "2:1", "-"]
                    "CREATE TABLE t(a INT); CREATE INDEX idx ON t(a);"
            assertContains "unattributed edge survives" "#2 -> #1: unattributed static dependency" unavailable
        , testCase "one edge can have distinct read and conservative barrier contributions" $ do
            let sql =
                    "CREATE FUNCTION touch() RETURNS INT LANGUAGE sql AS $$ SELECT 1 $$;"
                        <> "CREATE TABLE t(a INT); INSERT INTO t VALUES(1); SELECT a,touch() FROM t;"
                root = StatementId 4
                target = StatementId 3
            parsedResult <- parseSQL (defaultParseOptions PostgreSQL) sql
            parsed <- either (assertFailure . show) pure parsedResult
            let session = parsedInitialSession parsed
                units = parsedUnits parsed
                (graph, witnesses) = analyzeStatementsWithWitnesses session units (Map.singleton root (Set.singleton target))
                observed = fromMaybe [] (Map.lookup root witnesses >>= Map.lookup target)
            assertEqual "capture preserves graph" (analyzeStatements session units) graph
            case observed of
                [RelationReadWitness _ _ columns, BarrierHistoryWitness] ->
                    assertBool "requested column retained" (Ident "a" `elem` columns)
                other -> assertFailure ("expected distinct read + barrier contributions, got " ++ show other)
            out <- success ["-d", "postgresql", "--explain-slice", "4:3", "-"] (BSC.unpack sql)
            assertContains "read reason" "modeled relation read:" out
            assertContains "barrier reason on same edge" "; conservative barrier or session history" out
            impact <- success ["-d", "postgresql", "--impact", "json", "-"] (BSC.unpack sql)
            let decodeReasons = withObject "impact" $ \o -> do
                    deps <- o .: "possible_dependencies"
                    mapM
                        ( withObject "edge" $ \d -> do
                            loc <- d .: "location"
                            statement <- withObject "location" (.: "statement") loc
                            reasons <- d .: "observed_reasons"
                            kinds <- mapM (withObject "reason" (.: "kind")) reasons
                            pure (statement, kinds)
                        )
                        deps
            decoded <-
                either assertFailure pure (eitherDecodeStrict' (BSC.pack impact) >>= parseEither decodeReasons)
            assertEqual
                "machine-readable multiple reasons"
                (Just ["relation_read", "conservative_barrier"])
                (lookup (4 :: Int) (decoded :: [(Int, [String])]))
            noObservation <-
                success
                    ["-d", "postgresql", "--impact", "json", "-"]
                    "CREATE TABLE t(a INT); CREATE INDEX idx ON t(a);"
            emptyDecoded <-
                either
                    assertFailure
                    pure
                    (eitherDecodeStrict' (BSC.pack noObservation) >>= parseEither decodeReasons)
            assertEqual
                "unattributed edge uses an empty array"
                (Just ([] :: [String]))
                (lookup (2 :: Int) emptyDecoded)
        , testCase "a transitive witness follows actual earlier writes" $ do
            let sql =
                    unlines
                        [ "CREATE TABLE t(x INT,y INT);"
                        , "INSERT INTO t VALUES(1,1);"
                        , "UPDATE t SET x=2 WHERE y=1;"
                        , "UPDATE t SET x=3 WHERE y=1;"
                        , "SELECT x FROM t;"
                        ]
                args = ["--explain-slice", "5:3", "-d", "sqlite", "-"]
            out <- success args sql
            assertEqual "witness is deterministic" out =<< success args sql
            assertContains
                "both edges, not a direct link to the overwritten frontier"
                "  -> #4 [84,110) UPDATE t SET x=3 WHERE y=1\n  -> #3 [56,82) UPDATE t SET x=2 WHERE y=1"
                out
            assertContains "write contribution shown" "#4 -> #3: modeled relation write:" out
            assertContains "written column shown" "written columns: x" out
        , testCase "dynamic trigger barrier is displayed without claiming an edge reason" $ do
            let sql = dependencyTriggerSQL
            parsedResult <- parseSQL (defaultParseOptions SQLite) sql
            parsed <- either (assertFailure . show) pure parsedResult
            let session = parsedInitialSession parsed
                units = parsedUnits parsed
                (detailed, barriers) = analyzeStatementsWithBarriers session units
            assertEqual
                "capturing barriers does not change any graph field"
                (analyzeStatements session units)
                detailed
            assertEqual
                "the effective barrier belongs to the firing UPDATE, not CREATE TRIGGER"
                (Map.singleton (StatementId 6) [UnsupportedTriggerBodyBarrier])
                (Map.map (map barrierReason) barriers)
            out <- success ["-d", "sqlite", "--explain-slice", "7:4", "-"] (BSC.unpack sql)
            assertContains "path must contain the firing statement" "-> #6 [208,224) UPDATE t SET x=2" out
            assertContains
                "observation is separate from edge provenance"
                "(not edge attributions):\n  #6: UnsupportedTriggerBodyBarrier (global)"
                out
        , testCase "root identity and conservative parse barriers keep stable UTF-8 byte offsets" $ do
            root <- success ["-d", "sqlite", "--explain-slice", "1:1", "-"] "SELECT 1;"
            assertContains
                "root is not described as a dependency on itself"
                "Statement #1 is the selected root"
                root
            assertBool "no synthetic self edge" (not ("  -> " `isInfixOf` root))
            out <-
                success
                    ["-d", "postgresql", "--explain-slice", "3:1", "-"]
                    "SELECT '前'; SELECT INTERVAL '1' DAY TO 7; SELECT 3;"
            assertContains "byte spans, not Unicode character offsets" "-> #1 [0,12) SELECT '前'" out
            assertContains "parse failures are conservatively modeled" "#2: SyntaxErrorBarrier (global)" out
            assertContains
                "actual conservative witness is distinct from observed labels"
                "conservative barrier or session history"
                out
        , testCase "invalid, missing and oversized IDs are usage errors" $ do
            forM_ ["2", "2:0", "-1:2", "1:2:3", "9999999999999999999999:1"] \pair ->
                usage
                    ["-d", "sqlite", "--explain-slice", pair, "-"]
                    "SELECT 1;"
                    "two positive one-based statement IDs"
            usage ["-d", "sqlite", "--explain-slice", "2:1", "-"] "SELECT 1;" "root #2 does not exist"
            usage ["-d", "sqlite", "--explain-slice", "1:2", "-"] "SELECT 1;" "statement #2 does not exist"
            usage
                ["-d", "sqlite", "--explain-slice", "1:1", "-"]
                "-- comment only"
                "input contains no SQL statements"
        , testCase "the diagnostic rejects execution options even when config supplies them" $
            withCLIInput "SELECT 1;" $ \input output -> do
                let args = [input, "-d", "sqlite", "--explain-slice", "1:1"]
                forM_
                    [ ("--oracle", ["false"])
                    , ("--result-oracle", [])
                    , ("--stats", [output])
                    , ("--in-place", [])
                    , ("--dump-facts", [])
                    ]
                    \(flag, extra) ->
                        usage (args ++ [flag] ++ extra) "" ("--explain-slice cannot be combined with " ++ flag)
                withCLIInput "{\"oracle\":\"false\"}" $ \config _ ->
                    usage (args ++ ["--config", config]) "" "--explain-slice cannot be combined"
                assertEqual "no output file was created" False =<< doesFileExist output
                assertEqual "input is unchanged" "SELECT 1;" =<< BS.readFile input
        ]
    where
        success args sql = do
            (code, out, err) <- runOccamCLIWithStdin args sql
            assertEqual ("read-only diagnostic failed: " ++ err) ExitSuccess code
            assertEqual "diagnostic stderr is empty" "" err
            pure out
        usage args sql part = do
            (code, out, err) <- runOccamCLIWithStdin args sql
            assertEqual err (ExitFailure 2) code
            assertEqual "usage errors do not emit report fragments" "" out
            assertContains "usage diagnostic" part err

dumpDependenciesTests :: TestTree
dumpDependenciesTests =
    testGroup
        "CLI dump-deps"
        [ testCase "full graph and rooted subgraph emit the original nodes and edges in stable order" $
            withCLIInput dependencyJoinSQL $ \input _ -> do
                let args = [input, "-d", "sqlite", "--dump-deps", "reduced"]
                    fullArgs = [input, "-d", "sqlite", "--dump-deps=full"]
                parsedResult <- parseSQL (defaultParseOptions SQLite) dependencyJoinSQL
                parsed <- either (assertFailure . show) pure parsedResult
                let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                    allNodes = graphStmts graph
                    sliced = backwardSlice (StatementId 7) graph
                    expectedEdges visible =
                        [ "  " <> nodeId source <> " -> " <> nodeId target <> ";"
                        | (source, deps) <- Map.toAscList (graphEdges graph)
                        , Set.member source visible
                        , target <- Set.toAscList (Set.intersection visible deps)
                        ]
                whole <- success args ""
                wholeFull <- success fullArgs ""
                spaced <- success ["--dump-deps", "full", "-d", "sqlite", input] ""
                assertEqual "documented space-separated mode before the input" wholeFull spaced
                restricted <- success (args ++ ["--root", "7"]) ""
                restrictedFull <- success (fullArgs ++ ["--root", "7"]) ""
                assertEqual "repeatable bytes" whole =<< success args ""
                assertEqual
                    "every node including the isolated table"
                    (map nodeId (Set.toAscList allNodes))
                    (nodes whole)
                assertEqual "exact graph adjacency in full mode" (expectedEdges allNodes) (edges wholeFull)
                assertEqual
                    "reduced mode preserves reachability of the full graph"
                    (reachablePairs (expectedEdges allNodes))
                    (reachablePairs (edges whole))
                assertEqual
                    "actual backward-slice IDs"
                    [1, 2, 3, 4, 5, 7]
                    (map unStatementId (Set.toAscList sliced))
                assertEqual
                    "root restricts nodes, no renumbering"
                    (map nodeId (Set.toAscList sliced))
                    (nodes restricted)
                assertEqual
                    "induced slice keeps every original edge internal to the slice in full mode"
                    (expectedEdges sliced)
                    (edges restrictedFull)
                assertEqual
                    "restricted reduced mode preserves slice reachability"
                    (reachablePairs (expectedEdges sliced))
                    (reachablePairs (edges restricted))
                assertContains "real USING key dependency" "s7 -> s5;" restricted
                assertContains "root is marked without changing edges" "peripheries=2" restricted
                assertContains "byte range and preview" "#5 [118,134)\\nUPDATE b SET k=1" restricted
        , testCase "static impact and explanations agree with full and reduced DOT across dialects" $ do
            forM_ ["sqlite", "postgresql", "duckdb", "mysql", "mariadb", "clickhouse"] $ \dialect -> do
                let storage = if dialect == "clickhouse" then " ENGINE=Memory" else ""
                    ty = if dialect == "clickhouse" then "Int32" else "INT"
                    sql =
                        unlines
                            [ "CREATE TABLE a(x " <> ty <> ")" <> storage <> ";"
                            , "CREATE TABLE b(x " <> ty <> ")" <> storage <> ";"
                            , "INSERT INTO a VALUES(1);"
                            , "CREATE VIEW v AS SELECT x FROM a;"
                            , "SELECT x FROM v;"
                            , "SELECT x FROM b;"
                            , "SELECT 1;"
                            ]
                    run flags = do
                        (code, output, err) <- runOccamCLIWithStdin (["-d", dialect] ++ flags ++ ["-"]) sql
                        assertEqual (dialect <> ": " <> err) ExitSuccess code
                        assertEqual (dialect <> " stderr") "" err
                        pure output
                    readLocation = withObject "location" (.: "statement")
                    fieldLocation field o = o .: field >>= readLocation
                    decodeImpact =
                        withObject "impact" $ \o -> do
                            changes <- o .: "changes" >>= mapM (withObject "change" (fieldLocation "location"))
                            dependencies <-
                                o .: "possible_dependencies"
                                    >>= mapM
                                        ( withObject "dependency" $ \d ->
                                            (,,) <$> fieldLocation "location" d <*> fieldLocation "change" d <*> fieldLocation "via" d
                                        )
                            pure (changes, dependencies)
                full <- run ["--dump-deps", "full"]
                reduced <- run ["--dump-deps", "reduced"]
                let direct = Set.fromList (edgePairs (edges full))
                    reach = reachablePairs (edges full)
                assertEqual dialect (nodes full) (nodes reduced)
                assertEqual dialect reach (reachablePairs (edges reduced))
                impact <- run ["--impact", "json"]
                (changes, dependencies) <-
                    either assertFailure pure (eitherDecodeStrict' (BSC.pack impact) >>= parseEither decodeImpact)
                assertEqual dialect [1, 2, 4] changes
                let expectedAffected = Set.fromList [src | (src, dst) <- Set.toList reach, dst `elem` changes]
                assertEqual dialect expectedAffected (Set.fromList [src | (src, _, _) <- dependencies])
                forM_ dependencies $ \(src, root, via) -> do
                    assertBool (dialect <> " witness is a direct dependency") (Set.member (src, via) direct)
                    assertBool
                        (dialect <> " change is reachable through the witness")
                        (via == root || Set.member (via, root) reach)
                    explanation <- run ["--explain-slice", show src <> ":" <> show root]
                    assertContains dialect ("Statement #" <> show root <> " is retained") explanation
                    let pathEdges =
                            [ (read (drop 1 from), read (init (drop 1 to)))
                            | row <- lines explanation
                            , from@('#' : _) : "->" : to@('#' : _) : _ <- [words row]
                            ]
                    case pathEdges of
                        [] -> assertFailure (dialect <> " missing path edges")
                        (first, _) : _ -> do
                            assertEqual dialect src first
                            assertEqual dialect root (snd (last pathEdges))
                            assertBool dialect (all (`Set.member` direct) pathEdges)
                            assertEqual dialect (map snd (init pathEdges)) (map fst (drop 1 pathEdges))
                explanation <- run ["--explain-slice", "7:1"]
                assertContains dialect "outside the static backward slice" explanation
        , testCase "effective barrier labels the firing statement and never the edges" $ do
            dot <-
                success
                    ["-d", "sqlite", "--dump-deps", "reduced", "--root", "7", "-"]
                    (BSC.unpack dependencyTriggerSQL)
            assertEqual
                "the global barrier keeps the preceding isolated table"
                (map (nodeId . StatementId) [1 .. 7])
                (nodes dot)
            case filter ("Barrier:" `isInfixOf`) (lines dot) of
                [node] -> do
                    assertBool "the real firing UPDATE carries the barrier" ("  s6 [label=" `isPrefixOf` node)
                    assertContains "observed reason and scope" "Barrier: UnsupportedTriggerBodyBarrier (global)" node
                other -> assertFailure (show other)
            assertContains "actual edge through the firing UPDATE" "s7 -> s6;" dot
        , testCase "reduced edges are the transitive reduction with wrapped previews" $ do
            reduced <-
                success
                    ["-d", "sqlite", "--dump-deps", "reduced", "--root", "7", "-"]
                    (BSC.unpack dependencyTriggerSQL)
            assertBool
                "transitive edge s6 -> s1 is omitted in reduced mode"
                ("  s6 -> s1;" `notElem` lines reduced)
            assertBool
                "transitive edge s7 -> s3 is omitted in reduced mode"
                ("  s7 -> s3;" `notElem` lines reduced)
            assertContains "direct edge s7 -> s6 is kept" "s7 -> s6;" reduced
            assertContains "length-two witness s6 -> s5 is kept" "s6 -> s5;" reduced
            assertContains "length-two witness s5 -> s2 is kept" "s5 -> s2;" reduced
            assertContains
                "long previews wrap onto short lines"
                "CREATE TRIGGER tr AFTER UPDATE ON t\\nBEGIN INSERT INTO log VALUES(NEW.x);\\nUPDATE OR IGNORE log SE…"
                reduced
            full <-
                success
                    ["-d", "sqlite", "--dump-deps=full", "--root", "7", "-"]
                    (BSC.unpack dependencyTriggerSQL)
            assertContains "full mode restores the transitive edge" "s6 -> s1;" full
            assertContains "full mode restores s7 -> s3" "s7 -> s3;" full
        , testCase "quoted labels preserve Unicode and protect both DOT and escString syntax" $ do
            let sql =
                    "SELECT '\" ]; pwn [URL=\"https://e.invalid/\"]; <b>前</b> \\N \\G \\L \\E \\T \\H \\l \\n \\r "
                        ++ ['\x1b', '\x202e']
                        ++ "';\nSELECT 2;"
            dot <- success ["-d", "sqlite", "--dump-deps", "reduced", "-"] sql
            assertEqual "input cannot supply a node or edge" ["s1", "s2"] (nodes dot)
            assertEqual "both statements are independent" [] (edges dot)
            assertContains "escaped attribute-looking text before the wrap" "\\\" ]; pwn" dot
            assertContains
                "escaped attribute-looking text after the wrap"
                "[URL=\\\"https://e.invalid/\\\"]"
                dot
            assertContains "literal markup and UTF-8 inside a quoted label" "<b>前</b>" dot
            forM_ ("NGLETHlnr" :: String) \letter ->
                assertContains "literal Graphviz control spelling" ("\\\\" ++ [letter]) dot
            assertBool "format and control characters never reach DOT" (all (`notElem` dot) ['\x1b', '\x202e'])
            assertContains "sanitized controls" "��" dot
        , testCase "stdin supports empty graphs, isolated roots and parse error barrier nodes" $ do
            empty <- success ["-d", "sqlite", "--dump-deps", "reduced", "-"] "-- comment only"
            assertEqual "valid empty DOT graph" [] (nodes empty)
            root <- success ["-d", "sqlite", "--dump-deps", "reduced", "--root", "2", "-"] "SELECT 1; SELECT 2;"
            assertEqual "isolated chosen root" ["s2"] (nodes root)
            assertEqual "no synthetic self-edge" [] (edges root)
            bad <-
                success
                    ["-d", "postgresql", "--dump-deps", "reduced", "-"]
                    "SELECT '前'; SELECT INTERVAL '1' DAY TO 7;"
            assertContains "real conservative parse error barrier" "Barrier: SyntaxErrorBarrier (global)" bad
            assertContains "UTF-8 byte range independent of character count" "#1 [0,12)" bad
        , testCase "root validation and mutually exclusive modes fail before writing any output" $ do
            let args = ["-d", "sqlite", "--dump-deps", "reduced", "-"]
            usage ["-", "-d", "sqlite", "--dump-deps"] "SELECT 1;" "--dump-deps"
            forM_ ["0", "-1", "a", "9999999999999999999999"] \raw ->
                usage (args ++ ["--root", raw]) "SELECT 1;" "--root expects a positive one-based statement ID"
            usage (args ++ ["--root", "2"]) "SELECT 1;" "root #2 does not exist"
            usage (args ++ ["--root", "1"]) "-- comment" "input contains no SQL statements"
            usage ["-d", "sqlite", "--root", "1", "-"] "SELECT 1;" "--root requires --dump-deps"
            do
                (code, out, err) <- runOccamCLIWithStdin ["-d", "sqlite", "--dump-deps=bogus", "-"] "SELECT 1;"
                assertBool "bogus --dump-deps value fails" (code /= ExitSuccess)
                assertEqual "bogus --dump-deps value writes no graph" "" out
                assertContains "bogus --dump-deps value diagnostic" "--dump-deps expects reduced or full" err
            usage
                (args ++ ["--explain-slice", "1:1"])
                "SELECT 1;"
                "--dump-deps cannot be combined with --explain-slice"
            forM_
                [ ("--oracle", ["false"])
                , ("--reset", ["false"])
                , ("--result-oracle", [])
                , ("--stats", ["-"])
                , ("--in-place", [])
                , ("--dump-facts", [])
                ]
                \(flag, extra) -> usage (args ++ [flag] ++ extra) "SELECT 1;" ("--dump-deps cannot be combined with " ++ flag)
            withCLIInput "{\"oracle\":\"false\"}" $ \config _ ->
                usage (args ++ ["--config", config]) "SELECT 1;" "--dump-deps cannot be combined"
        ]
    where
        nodeId sid = 's' : show (unStatementId sid)
        nodes dot =
            [ sid
            | row <- lines dot
            , sid : attr : _ <- [words row]
            , "[label=" `isPrefixOf` attr
            ]
        edges dot =
            [ row
            | row <- lines dot
            , case words row of
                [_, "->", _] -> True
                _ -> False
            ]
        edgePairs :: [String] -> [(Int, Int)]
        edgePairs rows =
            [ (read (drop 1 src), read (drop 1 (init dst)))
            | row <- rows
            , [src, _, dst] <- [words row]
            ]
        reachablePairs :: [String] -> Set.Set (Int, Int)
        reachablePairs rows = expand (Set.fromList (edgePairs rows))
            where
                expand pairs
                    | pairs == composed = pairs
                    | otherwise = expand composed
                    where
                        composed =
                            pairs
                                <> Set.fromList
                                    [(a, c) | (a, b) <- Set.toList pairs, (b', c) <- Set.toList pairs, b == b']
        success args sql = do
            (code, dot, err) <- runOccamCLIWithStdin args sql
            assertEqual ("DOT export failed: " ++ err) ExitSuccess code
            assertEqual "no log or errors on stderr" "" err
            assertBool
                "stdout starts with DOT, without CLI prologue"
                ("digraph occam_dependencies {" `isPrefixOf` dot)
            case reverse (lines dot) of
                [] -> assertFailure "DOT output is empty"
                dotLine : _ ->
                    assertEqual "stdout ends with DOT, without CLI summary" "}" dotLine
            pure dot
        usage args sql part = do
            (code, out, err) <- runOccamCLIWithStdin args sql
            assertEqual err (ExitFailure 2) code
            assertEqual "invalid options do not write partial graphs" "" out
            assertContains "usage diagnostic" part err

impactTests :: TestTree
impactTests =
    testGroup
        "CLI migration impact"
        [ testCase
            "selected schema attempts retain prior references and locate later dependencies across files"
            $ withCLIInput
                "CREATE TABLE t(a INT,b TEXT); CREATE VIEW v AS SELECT b FROM t; CREATE TABLE noise(n INT);"
            $ \setup _ ->
                withCLIInput "ALTER TABLE t RENAME COLUMN b TO memo;" $ \change _ ->
                    withCLIInput "SELECT memo FROM t;\nSELECT n FROM noise;\nSELECT b FROM t;" $ \queries _ -> do
                        let args = [setup, change, queries, "-d", "postgresql", "--only", change, "--impact"]
                        (code, out, err) <- runOccamCLI (args ++ ["text"])
                        assertEqual err ExitSuccess code
                        assertContains "selected change" "rename column t (b to memo)" out
                        assertContains "prior view visible" "modeled reference before attempt: view public.v" out
                        assertContains "later modeled removed reference" "t.b (rename" out
                        assertContains "related SELECT location" (queries ++ ":1:1 (#1): change ") out
                        assertContains "shared modeled relation-read witness" "modeled relation read:" out
                        assertBool "unrelated query has no impact witness" (not ((queries ++ ":2:1 (#2)") `isInfixOf` out))
                        assertBool "context creation not a selected change" (not ("create table" `isInfixOf` out))
                        (jCode, json, jErr) <- runOccamCLI (args ++ ["json"])
                        assertEqual jErr ExitSuccess jCode
                        assertContains "machine-readable reason kind" "\"kind\":\"relation_read\"" json
                        let decoded =
                                eitherDecodeStrict' (BSC.pack json)
                                    >>= parseEither
                                        ( withObject "impact" $ \o ->
                                            (,,) <$> o .: "changes" <*> o .: "modeled_removed_references" <*> o .: "execution_verified"
                                        )
                        case decoded of
                            Right ([_] :: [Value], [_] :: [Value], False) -> pure ()
                            other -> assertFailure (show other)
        , testCase "migration lint and query-only impact report their limits" $
            withCLIInput "CREATE TABLE t(a INT); CREATE VIEW v AS SELECT a FROM t;" $ \setup _ ->
                withCLIInput "ALTER TABLE t RENAME TO renamed;" $ \change _ ->
                    withCLIInput "SELECT a FROM t; SELECT a FROM v;" $ \queries _ -> do
                        let args = [setup, change, queries, "-d", "postgresql"]
                        (lintCode, lintOut, lintErr) <-
                            runOccamCLI (args ++ ["--lint", "text", "--only", change])
                        assertEqual lintErr ExitSuccess lintCode
                        assertContains
                            "prior reference is not claimed to be broken"
                            "modeled references before attempt: view public.v"
                            lintOut
                        assertContains "later dependencies are possible" "possible later dependents: " lintOut
                        (code, out, err) <- runOccamCLI (args ++ ["--impact", "text", "--only", queries])
                        assertEqual err ExitSuccess code
                        assertContains
                            "no modeled selected change"
                            "No modeled schema-change attempts in the selected input."
                            out
                        assertContains "actionable alternate command" "Use --lint text" out
                        (jCode, json, jErr) <- runOccamCLI (args ++ ["--impact", "json", "--only", queries])
                        assertEqual jErr ExitSuccess jCode
                        assertContains "no selected changes in JSON" "\"changes\":[]" json
                        (strictCode, strictOut, strictErr) <-
                            runOccamCLI (args ++ ["--lint", "text", "--only", queries, "--warnings-as-errors"])
                        assertEqual strictErr (ExitFailure 1) strictCode
                        assertContains "lint checks references to the old name" "Reference to renamed relation t" strictOut
        , testCase "selected changes can also depend on earlier selected changes" $ do
            let sql = "CREATE TABLE t(a INT);\nCREATE VIEW v AS SELECT a FROM t;\nSELECT a FROM v;"
                args = ["-d", "postgresql", "--impact", "text", "-"]
            (code, out, err) <- runOccamCLIWithStdin args sql
            assertEqual err ExitSuccess code
            assertContains "the dependent view is included as a selected change" "create view v" out
            assertContains
                "a selected change can have an earlier selected prerequisite"
                "<stdin>:2:1 (#2): change <stdin>:1:1 (#1); via <stdin>:1:1 (#1)"
                out
            (againCode, againOut, againErr) <- runOccamCLIWithStdin args sql
            assertEqual againErr ExitSuccess againCode
            assertEqual "one witness chain is deterministic" out againOut
        , testCase "the most recent reachable direct change supplies the witness" $ do
            let sql =
                    "CREATE TABLE inventory(id INT,note TEXT);\nALTER TABLE inventory RENAME COLUMN note TO memo;\nSELECT memo FROM inventory;"
            (code, out, err) <- runOccamCLIWithStdin ["-d", "postgresql", "--impact", "text", "-"] sql
            assertEqual err ExitSuccess code
            assertContains
                "reader witnesses the rename, not just the original creation"
                "<stdin>:3:1 (#3): change <stdin>:2:1 (#2); via <stdin>:2:1 (#2); modeled relation read:"
                out
        , testCase "rolled back drop remains an attempt without claiming a later broken reference" $ do
            let sql = "CREATE TABLE t(a INT,b TEXT); BEGIN; ALTER TABLE t DROP COLUMN b; ROLLBACK; SELECT b FROM t;"
            (code, out, err) <- runOccamCLIWithStdin ["-d", "postgresql", "--impact", "text", "-"] sql
            assertEqual err ExitSuccess code
            assertContains "attempt is shown" "alter table t (drop column b)" out
            assertContains "rollback context is shown" "rollback transaction" out
            assertContains
                "no false broken reference"
                "Modeled later references to removed or renamed objects:\n  None recorded."
                out
        , testCase "impact distinguishes implicit commit boundaries from explicit COMMIT" $ do
            let sql = "BEGIN;\nCREATE TABLE t(i INT);\nCREATE TEMPORARY TABLE tmp(i INT);\nCOMMIT;"
                run dialect format = runOccamCLIWithStdin ["-d", dialect, "--impact", format, "-"] sql
                messages = withObject "impact" $ \r ->
                    r .: "transaction_context" >>= mapM (withObject "note" (.: "message"))
            (code, out, err) <- run "mysql" "text"
            assertEqual err ExitSuccess code
            assertContains
                "implicit DDL boundary located"
                "<stdin>:2:1 (#2): implicit commit before and after statement"
                out
            (jCode, json, jErr) <- run "mysql" "json"
            assertEqual jErr ExitSuccess jCode
            assertEqual
                "permanent DDL has one implicit pair; temporary DDL has none; COMMIT stays explicit"
                ( Right ["begin transaction", "implicit commit before and after statement", "commit transaction"] ::
                    Either String [String]
                )
                (eitherDecodeStrict' (BSC.pack json) >>= parseEither messages)
            (pgCode, pgOut, pgErr) <- run "postgresql" "text"
            assertEqual pgErr ExitSuccess pgCode
            assertBool
                "transactional DDL does not introduce an implicit commit"
                (not ("implicit commit" `isInfixOf` pgOut))
        , testCase "recreated generations do not inherit old removed references" $ do
            let sql =
                    "CREATE TABLE t(a INT); DROP TABLE t; CREATE TABLE t(b INT); ALTER TABLE t ADD COLUMN c INT; SELECT c FROM t;"
            (code, out, err) <- runOccamCLIWithStdin ["-d", "postgresql", "--impact", "text", "-"] sql
            assertEqual err ExitSuccess code
            assertContains "add-column attempt is visible" "alter table t (add column c)" out
            assertContains
                "old removal not attributed to the recreated table"
                "Modeled later references to removed or renamed objects:\n  None recorded."
                out
        , testCase "opaque prefix and parse errors are visible even outside selected changes" $
            withCLIInput "DO $$ BEGIN NULL; END $$;\nSELECT INTERVAL '1' DAY TO 7;" $ \context _ ->
                withCLIInput "CREATE TABLE t(a INT);" $ \change _ -> do
                    (code, out, err) <-
                        runOccamCLI [context, change, "-d", "postgresql", "--impact", "text", "--only", change]
                    assertEqual err (ExitFailure 1) code
                    assertContains "selected attempt" "create table t" out
                    assertContains "opaque context location" (context ++ ":1:1 (#1)") out
                    assertContains "context parse failure location" (context ++ ":2:") out
        , testCase "impact reports conservative boundaries without repeating source SQL" $ do
            let sql = "UPDATE (t JOIN u USING(id)) SET t.v='private_fixture_literal';"
                run format = runOccamCLIWithStdin ["-d", "mariadb", "--impact", format, "-"] sql
            (textCode, out, err) <- run "text"
            assertEqual err ExitSuccess textCode
            assertContains
                "source location, reason and scope"
                "<stdin>:1:1 (#1): UnknownDMLBarrier (global)"
                out
            (jsonCode, json, jsonErr) <- run "json"
            assertEqual jsonErr ExitSuccess jsonCode
            assertContains "structured reason" "\"reason\":\"UnknownDMLBarrier\"" json
            assertContains "structured scope" "\"scope\":\"global\"" json
            assertContains "structured location" "\"line\":1" json
            assertBool "no raw boundary detail field" (not ("\"detail\":" `isInfixOf` json))
            forM_ [out, json] $ \report ->
                assertBool
                    "statement literal is not report metadata"
                    (not ("private_fixture_literal" `isInfixOf` report))
        , testCase "impact validates its format and conflicts" $ do
            forM_
                [ ["--impact", "sarif"]
                , ["--impact", "text", "--lint", "text"]
                , ["--impact", "text", "--result-oracle"]
                , ["--impact", "json", "--only", "missing.sql"]
                , ["--impact", "text", "--warnings-as-errors"]
                ]
                $ \args -> do
                    (code, out, _) <- runOccamCLIWithStdin (["-d", "sqlite", "-"] ++ args) "CREATE TABLE t(a INT);"
                    assertEqual "invalid report invocation" (ExitFailure 2) code
                    assertEqual "no partial report on usage failure" "" out
        ]

staticSliceAndLintTests :: TestTree
staticSliceAndLintTests =
    testGroup
        "CLI static slice and lint"
        [ testCase "PostgreSQL ARRAY queries retain relation dependencies" $ do
            let setup = "CREATE TABLE t(i int);\nINSERT INTO t VALUES (2), (1);\n"
            forM_ ["SELECT ARRAY(SELECT i FROM t ORDER BY i);", "SELECT ARRAY(TABLE t);"] $ \query -> do
                let sql = setup <> "CREATE TABLE unrelated(x int);\n" <> query
                (code, out, err) <-
                    runOccamCLIWithStdin ["-d", "postgresql", "--slice", "backward", "--line", "4", "-"] sql
                assertEqual err ExitSuccess code
                assertEqual "keeps ARRAY input and original syntax" (setup <> query) (stripEnd out)
        , testCase "SQLite possible transaction rollback explains a retained replay prefix" $ do
            let sql =
                    unlines
                        [ "SELECT 42;"
                        , "CREATE TABLE t(x UNIQUE);"
                        , "BEGIN;"
                        , "INSERT OR ROLLBACK INTO t VALUES(1),(1);"
                        , "SELECT count(*) FROM t;"
                        ]
            forM_ [("1", False), ("5", True)] \(line, expected) -> do
                (code, _, err) <-
                    runOccamCLIWithStdin ["-d", "sqlite", "--slice", "backward", "--line", line, "-"] sql
                assertEqual err ExitSuccess code
                assertEqual
                    "notice applies only to observations at or after the write"
                    expected
                    ("possible implicit SQLite transaction rollback" `isInfixOf` err)
        , testCase "PostgreSQL ARRAY subquery aggregate keeps separate query inputs" $ do
            let setup =
                    "CREATE TABLE outer_t(i int);\nINSERT INTO outer_t VALUES (2), (1);\n"
                        <> "CREATE TABLE inner_t(j int);\nINSERT INTO inner_t VALUES (5);\n"
                query = "SELECT i, ARRAY(SELECT count(*) FROM inner_t) FROM outer_t ORDER BY i;"
                sql = setup <> "CREATE TABLE unrelated(x int);\n" <> query
            (code, out, err) <-
                runOccamCLIWithStdin ["-d", "postgresql", "--slice", "backward", "--line", "6", "-"] sql
            assertEqual err ExitSuccess code
            assertEqual "retains both scopes and drops the unrelated table" (setup <> query) (stripEnd out)
        , testCase "actual slice explanation distinguishes conservative and relaxed membership" $ do
            let sql =
                    "CREATE FUNCTION touch() RETURNS INT LANGUAGE sql AS $$ SELECT 1 $$;\n"
                        <> "CREATE TABLE parent (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE orders (id INT, p INT REFERENCES parent(id));\n"
                        <> "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                args direction lineNo =
                    ["-d", "postgresql", "--slice", direction, "--object", "orders", "--explain-at", lineNo, "-"]
            (code, out, err) <- runOccamCLIWithStdin (args "backward" "1") sql
            assertEqual err ExitSuccess code
            assertContains "relaxed global fence is not retained" "not retained in this slice" out
            assertContains "excluded statement preview" "CREATE FUNCTION touch()" out
            assertBool "excluded statement has no path evidence" (not (" -> " `isInfixOf` out))
            (rootCode, rootOut, rootErr) <- runOccamCLIWithStdin (args "backward" "3") sql
            assertEqual rootErr ExitSuccess rootCode
            assertContains "selected root" "selected root" rootOut
            assertContains "selected root preview" "selected root  CREATE TABLE orders" rootOut
            assertBool "root identity has no path evidence" (not (" -> " `isInfixOf` rootOut))
            (parentCode, parentOut, parentErr) <- runOccamCLIWithStdin (args "backward" "2") sql
            assertEqual parentErr ExitSuccess parentCode
            assertContains "parent remains retained" ": retained in this slice" parentOut
            assertContains "actual dependency path" " -> " parentOut
            (forwardCode, forwardOut, forwardErr) <- runOccamCLIWithStdin (args "forward" "4") sql
            assertEqual forwardErr ExitSuccess forwardCode
            assertContains "view remains retained" ": retained in this slice" forwardOut
            assertContains "root preview" "<stdin>:3:1  CREATE TABLE orders" forwardOut
            assertContains "view preview" "<stdin>:4:1  CREATE VIEW v_orders" forwardOut
            assertContains "forward traversal shows reversed arrow" " <- " forwardOut
            assertContains "edge evidence still points to prerequisite" "<stdin>:4:1 -> <stdin>:3:1:" forwardOut
            (strictCode, strictOut, strictErr) <-
                runOccamCLIWithStdin ["-d", "postgresql", "--explain-slice", "3:1", "-"] sql
            assertEqual strictErr ExitSuccess strictCode
            assertContains
                "conservative mode remains separate"
                "is retained in the static backward slice"
                strictOut
        , testCase "actual slice witness replay uses relaxed edges, without inventing a strict contribution" $ do
            let sql =
                    "CREATE FUNCTION touch() RETURNS INT LANGUAGE sql AS $$ SELECT 1 $$;\n"
                        <> "CREATE TABLE t(a INT);\nINSERT INTO t VALUES(1);\nSELECT a,touch() FROM t;"
                sid = StatementId
                requests = Map.fromList [(sid 2, Set.singleton (sid 1)), (sid 4, Set.singleton (sid 3))]
                reasons captured from to = fromMaybe [] (Map.lookup (sid from) captured >>= Map.lookup (sid to))
            parsed <- parseSQL (defaultParseOptions PostgreSQL) sql >>= either (assertFailure . show) pure
            let session = parsedInitialSession parsed
                units = parsedUnits parsed
                (strict, strictReasons) = analyzeStatementsWithWitnesses session units requests
                relaxed = buildRelaxedGraph session (map unitStatement units) strict
                (relaxedWithTargets, _) = buildRelaxedGraphWithTargets session strict
            assertEqual "strict capture does not alter the graph" (analyzeStatements session units) strict
            assertEqual "both relaxed policies use the same graph" relaxed relaxedWithTargets
            assertBool
                "strict fence is a real edge"
                (Set.member (sid 1) (Map.findWithDefault Set.empty (sid 2) (graphEdges strict)))
            assertBool
                "relaxed global fence absent"
                (Set.notMember (sid 1) (Map.findWithDefault Set.empty (sid 2) (graphEdges relaxed)))
            captured <-
                either (assertFailure . T.unpack) pure (captureRelaxedWitnesses session relaxed requests)
            assertEqual "dropped edge has no observed reasons" [] (reasons captured 2 1)
            case reasons captured 4 3 of
                [RelationReadWitness _ _ columns] -> assertBool "actual retained read" (Ident "a" `elem` columns)
                other -> assertFailure ("unexpected relaxed reasons: " ++ show other)
            assertBool
                "strict retains conservative contribution"
                (BarrierHistoryWitness `elem` reasons strictReasons 4 3)
            assertBool
                "reject replay against a different graph"
                (isLeft (captureRelaxedWitnesses session strict requests))
            assertEqual
                "empty requests do not replay even a different graph"
                (Right Map.empty)
                (captureRelaxedWitnesses session strict Map.empty)
            assertBool
                "requests stop before later policy divergence"
                (isRight (captureRelaxedWitnesses session strict (Map.singleton (sid 1) (Set.singleton (sid 99)))))
            out <-
                success
                    ["-d", "postgresql", "--slice", "backward", "--line", "4", "--explain-at", "3", "-"]
                    (BSC.unpack sql)
            assertContains
                "actual read reason with true source coordinates"
                "<stdin>:4:1 -> <stdin>:3:1: modeled relation read:"
                out
            assertBool
                "relaxed contribution hidden"
                (not ("conservative barrier or session history" `isInfixOf` out))
            strictOut <- success ["-d", "postgresql", "--explain-slice", "4:3", "-"] (BSC.unpack sql)
            assertContains "strict explanation unchanged" "; conservative barrier or session history" strictOut
        , testCase "actual slice explains all observed contributions when a conservative edge survives" $ do
            let sql =
                    "CREATE TABLE t(id INTEGER PRIMARY KEY AUTOINCREMENT, a INT);\n"
                        <> "INSERT INTO t(a) VALUES(1);\n"
                        <> "SELECT t.a,s.seq FROM t JOIN sqlite_sequence s ON s.name='t';"
            out <- success ["-d", "sqlite", "--slice", "backward", "--line", "3", "--explain-at", "2", "-"] sql
            assertContains "exact actual path edge" "<stdin>:3:1 -> <stdin>:2:1: modeled relation read:" out
            assertContains "non-relaxable barrier on that edge" "; conservative barrier or session history" out
            assertContains "no proof claim" "not proof of runtime necessity" out
        , testCase "actual slice explains distinct base statements behind one view read" $ do
            let sql =
                    "CREATE TABLE orders(id INT, cents INT);\n"
                        <> "CREATE TABLE customers(id INT, region TEXT);\n"
                        <> "INSERT INTO orders VALUES(1, 2400);\n"
                        <> "INSERT INTO customers VALUES(1, 'North');\n"
                        <> "CREATE VIEW sales AS SELECT region, cents FROM orders JOIN customers USING(id);\n"
                        <> "SELECT region, cents FROM sales;"
                explain lineNo = success ["-d", "sqlite", "--slice", "backward", "--line", "6", "--explain-at", lineNo, "-"] sql
            forM_ [("3", "INSERT INTO orders"), ("4", "INSERT INTO customers"), ("5", "CREATE VIEW sales")] \(lineNo, preview) -> do
                out <- explain lineNo
                assertContains "retained path root preview" "<stdin>:6:1  SELECT region, cents FROM sales" out
                assertContains "retained path target preview" ("<stdin>:" ++ lineNo ++ ":1  " ++ preview) out
                assertContains "same observed relation read" "modeled relation read: main.sales" out
        , testCase "actual slice explanation follows multiple roots to all statements on a line" $ do
            let sql =
                    "CREATE TABLE a(x); CREATE TABLE b(y); CREATE TABLE noise(z);\n"
                        <> "SELECT x FROM a;\n"
                        <> "SELECT y FROM b;"
            (code, out, err) <-
                runOccamCLIWithStdin
                    ["-d", "sqlite", "--slice", "backward", "--line", "2", "--line", "3", "--explain-at", "1", "-"]
                    sql
            assertEqual err ExitSuccess code
            assertEqual
                "both roots contribute a dependency"
                2
                (length (filter (": retained in this slice" `isInfixOf`) (lines out)))
            assertEqual
                "unrelated statement on the same line is excluded"
                1
                (length (filter (": not retained in this slice" `isInfixOf`) (lines out)))
            assertContains "first matching root evidence" "<stdin>:2:1 -> <stdin>:1:1:" out
            assertContains "second matching root evidence" "<stdin>:3:1 -> <stdin>:1:20:" out
        , testCase "actual slice explanation resolves multi-file source coordinates" $
            withCLIInput "CREATE TABLE t(a INTEGER);\n" $ \first _ ->
                withCLIInput "SELECT a FROM t;\n" $ \second _ -> do
                    (code, out, err) <-
                        runOccamCLI
                            [ first
                            , second
                            , "-d"
                            , "sqlite"
                            , "--slice"
                            , "backward"
                            , "--line"
                            , second ++ ":1"
                            , "--explain-at"
                            , first ++ ":1"
                            ]
                    assertEqual err ExitSuccess code
                    assertContains "selected dependency is retained" ": retained in this slice" out
                    assertContains "actual dependency path crosses files" " -> " out
                    assertContains
                        "edge evidence uses original file coords"
                        (second ++ ":1:1 -> " ++ first ++ ":1:1: modeled relation read:")
                        out
        , testCase "backward and forward --slice emit exact SQL using --object and --line" $ do
            let sql =
                    "CREATE FUNCTION touch() RETURNS INT LANGUAGE sql AS $$ SELECT 1 $$;\n"
                        <> "CREATE TABLE parent (id INT PRIMARY KEY);\n"
                        <> "CREATE TABLE orders (id INT, p INT REFERENCES parent(id));\n"
                        <> "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                        <> "CREATE TABLE logs (msg TEXT);\n"
            (bCode, bOut, bErr) <-
                runOccamCLIWithStdin ["-d", "postgresql", "--slice", "backward", "--object", "orders", "-"] sql
            assertEqual bErr ExitSuccess bCode
            assertContains "keeps parent" "CREATE TABLE parent" bOut
            assertContains "keeps orders" "CREATE TABLE orders" bOut
            assertBool "drops unrelated logs even after SET" (not ("logs" `isInfixOf` bOut))
            assertBool "drops downstream view in backward mode" (not ("v_orders" `isInfixOf` bOut))
            assertContains "notes relaxed global statements on stderr" "relaxed" bErr

            (fCode, fOut, fErr) <-
                runOccamCLIWithStdin ["-d", "postgresql", "--slice", "forward", "--object", "orders", "-"] sql
            assertEqual fErr ExitSuccess fCode
            assertContains "keeps orders in forward slice" "CREATE TABLE orders" fOut
            assertContains "keeps view in forward slice" "CREATE VIEW v_orders" fOut
            assertBool "drops unrelated parent in forward slice" (not ("CREATE TABLE parent" `isInfixOf` fOut))

            withCLIInput (BSC.pack sql) $ \input _ -> do
                let outFile = input ++ ".sliced.sql"
                finally
                    ( do
                        (oCode, oOut, oErr) <-
                            runOccamCLI
                                [input, "-d", "postgresql", "--slice", "backward", "--line", "2", "--line", "5", "-o", outFile]
                        assertEqual oErr ExitSuccess oCode
                        assertEqual "writes to --out instead of stdout" "" oOut
                        written <- readFile outFile
                        assertContains "keeps line 2 parent" "CREATE TABLE parent" written
                        assertContains "keeps line 5 logs" "CREATE TABLE logs" written
                        assertBool "omits orders" (not ("orders" `isInfixOf` written))
                    )
                    ( do
                        exists <- doesFileExist outFile
                        when exists (removeFile outFile)
                    )
        , testCase "SQLite IN table shorthand keeps the actual source in a backward slice" $ do
            let setup = "CREATE TABLE [Allowed Values](id);\nINSERT INTO [Allowed Values] VALUES(1),(NULL);\n"
                query = "SELECT 2 NOT IN main.[Allowed Values];\n"
            (code, out, err) <-
                runOccamCLIWithStdin
                    ["-d", "sqlite", "--slice", "backward", "--line", "4", "-"]
                    (setup <> "CREATE TABLE unrelated(id);\n" <> query)
            assertEqual err ExitSuccess code
            assertEqual "definition, rows and unchanged query" (setup <> query) out
        , testCase "SHOW table metadata retains schema but not inserted rows" $ do
            let check dialect definition showStmt = do
                    let script =
                            "CREATE TABLE unrelated (i INT);\n"
                                <> definition
                                <> "INSERT INTO tracked VALUES (7);\n"
                                <> showStmt
                    (code, out, err) <-
                        runOccamCLIWithStdin ["-d", dialect, "--slice", "backward", "--line", "4", "-"] script
                    assertEqual err ExitSuccess code
                    assertEqual "schema-only slice" (definition <> showStmt) out
            forM_ ["mysql", "mariadb"] $ \dialect -> do
                check dialect "CREATE TABLE tracked (i INT);\n" "SHOW COLUMNS FROM tracked;\n"
                check dialect "CREATE TABLE tracked (i INT);\n" "SHOW CREATE TABLE tracked;\n"
            check "clickhouse" "CREATE TABLE tracked (i Int32) ENGINE=Memory;\n" "show create table tracked;\n"
        , testCase "MariaDB interval partition layout retains attempted writes across row rollback" $ do
            let def =
                    "CREATE TABLE tracked(d DATE NOT NULL,v INT) ENGINE=InnoDB PARTITION BY RANGE COLUMNS(d) INTERVAL 1 DAY (PARTITION p0 VALUES LESS THAN ('2026-12-24'));\n"
                ordinary = "CREATE TABLE tracked(d DATE NOT NULL,v INT) ENGINE=InnoDB;\n"
                noise = "CREATE TABLE noise(i INT);\n"
                ins = "INSERT INTO tracked VALUES ('2026-12-22',1);\n"
                failed = "INSERT INTO tracked VALUES (NULL,1);\n"
                upd = "UPDATE tracked SET v=1 WHERE v=2;\n"
                del = "DELETE FROM tracked WHERE v=2;\n"
                truncateSql = "TRUNCATE TABLE tracked;\n"
                begin = "START TRANSACTION;\n"
                rollback = "ROLLBACK;\n"
                copy = "CREATE TABLE copied LIKE tracked;\n"
                copiedWrite = "INSERT INTO copied VALUES ('2026-12-22',1);\n"
                rename = "RENAME TABLE tracked TO moved;\n"
                dropTable = "DROP TABLE tracked;\n"
                showTracked = "SHOW CREATE TABLE tracked;\n"
            forM_
                [ ([noise, def, ins], [def, ins], showTracked)
                , ([noise, def, failed], [def, failed], showTracked)
                , ([noise, def, upd], [def, upd], showTracked)
                , ([noise, def, ins, del], [def, ins, del], showTracked)
                , ([noise, def, ins, truncateSql], [def, ins, truncateSql], showTracked)
                , ([noise, def, ins, showTracked, upd], [def, ins, upd], showTracked)
                , ([noise, def, begin, ins, rollback], [def, begin, ins, rollback], showTracked)
                , ([noise, def, copy, copiedWrite], [def, copy, copiedWrite], "SHOW CREATE TABLE copied;\n")
                , ([noise, def, ins, copy], [def, ins, copy], "SHOW CREATE TABLE copied;\n")
                , ([noise, def, ins, rename], [def, ins, rename], "SHOW CREATE TABLE moved;\n")
                , ([noise, def, ins, dropTable, ordinary, ins], [ordinary], showTracked)
                ]
                \(prefix, expected, root) -> do
                    (code, out, err) <-
                        runOccamCLIWithStdin
                            ["-d", "mariadb", "--slice", "backward", "--line", show (length prefix + 1), "-"]
                            (mconcat prefix <> root)
                    assertEqual err ExitSuccess code
                    assertEqual "physical schema provenance" (mconcat expected <> root) out
            let saved = [noise, def, begin, "SAVEPOINT s;\n", ins, "ROLLBACK TO s;\n", "COMMIT;\n", showTracked]
            (code, out, err) <-
                runOccamCLIWithStdin
                    ["-d", "mariadb", "--slice", "backward", "--line", show (length saved), "-"]
                    (mconcat saved)
            assertEqual err ExitSuccess code
            assertBool "physical frontier survives a savepoint rollback" (ins `isInfixOf` out)
            assertBool "unrelated relation still omitted" (not (noise `isInfixOf` out))
        , testCase "MySQL-family SHOW CREATE TABLE retains only the matching counter history" $ do
            forM_ ["mysql", "mariadb"] $ \dialect -> do
                let def = "CREATE TABLE tracked (i INT AUTO_INCREMENT PRIMARY KEY);\n"
                    first = "INSERT INTO tracked VALUES (100);\n"
                    second = "INSERT INTO tracked VALUES (NULL);\n"
                    ddl = "SHOW CREATE TABLE tracked;\n"
                    noise = "CREATE TABLE other (i INT AUTO_INCREMENT PRIMARY KEY);\nINSERT INTO other VALUES (999);\n"
                    sql = def <> first <> noise <> second <> ddl
                (code, out, err) <-
                    runOccamCLIWithStdin ["-d", dialect, "--slice", "backward", "--line", "6", "-"] sql
                assertEqual err ExitSuccess code
                assertEqual
                    "retain table and counter history, not unrelated counters"
                    (def <> first <> second <> ddl)
                    out
        , testCase "MySQL-family SHOW CREATE respects counter slots and schema-only targets" $ do
            forM_ ["mysql", "mariadb"] $ \dialect -> do
                let def = "CREATE TABLE tracked (i INT AUTO_INCREMENT PRIMARY KEY);\n"
                    rows = "INSERT INTO tracked VALUES (100);\n"
                    update = "UPDATE tracked SET i=200 WHERE i=100;\n"
                    truncateSql = "TRUNCATE TABLE tracked;\n"
                    alter = "ALTER TABLE tracked AUTO_INCREMENT=300;\n"
                    showStmt = "SHOW CREATE TABLE tracked;\n"
                    temp = "CREATE TEMPORARY TABLE tracked (i INT);\n"
                    view = "CREATE VIEW tracked AS SELECT 42 AS i;\n"
                forM_
                    [ ([def, rows, update], [def, rows, update])
                    , ([def, rows, truncateSql], [def, truncateSql])
                    , ([def, rows, alter], [def, rows, alter])
                    , ([def, rows, temp], [temp])
                    , ([view], [view])
                    , ([], [])
                    ]
                    \(prefix, expected) -> do
                        let args = ["-d", dialect, "--slice", "backward", "--line", show (length prefix + 1), "-"]
                        (code, out, err) <- runOccamCLIWithStdin args (mconcat prefix <> showStmt)
                        assertEqual err ExitSuccess code
                        assertEqual ("slice for " ++ show prefix) (mconcat expected <> showStmt) out
        , testCase "MariaDB anonymous blocks replay their inputs and possible effects in the CLI slice" $ do
            let check dialect statements expected = do
                    let args = ["-d", dialect, "--slice", "backward", "--line", show (length statements), "-"]
                    (code, cut, err) <- runOccamCLIWithStdin args (unlines statements)
                    assertEqual err ExitSuccess code
                    assertEqual (show statements) (unlines expected) cut
                initial = "SET @caught=0;"
                reader = "SELECT @caught;"
                assign = "BEGIN NOT ATOMIC SET @caught=1; END;"
                handler =
                    "BEGIN NOT ATOMIC DECLARE CONTINUE HANDLER FOR SQLEXCEPTION SET @caught=1; "
                        <> "SIGNAL SQLSTATE '45000'; END;"
                table = "CREATE TABLE t(i INT);"
            forM_
                [ [initial, handler, reader]
                , [initial, assign, reader]
                , [table, "BEGIN NOT ATOMIC INSERT INTO t VALUES(5); END;", "SELECT i FROM t;"]
                ,
                    [ table
                    , "INSERT INTO t VALUES(41);"
                    , "begin /* block */ not atomic SELECT i INTO @v FROM t; end;"
                    , "SELECT @v;"
                    ]
                ]
                \script -> check "mariadb" script script
            forM_
                [ ["BEGIN;", "COMMIT;"]
                , ["BEGIN WORK;", "COMMIT;"]
                , ["CREATE PROCEDURE p() BEGIN SET @caught=1; END;"]
                , ["SELECT 'BEGIN NOT ATOMIC';"]
                ]
                \control -> check "mariadb" (table : control ++ ["SELECT 7;"]) ["SELECT 7;"]
            check "mysql" [table, assign, "SELECT 7;"] ["SELECT 7;"]
        , testCase "MariaDB examination budgets retain the actual input and pagination text" $ do
            let def = "CREATE TABLE t(i INT);\n"
                rows = "INSERT INTO t VALUES (2),(1);\n"
                noise = "CREATE TABLE unrelated(i INT);\n"
            forM_
                [ "SELECT i FROM t ORDER BY i OFFSET 0 ROWS FETCH FIRST 1 ROW ONLY;\n"
                , "SELECT i FROM t ORDER BY i LIMIT 2 ROWS EXAMINED 100;\n"
                , "SELECT i FROM t ORDER BY i LIMIT ROWS EXAMINED 100;\n"
                , "SELECT i FROM (SELECT i FROM t LIMIT ROWS EXAMINED 0) d ORDER BY i LIMIT ROWS EXAMINED 100;\n"
                ]
                \query -> do
                    let sql = def <> noise <> rows <> query
                    (code, cut, err) <-
                        runOccamCLIWithStdin ["-d", "mariadb", "--slice", "backward", "--line", "4", "-"] sql
                    assertEqual err ExitSuccess code
                    assertEqual
                        "retain source and selected tail, not unrelated per-table history"
                        (def <> rows <> query)
                        cut
        , testCase "MariaDB tableless examination budget needs no global fallback" $ do
            let query = "SELECT 42 LIMIT ROWS EXAMINED 100;\n"
                script = "CREATE TABLE unrelated(i INT);\n" <> query
            (code, cut, err) <-
                runOccamCLIWithStdin ["-d", "mariadb", "--slice", "backward", "--line", "2", "-"] script
            assertEqual err ExitSuccess code
            assertEqual "no unrelated history" query cut
            assertBool "no relaxed global warning" (not ("relaxed" `isInfixOf` err))
        , testCase
            "MySQL-family LAST_INSERT_ID keeps possible connection producers without widening ordinary reads"
            $ do
                let check dialect prefix root retained = do
                        let input = mconcat prefix <> root
                            args = ["-d", dialect, "--slice", "backward", "--line", show (length prefix + 1), "-"]
                        (code, cut, err) <- runOccamCLIWithStdin args input
                        assertEqual err ExitSuccess code
                        forM_ retained \source -> assertContains "keeps a possible producer" source cut
                        pure cut
                    table = "CREATE TABLE tracked(i INT AUTO_INCREMENT PRIMARY KEY);\n"
                    insertId = "INSERT INTO tracked VALUES(NULL);\n"
                    plain = "CREATE TABLE noise(i INT);\n"
                    insertNoise = "INSERT INTO noise VALUES (7);\n"
                    setter = "SELECT LAST_INSERT_ID(71);\n"
                    reader = "SELECT LAST_INSERT_ID();\n"
                    variable = "SELECT @@SESSION.last_insert_id;\n"
                    assigned = "SET SESSION last_insert_id=78;\n"
                    assignedAlias = "SET @@session.last_insert_id=79;\n"
                    noRows = "INSERT INTO tracked SELECT 0 FROM tracked WHERE FALSE;\n"
                    explicit = "INSERT INTO tracked VALUES(100);\n"
                    conditional = "SELECT IF(FALSE, LAST_INSERT_ID(83), 0);\n"
                forM_ ["mysql", "mariadb"] \dialect -> do
                    simple <- check dialect [table, plain, insertNoise, insertId] reader [table, insertId]
                    assertEqual "unrelated plain table writes stay absent" (table <> insertId <> reader) simple
                    alias <- check dialect [table, insertId] variable [table, insertId]
                    assertEqual
                        "system-variable getter observes the same producer"
                        (table <> insertId <> variable)
                        alias
                    _ <-
                        check dialect [assigned, assignedAlias, conditional] reader [assigned, assignedAlias, conditional]
                    let identity = "SET SESSION identity=80;\n"
                    _ <- check dialect [identity] reader [identity]
                    _ <- check dialect [setter] "SELECT @@identity;\n" [setter]
                    _ <-
                        check
                            dialect
                            [setter, table, "START TRANSACTION;\n", insertId, "ROLLBACK;\n", explicit, noRows, conditional]
                            reader
                            [setter, table, insertId, explicit, noRows, conditional]
                    let allocCTAS = "CREATE TABLE q(i INT AUTO_INCREMENT PRIMARY KEY) SELECT NULL AS i;\n"
                        setterCTAS = "CREATE TABLE r AS SELECT LAST_INSERT_ID(92) AS i;\n"
                    _ <- check dialect [allocCTAS, setterCTAS] reader [allocCTAS, setterCTAS]
                    _ <- check dialect [setter] "CREATE TABLE q AS SELECT LAST_INSERT_ID() AS i;\n" [setter]
                    ordinary <- check dialect [table, insertId, setter] "SELECT 42;\n" []
                    assertEqual "ordinary read does not observe connection ID" "SELECT 42;\n" ordinary
        , testCase "DuckDB backward slice preserves a dependency used only by the list step" $ do
            let setup = "CREATE TABLE steps(n INT);\nINSERT INTO steps VALUES (2);\n"
                query = "SELECT [1,2,3][:-:(SELECT n FROM steps)];\n"
            (code, out, err) <-
                runOccamCLIWithStdin
                    ["-d", "duckdb", "--slice", "backward", "--line", "4", "-"]
                    (setup <> "CREATE TABLE unrelated(i INTEGER);\n" <> query)
            assertEqual err ExitSuccess code
            assertEqual "preserve the step source and original query" (setup <> query) out
        , testCase "--slice object selectors use dialect SQL quoting" $ do
            let check dialect name definition = do
                    (code, out, err) <-
                        runOccamCLIWithStdin
                            ["-d", dialect, "--slice", "backward", "--object", name, "-"]
                            (definition <> "SELECT 99;\n")
                    assertEqual err ExitSuccess code
                    assertEqual ("slice for " <> name) definition out
            check "sqlite" "[Team.Events]" "CREATE TABLE [Team.Events] (id INT);\n"
            check "sqlite" "main.[Team.Events]" "CREATE TABLE [Team.Events] (id INT);\n"
            check "duckdb" "main.users" "CREATE TABLE users (id INT);\n"
            check "postgresql" "public.\"Users\"" "CREATE TABLE \"Users\" (id INT);\n"
            check
                "postgresql"
                "public.users"
                "CREATE TABLE public.users(id INT);\nALTER TABLE users ADD COLUMN login TEXT;\nINSERT INTO users(id) VALUES (1);\n"
            check
                "clickhouse"
                "`Team.Events`"
                "CREATE TABLE `Team.Events` (id Int64) ENGINE = MergeTree ORDER BY id;\n"
            check "mysql" "`Team.Events`" "CREATE TABLE `Team.Events` (id INT);\n"
            check "postgresql" "public.\"Team\"\"Events\"" "CREATE TABLE public.\"Team\"\"Events\" (id INT);\n"
            let malformed = "[Team.Events]; SELECT 99"
            (code, out, err) <-
                runOccamCLIWithStdin
                    ["-d", "sqlite", "--slice", "backward", "--object", malformed, "-"]
                    "CREATE TABLE [Team.Events] (id INT);\n"
            assertEqual err (ExitFailure 2) code
            assertEqual "partial object selector emits no slice" "" out
            assertContains "reports unresolved selector" malformed err
        , testCase "static report target names round-trip through the object selector" $ do
            let decodeTargets = withObject "lint" $ \report -> do
                    (findings :: [Value]) <- report .: "findings"
                    concat <$> mapM (withObject "finding" (.: "targets")) findings
                decodeImpact = withObject "impact" $ \report -> do
                    (changes :: [Value]) <- report .: "changes"
                    operations <- concat <$> mapM (withObject "change" (.: "operations")) changes
                    concat
                        <$> mapM
                            ( withObject "operation" $ \op -> do
                                action <- op .: "action"
                                if action == ("drop" :: String) then op .: "targets" else pure []
                            )
                            operations
            forM_
                [ ("postgresql", "users", "\"Users\"", "\"Users\"")
                , ("postgresql", "\"a b\"", "\"a  b\"", "\"a  b\"")
                , ("postgresql", "sales.orders", "\"sales.orders\"", "\"sales.orders\"")
                , ("postgresql", "decoy", "public.\"Team\"\"Events\"", "public.\"Team\"\"Events\"")
                , ("mysql", "decoy", "`Team``Events`", "`Team``Events`")
                , ("mariadb", "decoy", "`team events`", "`team events`")
                , ("duckdb", "decoy", "\"my schema\".\"my table\"", "\"my schema\".\"my table\"")
                , ("clickhouse", "decoy", "`team events`", "`team events`")
                , ("sqlite", "decoy", "[Team.Events]", "`team.events`")
                , ("postgresql", "decoy", "ordinary", "ordinary")
                ]
                $ \(dialect, decoy, target, canonical) -> do
                    let tableDDL name column =
                            "CREATE TABLE "
                                <> name
                                <> "("
                                <> column
                                <> " INT)"
                                <> (if dialect == "clickhouse" then " ENGINE = MergeTree ORDER BY " <> column else "")
                                <> ";\n"
                        kept = tableDDL target "userid" <> "DROP TABLE " <> target <> ";\n"
                        sql = tableDDL decoy "id" <> kept
                        run args = do
                            (code, out, err) <- runOccamCLIWithStdin (["-d", dialect, "-"] ++ args) sql
                            assertEqual err ExitSuccess code
                            pure out
                    forM_ [("--lint", decodeTargets), ("--impact", decodeImpact)] $ \(mode, decoder) -> do
                        report <- run [mode, "json"]
                        targets <- either assertFailure pure (eitherDecodeStrict' (BSC.pack report) >>= parseEither decoder)
                        assertEqual ("canonical report name: " ++ dialect) [canonical] targets
                        forM_ targets $ \name -> do
                            sliced <- run ["--slice", "backward", "--object", name]
                            assertEqual "select the reported object, not the decoy" kept sliced
                        rendered <- run [mode, "text"]
                        assertContains "text uses the same object name" canonical rendered
        , testCase
            "lint preserves multiline target spelling in structured fields without splitting the text diagnostic"
            $ do
                let sql = "CREATE TABLE \"one\ntwo\"(id INT);\nDROP TABLE \"one\ntwo\";\n"
                    run args = do
                        (code, out, err) <- runOccamCLIWithStdin (["-d", "postgresql", "-", "--lint"] ++ args) sql
                        assertEqual err ExitSuccess code
                        pure out
                    decodeTargets = withObject "lint" $ \report -> do
                        (findings :: [Value]) <- report .: "findings"
                        concat <$> mapM (withObject "finding" (.: "targets")) findings
                report <- run ["json"]
                targets <-
                    either assertFailure pure (eitherDecodeStrict' (BSC.pack report) >>= parseEither decodeTargets)
                assertEqual "newline remains in the quoted JSON name" ["\"one\ntwo\"" :: String] targets
                rendered <- run ["text"]
                assertEqual "one diagnostic plus summary" 2 (length (lines rendered))
                assertContains "text marks unavailable line break visibly" "\"one�two\"" rendered
        , testCase "DuckDB backward slice keeps the named session variable across rollback and reset" $ do
            let session =
                    "SET VARIABLE \"Tenant\" = 17;\n"
                        <> "SET VARIABLE other = 9;\n"
                        <> "BEGIN;\n"
                        <> "SET VARIABLE tenant = 20;\n"
                        <> "ROLLBACK;\n"
                query = "SELECT getvariable('TENANT');\n"
                run line =
                    runOccamCLIWithStdin ["-d", "duckdb", "--slice", "backward", "--line", line, "-"]
            (code, out, err) <- run "6" (session <> query)
            assertEqual err ExitSuccess code
            assertContains "keeps assignment that survives rollback" "SET VARIABLE tenant = 20" out
            assertBool "drops unrelated variable" (not ("VARIABLE other" `isInfixOf` out))
            (resetCode, resetOut, resetErr) <- run "7" (session <> "RESET VARIABLE tenant;\n" <> query)
            assertEqual resetErr ExitSuccess resetCode
            assertContains "keeps the named reset" "RESET VARIABLE tenant" resetOut
            let dynamic =
                    "SET VARIABLE tenant = 17;\n"
                        <> "CREATE TABLE unrelated(i INT);\n"
                        <> "SELECT getvariable('ten' || 'ant');\n"
            (dynamicCode, dynamicOut, dynamicErr) <- run "3" dynamic
            assertEqual dynamicErr ExitSuccess dynamicCode
            assertContains "keeps possible variable assignment" "SET VARIABLE tenant" dynamicOut
            assertBool "does not preserve unrelated DDL" (not ("CREATE TABLE" `isInfixOf` dynamicOut))
            forM_
                [ "main.getvariable('tenant')"
                , "system.getvariable('tenant')"
                , "system.main.getvariable(variable_name := 'tenant')"
                ]
                $ \lookupExpr -> do
                    let sql = "SET VARIABLE tenant = 17;\nSET VARIABLE other = 9;\nSELECT " <> lookupExpr <> ";\n"
                    (qualifiedCode, qualifiedOut, qualifiedErr) <- run "3" sql
                    assertEqual qualifiedErr ExitSuccess qualifiedCode
                    assertContains "keeps the qualified variable assignment" "SET VARIABLE tenant" qualifiedOut
                    assertBool "does not preserve a different slot" (not ("VARIABLE other" `isInfixOf` qualifiedOut))
        , testCase "DuckDB rebinds stored variable reads for values and schema" $ do
            let body = "SELECT getvariable('x') AS k;"
                late = "SET VARIABLE x='abc';"
                check defs query = do
                    let sql = ["SET VARIABLE x=2;"] ++ defs ++ ["SET VARIABLE unrelated=7;", late, query]
                    (code, out, err) <-
                        runOccamCLIWithStdin
                            ["-d", "duckdb", "--slice", "backward", "--line", show (length sql), "-"]
                            (unlines sql)
                    assertEqual err ExitSuccess code
                    assertContains "binds variable at use, not just at definition" late out
                    assertBool "only that variable slot is needed" (not ("VARIABLE unrelated" `isInfixOf` out))
            check ["CREATE VIEW v AS " <> body] "DESCRIBE v;"
            check ["CREATE VIEW v AS " <> body, "CREATE VIEW w AS SELECT * FROM v;"] "SELECT * FROM w;"
            check ["CREATE MACRO m() AS getvariable('x');", "CREATE VIEW v AS SELECT m() AS k;"] "DESCRIBE v;"
            check ["CREATE MACRO m() AS TABLE " <> body] "SELECT k FROM m();"
        , testCase "DuckDB distinguishes live catalog views from a single table schema lookup" $ do
            let check rows wanted omitted = do
                    (code, out, err) <-
                        runOccamCLIWithStdin
                            ["-d", "duckdb", "--slice", "backward", "--line", show (length rows), "-"]
                            (unlines rows)
                    assertEqual err ExitSuccess code
                    forM_ wanted (\row -> assertContains "keeps observed DDL" row out)
                    forM_ omitted (\row -> assertBool ("unrelated: " <> row) (not (row `isInfixOf` out)))
                ddl = "CREATE TABLE target(i INT);"
                alter = "ALTER TABLE target ADD COLUMN j INT;"
                insert = "INSERT INTO target(i) VALUES(42);"
            forM_ ["system.main.duckdb_tables()", "information_schema.tables"] $ \source ->
                check
                    ["CREATE VIEW v AS SELECT count(*) n FROM " <> source <> ";", ddl, "SELECT n FROM v;"]
                    [ddl]
                    []
            check
                [ "CREATE MACRO duckdb_tables() AS TABLE SELECT 'mine' AS table_name;"
                , "CREATE VIEW v AS SELECT table_name FROM duckdb_tables();"
                , ddl
                , "SELECT * FROM v;"
                ]
                []
                [ddl]
            check
                [ddl, alter, insert, "SELECT name FROM system.main.pragma_table_info('target');"]
                [ddl, alter]
                [insert]
        , testCase "DuckDB catalog table functions retain the DDL their result can observe" $ do
            let ddl = "CREATE TABLE audit_t(a INT);\n"
                run source =
                    runOccamCLIWithStdin
                        ["-d", "duckdb", "--slice", "backward", "--line", "2", "-"]
                        (ddl <> "SELECT count(*) FROM " <> source <> ";\n")
            forM_
                [ "duckdb_tables()"
                , "main.duckdb_columns()"
                , "system.duckdb_tables()"
                , "system.main.duckdb_tables()"
                , "system.main.duckdb_indexes()"
                , "system.main.duckdb_constraints()"
                , "system.main.duckdb_functions()"
                ]
                $ \source -> do
                    (code, out, err) <- run source
                    assertEqual err ExitSuccess code
                    assertContains "retains visible definition" "CREATE TABLE audit_t" out
            forM_ ["range(3) AS duckdb_tables", "app.duckdb_tables()"] $ \source -> do
                (code, out, err) <- run source
                assertEqual err ExitSuccess code
                assertBool
                    "does not infer catalog effects from a different function"
                    (not ("CREATE TABLE audit_t" `isInfixOf` out))
        , testCase "DuckDB column DEFAULT binds a sequence without advancing it at definition" $ do
            let sql =
                    "CREATE SEQUENCE tick START 4;\n"
                        <> "CREATE SEQUENCE unrelated;\n"
                        <> "CREATE TABLE audit_t(i BIGINT DEFAULT nextval('tick'));\n"
                        <> "SELECT nextval('tick');\n"
                run line = runOccamCLIWithStdin ["-d", "duckdb", "--slice", "backward", "--line", line, "-"] sql
            (ddlCode, ddlOut, ddlErr) <- run "3"
            assertEqual ddlErr ExitSuccess ddlCode
            assertContains "retains the sequence used by the default" "CREATE SEQUENCE tick" ddlOut
            assertBool "drops another sequence" (not ("CREATE SEQUENCE unrelated" `isInfixOf` ddlOut))
            (readCode, readOut, readErr) <- run "4"
            assertEqual readErr ExitSuccess readCode
            assertBool "definition did not advance the sequence" (not ("CREATE TABLE" `isInfixOf` readOut))
        , testCase "DuckDB observes a sequence consumed by an omitted or DEFAULT column" do
            let seqDef = "CREATE SEQUENCE seq START 4;\n"
                table = "CREATE TABLE t(i INT DEFAULT nextval('seq'),j INT);\n"
                obs = "SELECT currval('seq');\n"
                run tailSql =
                    runOccamCLIWithStdin
                        ["-d", "duckdb", "--slice", "backward", "--line", "4", "-"]
                        (seqDef <> table <> tailSql <> obs)
            forM_
                [ ("INSERT INTO t(j) VALUES (7);\n", True)
                , ("INSERT INTO t(i,j) VALUES (DEFAULT,7);\n", True)
                , ("INSERT INTO t(i,j) VALUES (13,7);\n", False)
                ,
                    ( "MERGE INTO t USING (SELECT 7 AS j)s ON false WHEN NOT MATCHED THEN INSERT(j) VALUES(s.j);\n"
                    , True
                    )
                ]
                $ \(writer, expected) -> do
                    (code, out, err) <- run writer
                    assertEqual err ExitSuccess code
                    assertEqual
                        "consuming producer only"
                        (seqDef <> (if expected then table <> writer else "") <> obs)
                        out
        , testCase "DuckDB sequence reuse retains the statement that detached each old default" do
            forM_ ["ALTER TABLE t ALTER i DROP DEFAULT;", "CREATE OR REPLACE TABLE t(i INT);"] $ \release -> do
                let sql =
                        unlines
                            [ "CREATE SEQUENCE seq START 4;"
                            , "CREATE TABLE t(i INT DEFAULT nextval('seq'), j INT);"
                            , "INSERT INTO t(j) VALUES(7);"
                            , release
                            , "DROP SEQUENCE seq;"
                            , "CREATE SEQUENCE seq START 60;"
                            , "INSERT INTO t DEFAULT VALUES;"
                            , "SELECT currval('seq');"
                            ]
                (code, out, err) <-
                    runOccamCLIWithStdin ["-d", "duckdb", "--slice", "backward", "--line", "8", "-"] sql
                assertEqual err ExitSuccess code
                assertContains "old object became droppable" release out
                assertBool
                    "the new sequence had no consumer"
                    (not ("INSERT INTO t DEFAULT VALUES;" `isInfixOf` out))
        , testCase "DuckDB cannot drop a sequence still bound by a column default" do
            let sql =
                    unlines
                        [ "CREATE SEQUENCE seq;"
                        , "CREATE TABLE t(i INT DEFAULT nextval('seq'));"
                        , "DROP SEQUENCE seq;"
                        , "SELECT currval('seq');"
                        ]
            (code, out, err) <-
                runOccamCLIWithStdin ["-d", "duckdb", "--slice", "backward", "--line", "4", "-"] sql
            assertEqual err ExitSuccess code
            assertEqual "failed DROP retained with its bound table" sql out
        , testCase "--slice validates target presence, unresolved objects/lines, and flag conflicts" $ do
            (c0, o0, e0) <- runOccamCLIWithStdin ["-d", "postgresql", "--slice", "backward", "-"] "SELECT 1;"
            assertEqual e0 (ExitFailure 2) c0
            assertEqual "no stdout on usage error" "" o0
            assertContains "requires object or line" "--slice requires at least one --object or --line" e0

            (c1, o1, e1) <- runOccamCLIWithStdin ["-d", "postgresql", "--object", "orders", "-"] "SELECT 1;"
            assertEqual e1 (ExitFailure 2) c1
            assertEqual "no stdout on usage error" "" o1
            assertContains "--object requires --slice" "--object requires --slice" e1

            (cLine, oLine, eLine) <- runOccamCLIWithStdin ["-d", "postgresql", "--line", "1", "-"] "SELECT 1;"
            assertEqual eLine (ExitFailure 2) cLine
            assertEqual "no stdout on usage error" "" oLine
            assertContains "--line requires --slice" "--line requires --slice" eLine

            (c2, o2, e2) <-
                runOccamCLIWithStdin
                    ["-d", "postgresql", "--slice", "backward", "--object", "missing_t", "-"]
                    "CREATE TABLE a (x INT);"
            assertEqual e2 (ExitFailure 2) c2
            assertEqual "no stdout on unresolved object" "" o2
            assertContains "reports unresolved object" "missing_t" e2

            (cMissLine, _, eMissLine) <-
                runOccamCLIWithStdin
                    ["-d", "postgresql", "--slice", "backward", "--line", "5", "-"]
                    "CREATE TABLE a (x INT);"
            assertEqual eMissLine (ExitFailure 2) cMissLine
            assertContains "reports unmatched line" "5" eMissLine

            (cRoot, _, eRoot) <-
                runOccamCLIWithStdin
                    ["-d", "postgresql", "--slice", "backward", "--root", "1", "-"]
                    "SELECT 1;"
            assertEqual eRoot (ExitFailure 2) cRoot
            assertContains "--root rejected with --slice" "--root requires --dump-deps" eRoot
        , testCase "static output cannot replace its input, including a different path spelling" $ do
            let sql = "SELECT 1;\nSELECT 2;\n"
            tempDir <- getTemporaryDirectory
            (input, handle) <- openTempFile tempDir "occam-static-out.sql"
            hClose handle
            flip finally (removeFile input) $ do
                BSC.writeFile input sql
                let alias = takeDirectory input </> "." </> takeFileName input
                forM_ [(["--lint", "json"], input), (["--slice", "backward", "--line", "1"], alias)] $ \(mode, output) -> do
                    (code, out, err) <- runOccamCLI ([input, "-d", "sqlite", "-o", output] ++ mode)
                    assertEqual err (ExitFailure 2) code
                    assertEqual "no report on path collision" "" out
                    assertContains "diagnoses colliding paths" "--out path must differ from the input path" err
                    preserved <- BSC.readFile input
                    assertEqual "preserves original SQL bytes" sql preserved
        , testCase "PostgreSQL randomized array functions are not deterministic index expressions" $ do
            forM_
                [ ("array_shuffle", "array_shuffle(ARRAY[1,2,3])", "array_shuffle(a)")
                , ("array_sample", "array_sample(ARRAY[1,2,3],1)", "array_sample(a,1)")
                ]
                $ \(name, query, expr) -> do
                    let args = ["-d", "postgresql", "--lint", "text", "-"]
                    (queryCode, queryOut, queryErr) <- runOccamCLIWithStdin args ("SELECT " <> query <> ";")
                    assertEqual queryErr ExitSuccess queryCode
                    assertContains (name ++ " is query-safe") "No static risks found" queryOut
                    (indexCode, indexOut, indexErr) <-
                        runOccamCLIWithStdin args ("CREATE TABLE t(a INT[]); CREATE INDEX i ON t ((" <> expr <> "));")
                    assertEqual indexErr ExitSuccess indexCode
                    assertContains
                        (name ++ " is not deterministic")
                        "Static coverage is incomplete for unmodeled statement #2"
                        indexOut
                    assertBool
                        (name ++ " does not claim clean coverage")
                        (not ("No static risks found" `isInfixOf` indexOut))
            (controlCode, controlOut, controlErr) <-
                runOccamCLIWithStdin
                    ["-d", "postgresql", "--lint", "text", "-"]
                    "CREATE TABLE t(a INT[]); CREATE INDEX i ON t ((abs(a[1])));"
            assertEqual controlErr ExitSuccess controlCode
            assertContains "deterministic index control" "No static risks found" controlOut
        , testCase "--lint text uses singular and plural statement counts" $ do
            forM_
                [ ("SELECT 1;", "No static risks found (1 statement).\n")
                , ("SELECT 1; SELECT 2;", "No static risks found (2 statements).\n")
                ,
                    ( "DO $$ BEGIN NULL; END $$;"
                    , "1 statement: 0 error(s), 0 warning(s), 0 info.\n1:1: Static coverage is incomplete for unmodeled statement #1 (statement effects are not fully modeled).\n"
                    )
                ,
                    ( "DO $$ BEGIN NULL; END $$; SELECT 1;"
                    , "2 statements: 0 error(s), 0 warning(s), 0 info.\n1:1: Static coverage is incomplete for unmodeled statement #1 (statement effects are not fully modeled).\n"
                    )
                ]
                $ \(sql, expected) -> do
                    (code, out, err) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "text", "-"] sql
                    assertEqual err ExitSuccess code
                    assertEqual "statement count" expected out
        , testCase "--lint separates unmodeled statements from risk findings" $ do
            let sql = "SELECT 1;\n\n  DO $$ BEGIN NULL; END $$;\nSET statement_timeout=0;\nSELECT 2;"
            (textCode, out, textErr) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "text", "-"] sql
            assertEqual textErr ExitSuccess textCode
            assertContains
                "identifies the opaque statement"
                "3:3: Static coverage is incomplete for unmodeled statement #2 (statement effects are not fully modeled)."
                out
            assertBool "does not claim a clean analysis" (not ("No static risks found" `isInfixOf` out))
            (jsonCode, jOut, jsonErr) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "json", "-"] sql
            assertEqual jsonErr ExitSuccess jsonCode
            let decoded =
                    eitherDecodeStrict' (BSC.pack jOut)
                        >>= parseEither
                            (withObject "lint report" (\o -> (,) <$> o .: "unmodeled_statements" <*> o .: "findings"))
            assertEqual
                "coverage is separate from findings and excludes session fences"
                (Right ([2 :: Int], [] :: [Value]))
                decoded
        , testCase "--lint reports unmodeled DML coverage without turning it into a risk finding" $ do
            let sql =
                    "CREATE TABLE t(id INT,v INT);\n"
                        <> "CREATE TABLE u(id INT);\n"
                        <> "UPDATE (t JOIN u USING(id)) SET t.v=1;\n"
                        <> "UPDATE t SET v=2;\n"
            (textCode, out, textErr) <- runOccamCLIWithStdin ["-d", "mariadb", "--lint", "text", "-"] sql
            assertEqual textErr ExitSuccess textCode
            assertContains
                "coverage identifies the unknown DML only"
                "3:1: Static coverage is incomplete for unmodeled statement #3 (data modification effects are not fully modeled)."
                out
            assertBool "no clean-coverage claim" (not ("No static risks found" `isInfixOf` out))
            (jsonCode, jOut, jsonErr) <- runOccamCLIWithStdin ["-d", "mariadb", "--lint", "json", "-"] sql
            assertEqual jsonErr ExitSuccess jsonCode
            let decoded =
                    eitherDecodeStrict' (BSC.pack jOut)
                        >>= parseEither
                            (withObject "lint report" (\o -> (,) <$> o .: "unmodeled_statements" <*> o .: "findings"))
            assertEqual "JSON separates coverage and findings" (Right ([3 :: Int], [] :: [Value])) decoded
            (sarifCode, sOut, sarifErr) <- runOccamCLIWithStdin ["-d", "mariadb", "--lint", "sarif", "-"] sql
            assertEqual sarifErr ExitSuccess sarifCode
            let sarifDecoded =
                    eitherDecodeStrict' (BSC.pack sOut)
                        >>= parseEither
                            ( withObject "SARIF" $ \o -> do
                                runs <- o .: "runs"
                                case runs of
                                    [run] ->
                                        withObject
                                            "run"
                                            ( \r ->
                                                (,)
                                                    <$> (r .: "properties" >>= withObject "properties" (.: "unmodeled_statements"))
                                                    <*> r .: "results"
                                            )
                                            run
                                    _ -> fail "expected one SARIF run"
                            )
            assertEqual "SARIF separates coverage and findings" (Right ([3 :: Int], [] :: [Value])) sarifDecoded
            let extractDetails = withObject "properties" (.: "unmodeled_details")
                jsonDetails = eitherDecodeStrict' (BSC.pack jOut) >>= parseEither extractDetails
                sarifDetails =
                    eitherDecodeStrict' (BSC.pack sOut)
                        >>= parseEither
                            ( withObject "sarif" $ \o -> do
                                runs <- o .: "runs"
                                case runs of
                                    [run] -> withObject "run" (\r -> r .: "properties" >>= extractDetails) run
                                    _ -> fail "expected one SARIF run"
                            )
            case jsonDetails :: Either String [Value] of
                Right [detail] -> do
                    assertEqual "same details in JSON and SARIF" jsonDetails sarifDetails
                    let reason =
                            parseEither
                                ( withObject "detail" $ \o -> do
                                    location <- o .: "location" >>= withObject "location" (.: "line")
                                    reasons <- o .: "reasons"
                                    codes <- mapM (withObject "reason" (.: "code")) reasons
                                    pure (location, codes)
                                )
                                detail
                    assertEqual
                        "source line and stable reason code"
                        (Right (3 :: Int, ["unknown-dml"] :: [String]))
                        reason
                other -> assertFailure ("expected a single coverage gap: " <> show other)
            assertBool "coverage details do not dump input SQL" (not ("UPDATE (t JOIN" `isInfixOf` jOut))
        , testCase "--lint emits text and JSON reports with live dependents and exits 1 on parse errors" $ do
            let mysqlTx = "BEGIN;\nCREATE TABLE t (x INT);\nROLLBACK;\n"
            (tCode, tOut, tErr) <- runOccamCLIWithStdin ["-d", "mysql", "--lint", "text", "-"] mysqlTx
            assertEqual tErr ExitSuccess tCode
            assertContains "text lint flags implicit DDL commit" "implicit-ddl-commit" tOut

            let dropViewSQL =
                    "CREATE TABLE orders (id INT PRIMARY KEY);\n"
                        <> "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                        <> "DROP TABLE orders;\n"
            (jCode, jOut, jErr) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "json", "-"] dropViewSQL
            assertEqual jErr ExitSuccess jCode
            case eitherDecodeStrict' (BSC.pack jOut) :: Either String Value of
                Left e -> assertFailure ("--lint json invalid: " ++ e)
                Right _ -> do
                    assertContains "json flags live view dependent" "\"public.v_orders\"" jOut
                    assertContains "json elevates DROP to warning" "\"warning\"" jOut

            let badPG = "SELECT 1;\nSELECT INTERVAL '1' DAY TO 7;\n"
            (pCode, pOut, _) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "json", "-"] badPG
            assertEqual "parse error exits 1" (ExitFailure 1) pCode
            case eitherDecodeStrict' (BSC.pack pOut) :: Either String Value of
                Left e -> assertFailure ("--lint json invalid on parse error: " ++ e)
                Right _ -> assertContains "json still emitted with parse-error" "\"parse-error\"" pOut

            -- SARIF 2.1.0 output supports warnings (exit 0), parse errors (exit 1), and file URI recording.
            withCLIInput (BSC.pack dropViewSQL) $ \migFile _ -> do
                (sCode, sOut, sErr) <- runOccamCLI [migFile, "-d", "postgresql", "--lint", "sarif"]
                assertEqual sErr ExitSuccess sCode
                case eitherDecodeStrict' (BSC.pack sOut) :: Either String Value of
                    Left e -> assertFailure ("--lint sarif invalid JSON: " ++ e)
                    Right _ -> do
                        assertContains "sarif version 2.1.0" "\"version\":\"2.1.0\"" sOut
                        assertContains "sarif schema URL" "sarif-2.1.0.json" sOut
                        assertContains "sarif destructive-ddl rule" "\"ruleId\":\"destructive-ddl\"" sOut
                        assertContains "sarif warning level" "\"level\":\"warning\"" sOut
                        assertContains "sarif records input file URI" (takeFileName migFile) sOut
            (spCode, spOut, _) <- runOccamCLIWithStdin ["-d", "postgresql", "--lint", "sarif", "-"] badPG
            assertEqual "sarif parse error exits 1" (ExitFailure 1) spCode
            case eitherDecodeStrict' (BSC.pack spOut) :: Either String Value of
                Left e -> assertFailure ("--lint sarif invalid on parse error: " ++ e)
                Right _ -> do
                    assertContains "sarif parse-error rule" "\"ruleId\":\"parse-error\"" spOut
                    assertContains "sarif error level" "\"level\":\"error\"" spOut
                    assertContains "sarif stdin URI" "\"uri\":\"stdin:\"" spOut

            (xCode, xOut, xErr) <-
                runOccamCLIWithStdin ["-d", "sqlite", "--lint", "text", "--oracle", "false", "-"] "SELECT 1;"
            assertEqual xErr (ExitFailure 2) xCode
            assertEqual "no stdout on conflict" "" xOut
            assertContains "lint conflicts with oracle" "--lint cannot be combined" xErr

            (mCode, mOut, mErr) <- runOccamCLIWithStdin ["-d", "sqlite", "-"] "SELECT 1;"
            assertEqual mErr (ExitFailure 2) mCode
            assertEqual "no stdout when action missing" "" mOut
            assertContains "missing action lists reduce flags" "no action specified" mErr
            assertContains "missing action hint mentions static flags" "--slice, --lint" mErr
        , testCase
            "SQLite lint renders PRAGMA and declaration warnings across formats"
            $ do
                let sql = "BEGIN; PRAGMA foreign_keys=ON; COMMIT; CREATE TABLE invalid(x INT) WITHOUT ROWID;"
                forM_ ["text", "json", "sarif"] $ \fmt -> do
                    let args = ["-d", "sqlite", "--lint", fmt, "-"]
                    (code, out, err) <- runOccamCLIWithStdin args sql
                    assertEqual err ExitSuccess code
                    assertContains "ignored foreign-key assignment" "ignored-foreign-key-pragma" out
                    assertContains "invalid table declaration" "invalid-table-declaration" out
                    (strictCode, strictOut, strictErr) <- runOccamCLIWithStdin (args ++ ["--warnings-as-errors"]) sql
                    assertEqual strictErr (ExitFailure 1) strictCode
                    assertEqual "strict report is unchanged" out strictOut
        , testCase "--warnings-as-errors only changes exit status, across lint formats" $ do
            let infoSQL = "CREATE TABLE t(a INT); DROP TABLE t;"
            forM_
                [ ("text", "info [destructive-ddl]")
                , ("json", "\"severity\":\"info\"")
                , ("sarif", "\"level\":\"note\"")
                ]
                $ \(fmt, infoMarker) -> do
                    let args = ["-d", "postgresql", "--lint", fmt, "-"]
                    forM_
                        [ ("SELECT 1;", ExitSuccess, ExitSuccess)
                        , (infoSQL, ExitSuccess, ExitSuccess)
                        ,
                            ( "CREATE TABLE t(a INT); CREATE VIEW v AS SELECT a FROM t; DROP TABLE t;"
                            , ExitSuccess
                            , ExitFailure 1
                            )
                        , ("SELECT INTERVAL '1' DAY TO 7;", ExitFailure 1, ExitFailure 1)
                        ]
                        $ \(sql, expected, strictExpected) -> do
                            (code, out, err) <- runOccamCLIWithStdin args sql
                            (strictCode, strictOut, strictErr) <-
                                runOccamCLIWithStdin (args ++ ["--warnings-as-errors"]) sql
                            assertEqual (fmt ++ ": default " ++ err) expected code
                            assertEqual (fmt ++ ": strict " ++ strictErr) strictExpected strictCode
                            assertEqual (fmt ++ ": unchanged report") out strictOut
                            assertBool (fmt ++ ": report emitted") (not (null out))
                            when (sql == infoSQL) $ assertContains (fmt ++ ": info diagnostic") infoMarker out
            forM_ [[], ["--result-oracle"], ["--slice", "backward", "--line", "1"], ["--dump-deps", "full"]] $ \actions -> do
                (code, out, err) <-
                    runOccamCLIWithStdin (["-d", "sqlite", "-", "--warnings-as-errors"] ++ actions) "SELECT 1;"
                assertEqual err (ExitFailure 2, "") (code, out)
                assertContains "reject lint-only switch" "--warnings-as-errors requires --lint" err
        , testCase "--only discloses parse errors in replay context without counting them as findings" $ do
            let broken = "SELECT 1;\nSELECT INTERVAL '1' DAY TO 7;"
            withCLIInput broken $ \before _ ->
                withCLIInput "SELECT 1;" $ \target _ ->
                    withCLIInput broken $ \after _ -> do
                        let args fmt = [before, target, after, "-d", "postgresql", "--lint", fmt]
                            run fmt options expected = do
                                (code, out, err) <- runOccamCLI (args fmt ++ options)
                                assertEqual err expected code
                                pure out
                            scoped = ["--only", target, "--warnings-as-errors"]
                        out <- run "text" scoped ExitSuccess
                        assertContains
                            "only selected findings count"
                            "1 reported / 5 replayed: 0 error(s), 0 warning(s), 0 info."
                            out
                        forM_ [before, after] $ \file ->
                            assertContains "qualified context error" ("Replay context is incomplete: " ++ file ++ ":2:") out
                        assertBool "no clean claim" (not ("No static risks found" `isInfixOf` out))
                        let decodeContext = withObject "report properties" $ \o -> do
                                notes <- o .: "context_parse_errors"
                                mapM
                                    ( withObject "note" $ \n ->
                                        n .: "location"
                                            >>= withObject "location" (\l -> (,,) <$> l .: "file" <*> l .: "statement" <*> l .: "line")
                                    )
                                    notes
                            decodeReport :: String -> Value -> Parser ([(FilePath, Int, Int)], [Value])
                            decodeReport fmt
                                | fmt == "json" = withObject "lint" $ \o -> (,) <$> decodeContext (Object o) <*> o .: "findings"
                                | otherwise = withObject "SARIF" $ \o -> do
                                    [r] <- o .: "runs"
                                    withObject "run" (\v -> (,) <$> (v .: "properties" >>= decodeContext) <*> v .: "results") r
                        forM_ ["json", "sarif"] $ \fmt -> do
                            let inspect options code = do
                                    report <- run fmt options code
                                    either assertFailure pure (eitherDecodeStrict' (BSC.pack report) >>= parseEither (decodeReport fmt))
                            (contexts, findings) <- inspect scoped ExitSuccess
                            assertEqual
                                "file-local errors, in replay order"
                                [(before, 2, 2), (after, 2, 2)]
                                contexts
                            assertEqual "no selected findings" [] findings
                            (remaining, selected) <- inspect ["--only", before] (ExitFailure 1)
                            assertEqual "selected error not duplicated in context" [(after, 2, 2)] remaining
                            assertEqual "one selected error" 1 (length selected)
                            allFiles <- run fmt [] (ExitFailure 1)
                            assertBool "no unselected context" (not ("context_parse_errors" `isInfixOf` allFiles))
        , testCase
            "--only discloses semantic coverage gaps in replay context without changing selected status"
            $ do
                let unknownDML = "UPDATE (t JOIN u USING(id)) SET t.v=1;"
                withCLIInput ("CREATE TABLE t(id INT,v INT);\nCREATE TABLE u(id INT);\n\n  " <> unknownDML) $ \before _ ->
                    withCLIInput "UPDATE t SET v=2;" $ \target _ ->
                        withCLIInput (unknownDML <> "\nSELECT FROM;") $ \after _ -> do
                            let args fmt = [before, target, after, "-d", "mariadb", "--lint", fmt, "--warnings-as-errors"]
                                run fmt options expected = do
                                    (code, out, err) <- runOccamCLI (args fmt ++ options)
                                    assertEqual err expected code
                                    pure out
                                scoped = ["--only", target]
                            (pureCode, pureOut, pureErr) <-
                                runOccamCLI
                                    [before, target, "-d", "mariadb", "--lint", "text", "--only", target, "--warnings-as-errors"]
                            assertEqual pureErr ExitSuccess pureCode
                            assertContains
                                "semantic-only context is incomplete"
                                "Replay context is incomplete for unmodeled statement"
                                pureOut
                            assertBool "no clean claim without parse errors" (not ("No static risks found" `isInfixOf` pureOut))
                            out <- run "text" scoped ExitSuccess
                            assertContains
                                "zero selected risks"
                                "1 reported / 6 replayed: 0 error(s), 0 warning(s), 0 info."
                                out
                            assertContains
                                "context gap before"
                                ( before
                                    ++ ":4:3: Replay context is incomplete for unmodeled statement #3 (data modification effects are not fully modeled)"
                                )
                                out
                            assertContains
                                "context gap after"
                                ( after
                                    ++ ":1:1: Replay context is incomplete for unmodeled statement #1 (data modification effects are not fully modeled)"
                                )
                                out
                            assertContains "parse error also disclosed" ("Replay context is incomplete: " ++ after ++ ":2:") out
                            assertBool "no clean claim" (not ("No static risks found" `isInfixOf` out))
                            selectedText <- run "text" ["--only", before] ExitSuccess
                            assertContains
                                "selected gap uses the same source coordinates"
                                ( before
                                    ++ ":4:3: Static coverage is incomplete for unmodeled statement #3 (data modification effects are not fully modeled)"
                                )
                                selectedText
                            let decodeGaps field = withObject "report properties" $ \o -> do
                                    gaps <- o .: field
                                    mapM
                                        ( withObject "gap" $ \g -> do
                                            (file, statement, line) <-
                                                g .: "location"
                                                    >>= withObject "location" (\l -> (,,) <$> l .: "file" <*> l .: "statement" <*> l .: "line")
                                            reasons <- g .: "reasons"
                                            codes <- mapM (withObject "reason" (.: "code")) reasons
                                            pure (file, statement, line, codes)
                                        )
                                        gaps
                                properties "json" = pure
                                properties _ = withObject "SARIF" $ \o -> do
                                    [r] <- o .: "runs"
                                    withObject "run" (.: "properties") r
                                decode fmt field report =
                                    either assertFailure pure $
                                        eitherDecodeStrict' (BSC.pack report)
                                            >>= parseEither (properties fmt >=> decodeGaps field)
                                expectedBefore = (before, 3 :: Int, 4 :: Int, ["unknown-dml"] :: [String])
                                expectedAfter = (after, 1, 1, ["unknown-dml"])
                            forM_ ["json", "sarif"] $ \fmt -> do
                                report <- run fmt scoped ExitSuccess
                                gaps <- decode fmt "context_unmodeled_details" report
                                assertEqual "context includes prior and subsequent gaps" [expectedBefore, expectedAfter] gaps
                                assertBool "parse error context remains separate" ("context_parse_errors" `isInfixOf` report)
                                assertBool "no selected gap details" (not ("\"unmodeled_details\"" `isInfixOf` report))
                                selected <- run fmt ["--only", before] ExitSuccess
                                selectedGaps <- decode fmt "unmodeled_details" selected
                                remaining <- decode fmt "context_unmodeled_details" selected
                                assertEqual "selected gap separately reported" [expectedBefore] selectedGaps
                                assertEqual "only other gap in context" [expectedAfter] remaining
                                _ <- run fmt ["--only", after] (ExitFailure 1)
                                allFiles <- run fmt [] (ExitFailure 1)
                                assertBool "no context gap in full report" (not ("context_unmodeled_details" `isInfixOf` allFiles))
        , testCase "ordered migration directories and files work naturally with --lint, --only, and --slice" $ do
            tempBase <- getTemporaryDirectory
            (sentinel, h) <- openTempFile tempBase "occam-mig-"
            hClose h
            removeFile sentinel
            let migDir = sentinel ++ "-dir"
                emptyDir = sentinel ++ "-empty"
                f1 = migDir </> "001_init.sql"
                f2 = migDir </> "002_views.sql"
                f3 = migDir </> "003_drop.sql"
            createDirectory migDir
            createDirectory emptyDir
            flip finally (removeDirectoryRecursive migDir >> removeDirectoryRecursive emptyDir) $ do
                BSC.writeFile
                    f1
                    "CREATE TABLE orders (id INT PRIMARY KEY);\nCREATE TABLE audit (id INT);\nDROP TABLE legacy_tmp;\n"
                BSC.writeFile f2 "CREATE VIEW v_orders AS SELECT id FROM orders;\n"
                BSC.writeFile f3 "DROP TABLE orders;\n"
                BSC.writeFile (migDir </> "README.txt") "not sql"
                -- 1. Directory input + --only replays all sorted *.sql files and scopes findings to 003_drop.sql.
                (ltCode, ltOut, ltErr) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--lint", "text", "--only", "003_drop.sql"]
                assertEqual ltErr ExitSuccess ltCode
                assertContains "text lint qualifies target file" (f3 ++ ":1:1: warning [destructive-ddl]") ltOut
                assertContains "detects live view from earlier file" "view public.v_orders" ltOut
                assertContains "counts distinguish reporting from replay" "1 reported / 5 replayed" ltOut
                (jsonCode, jsonReport, jsonErr) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--lint", "json", "--only", "003_drop.sql"]
                assertEqual jsonErr ExitSuccess jsonCode
                assertContains "reported statement count" "\"statements\":1" jsonReport
                assertContains "full replay count" "\"replayed_statements\":5" jsonReport
                assertBool "suppresses legacy finding outside --only" (not ("legacy_tmp" `isInfixOf` ltOut))
                -- Strict exit policy uses the emitted report, not warnings in other migrations.
                forM_ [("002_views.sql", ExitSuccess), ("003_drop.sql", ExitFailure 1)] $ \(file, expected) -> do
                    let args = [migDir, "-d", "postgresql", "--lint", "text", "--only", file]
                    (code, out, err) <- runOccamCLI args
                    (strictCode, strictOut, strictErr) <- runOccamCLI (args ++ ["--warnings-as-errors"])
                    assertEqual err ExitSuccess code
                    assertEqual strictErr expected strictCode
                    assertEqual "identical scoped report" out strictOut
                -- 2. Directory + stdin target in natural order works cleanly for SARIF CI checks.
                (stCode, stOut, stErr) <-
                    runOccamCLIWithStdin
                        [f1, f2, "-", "-d", "postgresql", "--lint", "sarif", "--only", "-"]
                        "DROP TABLE orders;\n"
                assertEqual stErr ExitSuccess stCode
                assertContains "stdin SARIF flags warning" "\"level\":\"warning\"" stOut
                assertContains "stdin SARIF records live view" "public.v_orders" stOut
                assertContains "SARIF includes full replay count" "\"replayed_statements\":5" stOut
                assertContains "stdin SARIF uses stdin URI" "\"uri\":\"stdin:\"" stOut
                assertBool "stdin SARIF excludes legacy_tmp" (not ("legacy_tmp" `isInfixOf` stOut))
                -- 3. Directory input without --only lints all files with per-file SARIF URIs.
                (posCode, posOut, posErr) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--lint", "sarif"]
                assertEqual posErr ExitSuccess posCode
                assertContains "directory SARIF includes 001_init.sql" "001_init.sql" posOut
                assertContains "directory SARIF includes 003_drop.sql" "003_drop.sql" posOut
                -- 4. Directory input with --slice backward and --line FILE:LINE drops unrelated tables.
                (slCode, slOut, slErr) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--slice", "backward", "--line", "002_views.sql:1"]
                assertEqual slErr ExitSuccess slCode
                assertContains "slice keeps source header for f1" ("-- source: " ++ f1) slOut
                assertContains "slice keeps orders definition" "CREATE TABLE orders" slOut
                assertContains "slice keeps v_orders view" "CREATE VIEW v_orders" slOut
                assertBool "slice drops unrelated audit table" (not ("CREATE TABLE audit" `isInfixOf` slOut))
                assertBool "slice excludes later drop file" (not ("DROP TABLE orders" `isInfixOf` slOut))
                -- 4b. DuckDB cross-file macro directory slice keeps macro definition for both backward and forward slices.
                let macroDir = sentinel ++ "-macros"
                createDirectory macroDir
                flip finally (removeDirectoryRecursive macroDir) $ do
                    BS.writeFile (macroDir </> "1.sql") "CREATE MACRO abs(i) AS i * 2;\n"
                    BS.writeFile (macroDir </> "2.sql") "SELECT abs(21);\n"
                    (macBackCode, macBackOut, macBackErr) <-
                        runOccamCLI [macroDir, "-d", "duckdb", "--slice", "backward", "--line", "2.sql:1"]
                    assertEqual macBackErr ExitSuccess macBackCode
                    assertContains "DuckDB backward directory slice keeps macro" "CREATE MACRO abs" macBackOut
                    assertContains "DuckDB backward directory slice keeps call" "SELECT abs(21);" macBackOut
                    (macFwdCode, macFwdOut, macFwdErr) <-
                        runOccamCLI [macroDir, "-d", "duckdb", "--slice", "forward", "--line", "1.sql:1"]
                    assertEqual macFwdErr ExitSuccess macFwdCode
                    assertContains "DuckDB forward directory slice keeps call" "SELECT abs(21);" macFwdOut
                -- 4c. Joining SQLite files without trailing semicolons emits valid executable SQL.
                let openDir = sentinel ++ "-open"
                createDirectory openDir
                flip finally (removeDirectoryRecursive openDir) $ do
                    BS.writeFile (openDir </> "1.sql") "CREATE TABLE t(x)\n"
                    BS.writeFile (openDir </> "2.sql") "INSERT INTO t VALUES (42)\n"
                    BS.writeFile (openDir </> "10.sql") "SELECT * FROM t;\n"
                    (openCode, openOut, openErr) <-
                        runOccamCLI [openDir, "-d", "sqlite", "--slice", "backward", "--line", "10.sql:1"]
                    assertEqual openErr ExitSuccess openCode
                    (lintJoinedCode, lintJoinedOut, lintJoinedErr) <-
                        runOccamCLIWithStdin ["-", "-d", "sqlite", "--lint", "text"] openOut
                    assertEqual lintJoinedErr ExitSuccess lintJoinedCode
                    assertContains "joined SQLite slice lints as 3 valid statements" "(3 statements)" lintJoinedOut
                -- 5. Output collision protection covers files expanded from a directory.
                (colCode, _, colErr) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--lint", "json", "-o", f1]
                assertEqual colErr (ExitFailure 2) colCode
                assertContains
                    "protects expanded directory file from -o clobber"
                    "--out path must differ from the input path"
                    colErr
                -- 6. Clean validation errors for invalid directory / multi-file / --only / --line uses.
                (badDir, _, errDir) <- runOccamCLI [migDir, "-d", "sqlite", "--result-oracle"]
                assertEqual errDir (ExitFailure 2) badDir
                assertContains
                    "rejects directory outside static migration reports"
                    "only supported with --lint, --impact, or --slice"
                    errDir
                (badEmpty, _, errEmpty) <- runOccamCLI [emptyDir, "-d", "postgresql", "--lint", "text"]
                assertEqual errEmpty (ExitFailure 2) badEmpty
                assertContains "rejects empty directory" "contains no .sql files" errEmpty
                (bad1, _, err1) <- runOccamCLI [f1, f2, "-d", "sqlite", "--result-oracle"]
                assertEqual err1 (ExitFailure 2) bad1
                assertContains
                    "rejects multi-file outside static migration reports"
                    "only supported with --lint, --impact, or --slice"
                    err1
                (bad2, _, err2) <-
                    runOccamCLI [f1, "-d", "postgresql", "--slice", "backward", "--object", "orders", "--only", f1]
                assertEqual err2 (ExitFailure 2) bad2
                assertContains "rejects --only outside --lint" "--only requires --lint" err2
                (bad3, _, err3) <- runOccamCLI [migDir, "-d", "postgresql", "--slice", "backward", "--line", "1"]
                assertEqual err3 (ExitFailure 2) bad3
                assertContains "rejects bare --line when slicing directory" "requires FILE:LINE" err3
                (bad4, _, err4) <-
                    runOccamCLI [migDir, "-d", "postgresql", "--lint", "text", "--only", "missing.sql"]
                assertEqual err4 (ExitFailure 2) bad4
                assertContains "rejects unknown --only file" "not found in inputs" err4
                (bad5, _, err5) <-
                    runOccamCLIWithStdin ["-", "-", "-d", "postgresql", "--lint", "text"] "SELECT 1;"
                assertEqual err5 (ExitFailure 2) bad5
                assertContains "rejects duplicate stdin" "at most once" err5
        , testCase "explicit migration file paths never fall back to a basename elsewhere" $ do
            tempBase <- getTemporaryDirectory
            (sentinel, h) <- openTempFile tempBase "occam-explicit-path-"
            hClose h
            removeFile sentinel
            createDirectory sentinel
            flip finally (removeDirectoryRecursive sentinel) $ do
                let target = sentinel </> "target.sql"
                    dashed = sentinel </> "-"
                    inputs = [target, dashed, "-d", "postgresql"]
                    check selector marker = do
                        (lintCode, lintOut, lintErr) <-
                            runOccamCLI (inputs ++ ["--lint", "text", "--only", selector])
                        assertEqual lintErr ExitSuccess lintCode
                        assertContains "lint selected intended file" marker lintOut
                        (sliceCode, sliceOut, sliceErr) <-
                            runOccamCLI (inputs ++ ["--slice", "backward", "--line", selector ++ ":1"])
                        assertEqual sliceErr ExitSuccess sliceCode
                        assertContains "slice selected intended file" marker sliceOut
                BSC.writeFile target "DROP TABLE named_target;\n"
                BSC.writeFile dashed "DROP TABLE dashed_target;\n"
                check "target.sql" "named_target"
                check (sentinel </> "." </> "target.sql") "named_target"
                check dashed "dashed_target"
                forM_ ["." </> "target.sql", "." </> "-"] $ \selector -> do
                    (lintCode, _, lintErr) <-
                        runOccamCLI (inputs ++ ["--lint", "text", "--only", selector])
                    assertEqual lintErr (ExitFailure 2) lintCode
                    assertContains "lint rejects unknown explicit file" "not found in inputs" lintErr
                    (sliceCode, _, sliceErr) <-
                        runOccamCLI (inputs ++ ["--slice", "backward", "--line", selector ++ ":1"])
                    assertEqual sliceErr (ExitFailure 2) sliceCode
                    assertContains "slice rejects unknown explicit file" "not found in inputs" sliceErr
        , testCase "fatal migration parse failures identify the invalid file" $ do
            tempBase <- getTemporaryDirectory
            (sentinel, h) <- openTempFile tempBase "occam-invalid-migration-"
            hClose h
            removeFile sentinel
            createDirectory sentinel
            flip finally (removeDirectoryRecursive sentinel) $ do
                let firstFile = sentinel </> "001_ok.sql"
                    badFile = sentinel </> "002_invalid.sql"
                    finalFile = sentinel </> "003_ok.sql"
                    inputs = [sentinel, "-d", "postgresql"]
                BSC.writeFile firstFile "CREATE TABLE t(x TEXT);\n"
                BS.writeFile badFile (BS.pack [255])
                BSC.writeFile finalFile "SELECT * FROM t;\n"
                forM_ [["--lint", "json"], ["--impact", "json"], ["--slice", "backward", "--line", "003_ok.sql:1"]] $ \action -> do
                    (code, out, err) <- runOccamCLI (inputs ++ action)
                    assertEqual err (ExitFailure 1) code
                    assertEqual "fatal failure does not emit a partial report" "" out
                    assertContains "error names the original invalid migration" badFile err
                    assertContains "existing reason retained" "SQL input is not valid UTF-8" err
                -- Ordinary syntax diagnostics still produce the selected lint report.
                BSC.writeFile badFile "SELECT (;"
                (code, out, err) <- runOccamCLI (inputs ++ ["--lint", "json"])
                assertEqual err (ExitFailure 1) code
                assertContains "syntax error is a structured finding" "parse-error" out
                assertContains "syntax finding retains its file" "002_invalid.sql" out
        , testCase "canonical migration dedup keeps explicit supplied alias selectors" $
            unless (isPathSeparator '\\') $ do
                tempBase <- getTemporaryDirectory
                (sentinel, h) <- openTempFile tempBase "occam-migration-alias-"
                hClose h
                removeFile sentinel
                createDirectory sentinel
                flip finally (removeDirectoryRecursive sentinel) $ do
                    let target = sentinel </> "target.sql"
                        alias = sentinel </> "alias.sql"
                        missing = sentinel </> "not-supplied.sql"
                        check inputs representative selector = do
                            (lintCode, lintOut, lintErr) <-
                                runOccamCLI (inputs ++ ["-d", "postgresql", "--lint", "text", "--only", selector])
                            assertEqual lintErr ExitSuccess lintCode
                            assertContains "one physical migration is replayed" "1 statement:" lintOut
                            assertContains "keeps first representative" representative lintOut
                            (sliceCode, sliceOut, sliceErr) <-
                                runOccamCLI (inputs ++ ["-d", "postgresql", "--slice", "backward", "--line", selector ++ ":1"])
                            assertEqual sliceErr ExitSuccess sliceCode
                            assertEqual "slice contains one copy" "DROP TABLE t;\n" sliceOut
                    BSC.writeFile target "DROP TABLE t;\n"
                    createFileLink target alias
                    createFileLink target missing
                    check [target, alias] target alias
                    check [alias, target] alias target
                    (code, _, err) <-
                        runOccamCLI [target, alias, "-d", "postgresql", "--lint", "text", "--only", missing]
                    assertEqual err (ExitFailure 2) code
                    assertContains "unprovided alias remains absent" "not found in inputs" err
        , testCase "POSIX migration paths keep literal backslashes distinct in lint, slice, and SARIF" $
            unless (isPathSeparator '\\') $ do
                tempBase <- getTemporaryDirectory
                (sentinel, h) <- openTempFile tempBase "occam-migration-paths-"
                hClose h
                removeFile sentinel
                createDirectory sentinel
                flip finally (removeDirectoryRecursive sentinel) $ do
                    let directory = sentinel </> "literal"
                        slashFile = directory </> "target.sql"
                        backslashFile = sentinel </> "literal\\target.sql"
                        inputs = [slashFile, backslashFile, "-d", "postgresql"]
                    createDirectory directory
                    BSC.writeFile slashFile "DROP TABLE nested_target;\n"
                    BSC.writeFile backslashFile "DROP TABLE literal_target;\n"
                    (lintCode, lintOut, lintErr) <-
                        runOccamCLI (inputs ++ ["--lint", "text", "--only", backslashFile])
                    assertEqual lintErr ExitSuccess lintCode
                    assertContains "selects literal path" "literal_target" lintOut
                    assertBool "does not select nested path" (not ("nested_target" `isInfixOf` lintOut))
                    (sliceCode, sliceOut, sliceErr) <-
                        runOccamCLI (inputs ++ ["--slice", "backward", "--line", slashFile ++ ":1"])
                    assertEqual sliceErr ExitSuccess sliceCode
                    assertContains "slice selects nested path" "DROP TABLE nested_target" sliceOut
                    assertBool "slice excludes literal path" (not ("DROP TABLE literal_target" `isInfixOf` sliceOut))
                    (sarifCode, sarifOut, sarifErr) <-
                        runOccamCLI (inputs ++ ["--lint", "sarif"])
                    assertEqual sarifErr ExitSuccess sarifCode
                    assertContains "nested path URI" "literal/target.sql" sarifOut
                    assertContains "literal backslash URI" "literal%5ctarget.sql" sarifOut
        , testCase
            "--lint surfaces transaction-forbidden, invalid-concurrent-refresh, dropped-object-reference, and TRUNCATE CASCADE across files"
            $ do
                tempBase <- getTemporaryDirectory
                (sentinel, h) <- openTempFile tempBase "occam-lint-hardening-"
                hClose h
                removeFile sentinel
                let fixtureRoot = sentinel ++ "-dir"
                    migDir =
                        fixtureRoot
                            </> "workspace"
                            </> "application-platform"
                            </> "customer-service"
                            </> "database"
                            </> "versioned-schema"
                            </> "release-migrations"
                            </> "2026-Q4"
                    f1 = migDir </> "001_schema.sql"
                    f2 = migDir </> "002_changes.sql"
                    f3 = migDir </> "003_risks.sql"
                createDirectoryIfMissing True migDir
                flip finally (removeDirectoryRecursive fixtureRoot) $ do
                    BSC.writeFile
                        f1
                        ( "CREATE TABLE accounts (id INT PRIMARY KEY, legacy_col TEXT);\n"
                            <> "CREATE TABLE invoices (id INT PRIMARY KEY, acct_id INT REFERENCES accounts(id));\n"
                            <> "CREATE MATERIALIZED VIEW mv_inv AS SELECT id FROM invoices WITH NO DATA;\n"
                        )
                    BSC.writeFile
                        f2
                        ( "ALTER TABLE accounts DROP COLUMN legacy_col;\n"
                            <> "BEGIN;\n"
                        )
                    BSC.writeFile
                        f3
                        ( "CREATE INDEX CONCURRENTLY idx_acct ON accounts (id);\n"
                            <> "REFRESH MATERIALIZED VIEW CONCURRENTLY mv_inv;\n"
                            <> "SELECT legacy_col FROM accounts;\n"
                            <> "TRUNCATE accounts CASCADE;\n"
                        )
                    (tCode, tOut, tErr) <-
                        runOccamCLI [migDir, "-d", "postgresql", "--lint", "text", "--only", "003_risks.sql"]
                    assertEqual tErr ExitSuccess tCode
                    assertContains "text lint flags transaction-forbidden" "[transaction-forbidden]" tOut
                    assertContains "text lint cites complete opener file and statement" (f2 ++ ":#2") tOut
                    assertContains "text lint flags invalid-concurrent-refresh" "[invalid-concurrent-refresh]" tOut
                    assertContains "text lint flags dropped-object-reference" "[dropped-object-reference]" tOut
                    assertContains "text lint cites dropped column" "accounts.legacy_col" tOut
                    assertContains "text lint flags TRUNCATE CASCADE table" "table public.invoices" tOut

                    (sCode, sOut, sErr) <-
                        runOccamCLI [migDir, "-d", "postgresql", "--lint", "sarif", "--only", "003_risks.sql"]
                    assertEqual sErr ExitSuccess sCode
                    assertContains "SARIF emits transaction-forbidden" "\"ruleId\":\"transaction-forbidden\"" sOut
                    assertContains
                        "SARIF emits invalid-concurrent-refresh"
                        "\"ruleId\":\"invalid-concurrent-refresh\""
                        sOut
                    assertContains "SARIF emits dropped-object-reference" "\"ruleId\":\"dropped-object-reference\"" sOut
                    assertContains "SARIF emits destructive-ddl" "\"ruleId\":\"destructive-ddl\"" sOut

                    (jCode, jOut, jErr) <-
                        runOccamCLI [migDir, "-d", "postgresql", "--lint", "json", "--only", "003_risks.sql"]
                    assertEqual jErr ExitSuccess jCode
                    assertContains "JSON emits transaction-forbidden" "\"code\":\"transaction-forbidden\"" jOut
                    assertContains
                        "JSON emits invalid-concurrent-refresh"
                        "\"code\":\"invalid-concurrent-refresh\""
                        jOut
                    assertContains "JSON emits dropped-object-reference" "\"code\":\"dropped-object-reference\"" jOut
                    assertContains "JSON emits table dependent kind" "\"kind\":\"table\"" jOut
                    let jsonRelated = withObject "report" $ \report -> do
                            findings <- report .: "findings" :: Parser [Value]
                            concat
                                <$> traverse
                                    ( withObject "finding" $ \finding -> do
                                        rule <- finding .: "code"
                                        refs <- finding .: "related_locations"
                                        traverse
                                            ( withObject "related" $ \ref ->
                                                (,,,,,,) rule
                                                    <$> ref .: "file"
                                                    <*> ref .: "statement"
                                                    <*> ref .: "line"
                                                    <*> ref .: "column"
                                                    <*> ref .: "start_byte"
                                                    <*> ref .: "end_byte"
                                            )
                                            refs
                                    )
                                    findings
                        sarifRelated = withObject "sarif" $ \top -> do
                            runs <- top .: "runs" :: Parser [Value]
                            concat
                                <$> traverse
                                    ( withObject "run" $ \run -> do
                                        results <- run .: "results" :: Parser [Value]
                                        concat
                                            <$> traverse
                                                ( withObject "result" $ \result -> do
                                                    rule <- result .: "ruleId"
                                                    refs <- result .: "relatedLocations"
                                                    traverse
                                                        ( withObject "related" $ \ref -> do
                                                            statement <- ref .: "properties" >>= withObject "properties" (.: "statement")
                                                            location <- ref .: "physicalLocation"
                                                            withObject
                                                                "physicalLocation"
                                                                ( \physical -> do
                                                                    uri <- physical .: "artifactLocation" >>= withObject "artifactLocation" (.: "uri")
                                                                    region <- physical .: "region"
                                                                    withObject
                                                                        "region"
                                                                        ( \r -> do
                                                                            line <- r .: "startLine"
                                                                            col <- r .: "startColumn"
                                                                            start <- r .: "byteOffset"
                                                                            len <- r .: "byteLength"
                                                                            pure (rule, uri, statement, line, col, start, start + len)
                                                                        )
                                                                        region
                                                                )
                                                                location
                                                        )
                                                        refs
                                                )
                                                results
                                    )
                                    runs
                        jsonRefs = eitherDecodeStrict' (BSC.pack jOut) >>= parseEither jsonRelated
                        sarifRefs = eitherDecodeStrict' (BSC.pack sOut) >>= parseEither sarifRelated
                        jsonDecoded :: Either String [(String, FilePath, Int, Int, Int, Int, Int)]
                        jsonDecoded = jsonRefs
                    assertEqual "JSON and SARIF retain identical source coordinates" jsonDecoded sarifRefs
                    case jsonDecoded of
                        Left err -> assertFailure err
                        Right locations -> do
                            assertBool
                                "dropped column origin retains its earlier file and line"
                                ( any
                                    ( \(rule, path, statement, line, col, start, end) ->
                                        rule == "dropped-object-reference"
                                            && path == f2
                                            && statement == 1
                                            && line == 1
                                            && col == 1
                                            && start == 0
                                            && end > start
                                    )
                                    locations
                                )
                            assertBool
                                "transaction opener retains its original second line"
                                ( any
                                    ( \(rule, path, statement, line, col, start, end) ->
                                        rule == "transaction-forbidden"
                                            && path == f2
                                            && statement == 2
                                            && line == 2
                                            && col == 1
                                            && start > 0
                                            && end > start
                                    )
                                    locations
                                )
        , testCase
            "--anonymize alpha-renames via CLI, preserves result oracle, and rejects static inspection flags"
            $ do
                let sql =
                        "CREATE TABLE customer_orders (order_id INT, customer_email TEXT, total_cents INT);\n"
                            <> "INSERT INTO customer_orders (order_id, customer_email, total_cents) VALUES (424242, 'alice@acme.com', 9900);\n"
                            <> "WITH big_orders AS (SELECT o.order_id, o.customer_email FROM customer_orders AS o WHERE o.total_cents > 5000 AND o.customer_email = 'alice@acme.com') "
                            <> "SELECT b.order_id FROM big_orders AS b;\n"
                (code, out, err) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle", "--anonymize"] sql
                assertEqual err ExitSuccess code
                assertBool ("table anonymized: " ++ out) (not ("customer_orders" `isInfixOf` out))
                assertBool ("CTE anonymized: " ++ out) (not ("big_orders" `isInfixOf` out))
                assertBool
                    ("non-output columns anonymized: " ++ out)
                    (not ("customer_email" `isInfixOf` out) && not ("total_cents" `isInfixOf` out))
                assertBool
                    ("string anonymized: " ++ out)
                    (not ("alice@acme.com" `isInfixOf` out) && "'s0'" `isInfixOf` out)
                assertBool ("output column preserved for result oracle: " ++ out) ("order_id" `isInfixOf` out)
                forM_
                    [ ["--lint", "text"]
                    , ["--slice", "backward", "--line", "1"]
                    , ["--dump-deps", "reduced"]
                    , ["--explain-slice", "1:1"]
                    ]
                    \modeFlags -> do
                        (badCode, badOut, badErr) <-
                            runOccamCLIWithStdin (["-", "-d", "sqlite", "--anonymize"] ++ modeFlags) "SELECT 1;"
                        assertEqual badErr (ExitFailure 2) badCode
                        assertEqual "no stdout on flag conflict" "" badOut
                        assertContains "reports --anonymize conflict" "cannot be combined with --anonymize" badErr
        , testCase "--anonymize warns once when replacements are rejected or coverage is skipped" $ do
            let args = ["-", "-d", "sqlite", "--result-oracle", "--anonymize", "--strategy", "audit-only"]
                warning = "Anonymization may be incomplete"
                rejectedSql = "SELECT 'private_value' AS sensitive;"
                skippedSql =
                    "CREATE TABLE t(x TEXT); CREATE TRIGGER tr AFTER INSERT ON t BEGIN INSERT INTO t VALUES ('private_body'); END; INSERT INTO t VALUES ('public_seed'); SELECT count(*) FROM t;"
                acceptedSql = "SELECT count(*) FROM (SELECT 'private_value' AS v) WHERE v='private_value';"
                checkWarning marker out err = do
                    assertContains "unmodified value remains" marker out
                    assertEqual "one warning summary" 1 (length (filter (isInfixOf warning) (lines err)))
                    assertBool "warning does not expose the value" (not (marker `isInfixOf` err))
            (rejectedCode, rejectedOut, rejectedErr) <- runOccamCLIWithStdin args rejectedSql
            assertEqual rejectedErr ExitSuccess rejectedCode
            checkWarning "private_value" rejectedOut rejectedErr
            assertContains "plain summary warning" ("Warning " ++ warning) rejectedErr
            assertBool rejectedErr (not ("WARN [anonymize]" `isInfixOf` rejectedErr))
            (commentsCode, commentsOut, commentsErr) <-
                runOccamCLIWithStdin args "-- private_contact\nSELECT 1;"
            assertEqual commentsErr ExitSuccess commentsCode
            checkWarning "private_contact" commentsOut commentsErr
            assertContains "comment disclosure" "unchanged comments" commentsErr
            (jsonCode, jsonOut, jsonErr) <- runOccamCLIWithStdin (args ++ ["--log-format", "json"]) rejectedSql
            assertEqual jsonErr ExitSuccess jsonCode
            checkWarning "private_value" jsonOut jsonErr
            case filter (isInfixOf warning) (lines jsonErr) of
                [warningLine] -> do
                    assertContains "structured warning severity" "\"level\":\"warn\"" warningLine
                    assertContains "rejected bundle count" "\"rejected_bundles\":1" warningLine
                _ -> assertFailure "expected exactly one structured anonymization warning"
            (skippedCode, skippedOut, skippedErr) <-
                runOccamCLIWithStdin (args ++ ["--log-format", "json"]) skippedSql
            assertEqual skippedErr ExitSuccess skippedCode
            checkWarning "private_body" skippedOut skippedErr
            assertContains "skipped string count" "\"skipped_string_literals\":1" skippedErr
            assertContains "skipped identifier phases" "\"skipped_identifier_phases\":true" skippedErr
            assertContains "no rejected bundles" "\"rejected_bundles\":0" skippedErr
            (acceptedCode, acceptedOut, acceptedErr) <- runOccamCLIWithStdin args acceptedSql
            assertEqual acceptedErr ExitSuccess acceptedCode
            assertBool
                "accepted string replaced"
                ("'s0'" `isInfixOf` acceptedOut && not ("private_value" `isInfixOf` acceptedOut))
            assertBool "no incomplete warning for accepted coverage" (not (warning `isInfixOf` acceptedErr))
            (literalCode, _, literalErr) <-
                runOccamCLIWithStdin args "SELECT count(*) FROM (SELECT '-- no comment' AS v);"
            assertEqual literalErr ExitSuccess literalCode
            assertBool literalErr (not ("unchanged comments" `isInfixOf` literalErr))
            (quietCode, quietOut, quietErr) <- runOccamCLIWithStdin (args ++ ["--quiet"]) rejectedSql
            assertEqual quietErr ExitSuccess quietCode
            assertContains "quiet still returns verified SQL" "private_value" quietOut
            assertBool "quiet suppresses warning" (not (warning `isInfixOf` quietErr))
        , testCase "--anonymize commits oracle-verified output even when longer than reduced SQL" $ do
            let shortSql = "CREATE TABLE u(i INT); SELECT i FROM u;\n"
            (code, out, err) <-
                runOccamCLIWithStdin
                    [ "-"
                    , "-d"
                    , "sqlite"
                    , "-c"
                    , "awk '/CREATE TABLE/ {c=1} /SELECT/ {s=1} END {exit !(c && s)}'"
                    , "--anonymize"
                    ]
                    shortSql
            assertEqual err ExitSuccess code
            assertBool
                ("short identifiers replaced with canonical names even when output grows: " ++ out)
                (not (" u(" `isInfixOf` out) && "t0" `isInfixOf` out && "c0" `isInfixOf` out)
        , testCase
            "--anonymize preserves catalog columns, 3-part refs, named windows, fixed points, and budget checkpoints"
            $ do
                -- 1. Named WINDOW literals anonymized cleanly via SQLite result oracle with zero skipped coverage.
                let winSql =
                        "SELECT row_number() OVER w AS n\nWINDOW w AS (PARTITION BY 'alice@example.org' ORDER BY 987654);\n"
                (winCode, winOut, winErr) <-
                    runOccamCLIWithStdin
                        ["-", "-d", "sqlite", "--result-oracle", "--anonymize", "--log-format", "json"]
                        winSql
                assertEqual winErr ExitSuccess winCode
                assertBool
                    ("named window string anonymized: " ++ winOut)
                    ("'s0'" `isInfixOf` winOut && not ("alice@example.org" `isInfixOf` winOut))
                assertBool
                    ("named window number anonymized: " ++ winOut)
                    ("ORDER BY 10" `isInfixOf` winOut && not ("987654" `isInfixOf` winOut))
                assertBool
                    ("JSON logs zero skipped literals: " ++ winErr)
                    ( "\"skipped_string_literals\":0" `isInfixOf` winErr
                        && "\"skipped_number_literals\":0" `isInfixOf` winErr
                    )
                assertBool
                    ("JSON logs anonymize_completed true: " ++ winErr)
                    ("\"anonymize_completed\":true" `isInfixOf` winErr)

                -- 2. System catalog qualifier sqlite_schema.name is never rewritten while private_users.name is renamed.
                let sysSql =
                        "CREATE TABLE private_users(name TEXT);\nSELECT count(*) AS n FROM private_users, sqlite_schema WHERE sqlite_schema.name IS NOT NULL;\n"
                withCLIInput "" $ \tracePath _ -> do
                    (sysCode, sysOut, sysErr) <-
                        runOccamCLIWithStdin
                            ["-", "-d", "sqlite", "--result-oracle", "--anonymize", "--trace-out", tracePath]
                            sysSql
                    assertEqual sysErr ExitSuccess sysCode
                    assertEqual
                        "private_users renamed while sqlite_schema.name stays intact"
                        "CREATE TABLE t0(c0 TEXT);\nSELECT count(*) AS n FROM t0, sqlite_schema WHERE sqlite_schema.name IS NOT NULL;\n"
                        sysOut
                    traceBytes <- BS.readFile tracePath
                    assertBool
                        "trace never attempts sqlite_schema.c0"
                        (not ("sqlite_schema.c0" `BS.isInfixOf` traceBytes))

                -- 3. Three-part column ref and qualified table name reach an immediate fixed point.
                let qualSql =
                        "CREATE TABLE main.people(customer_id INT);\nSELECT count(main.people.customer_id) AS n FROM main.people;\n"
                (qCode1, qOut1, qErr1) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle", "--anonymize", "--quiet"] qualSql
                assertEqual qErr1 ExitSuccess qCode1
                assertEqual
                    "3-part column reference renamed consistently"
                    "CREATE TABLE main.t0(c0 INT);\nSELECT count(main.t0.c0) AS n FROM main.t0;\n"
                    qOut1
                (qCode2, qOut2, qErr2) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle", "--anonymize", "--quiet"] qOut1
                assertEqual qErr2 ExitSuccess qCode2
                assertEqual "second pass on qualified names is a fixed point" qOut1 qOut2

                -- 4. Equal-length verified rename survives budget exhaustion (exit 124) and exposes anonymize_completed=false.
                let hrSql = "CREATE TABLE hr(id INT); SELECT count(*) AS n FROM hr;\n"
                withCLIInput "" $ \statsPath _ -> do
                    (hrCode, hrOut, hrErr) <-
                        runOccamCLIWithStdin
                            [ "-"
                            , "-d"
                            , "sqlite"
                            , "--result-oracle"
                            , "--anonymize"
                            , "--strategy"
                            , "exact"
                            , "--max-oracle-executions"
                            , "5"
                            , "--stats"
                            , statsPath
                            ]
                            hrSql
                    assertEqual hrErr (ExitFailure 124) hrCode
                    assertEqual
                        "verified equal-length table rename retained on budget exhaustion"
                        "CREATE TABLE t0(id INT); SELECT count(*) AS n FROM t0;\n"
                        hrOut
                    assertBool
                        ("stderr marks anonymization incomplete: " ++ hrErr)
                        ("anonymization incomplete" `isInfixOf` hrErr)
                    encoded <- BS.readFile statsPath
                    case eitherDecodeStrict' encoded of
                        Left failure -> assertFailure failure
                        Right parsedStats ->
                            assertEqual
                                "stats marks anonymizeCompleted False"
                                False
                                (anonymizeCompleted (cliMetrics parsedStats))
        ]
    where
        success args sql = do
            (code, out, err) <- runOccamCLIWithStdin args sql
            assertEqual err ExitSuccess code
            assertEqual "diagnostic stderr is empty" "" err
            pure out

tests :: TestTree
tests =
    testGroup
        "CLI predicate contract"
        [ traceCliTests
        , testCase "reject blank oracle and reset commands after merging configuration" $
            withCLIInput "SELECT 1;" $ \input output ->
                withCLIInput "{\"oracle\":\"  \"}" $ \config _ -> do
                    let args = [input, "-d", "sqlite"]
                    forM_
                        [ ("--oracle", ["--oracle", ""])
                        , ("--oracle", ["-c", " \t\n"])
                        , ("--oracle", ["--config", config])
                        , ("--reset", ["-c", "true", "--reset", "  "])
                        ]
                        \(flag, options) -> do
                            (code, out, err) <- runOccamCLI (args ++ ["--in-place", "--trace-out", output] ++ options)
                            assertEqual err (ExitFailure 2, "") (code, out)
                            assertContains "name the blank command" flag err
                    assertEqual "no trace started" False =<< doesFileExist output
                    assertEqual "no backup created" False =<< doesFileExist (input ++ ".bak")
                    assertEqual "input untouched" "SELECT 1;" =<< BS.readFile input
                    (ok, sql, logs) <- runOccamCLI (args ++ ["--config", config, "-c", "true"])
                    assertEqual logs (ExitSuccess, "") (ok, sql)
        , testCase "dependency reports support --out, stdout and input collision checks" $
            withCLIInput "CREATE TABLE t(x); SELECT * FROM t;" $ \input output ->
                forM_ [["--explain-slice", "2:1"], ["--dump-deps", "reduced", "--root", "2"]] \mode -> do
                    let args = [input, "-d", "sqlite"] ++ mode
                    (code, reference, err) <- runOccamCLI args
                    assertEqual err ExitSuccess code
                    assertBool "report is nonempty" (not (null reference))
                    assertEqual "explicit stdout" (ExitSuccess, reference, "") =<< runOccamCLI (args ++ ["-o", "-"])
                    assertEqual "report written to file" (ExitSuccess, "", "")
                        =<< runOccamCLI (args ++ ["--out", output])
                    assertEqual "same bytes" (TE.encodeUtf8 (T.pack reference)) =<< BS.readFile output
                    (collision, _, msg) <-
                        runOccamCLI (args ++ ["-o", takeDirectory input </> "." </> takeFileName input])
                    assertEqual msg (ExitFailure 2) collision
                    assertEqual "input preserved" "CREATE TABLE t(x); SELECT * FROM t;" =<< BS.readFile input
        , testCase "initial predicate rejection reports bounded stderr and exit code" $ do
            (code, _, err) <-
                runOccamCLIWithStdin ["-", "-d", "sqlite", "-c", "printf 'bad setup' >&2; exit 37"] "SELECT 1;"
            assertEqual err (ExitFailure 1) code
            assertContains "predicate status" "exited with code 37" err
            assertContains "predicate stderr" "bad setup" err
            (localizedCode, _, localizedErr) <-
                runOccamCLIWithStdin
                    ["-", "-d", "sqlite", "-c", "printf '中文\\nnext\\tfield\\r\\033[31m' >&2; exit 37"]
                    "SELECT 1;"
            assertEqual localizedErr (ExitFailure 1) localizedCode
            assertContains "readable whitespace escapes and Unicode" "中文\\nnext\\tfield\\r" localizedErr
            assertContains "escaped ANSI escape" "\\u{1b}[31m" localizedErr
            assertBool "raw control in diagnostic" ('\ESC' `notElem` localizedErr)
            (resetCode, _, resetErr) <-
                runOccamCLIWithStdin
                    ["-", "-d", "sqlite", "-c", "true", "--reset", "printf 'bad reset' >&2; exit 41"]
                    "SELECT 1;"
            assertEqual resetErr (ExitFailure 1) resetCode
            assertContains "reset status" "Reset command exited with code 41" resetErr
            assertContains "reset stderr" "bad reset" resetErr
            forM_ [("Oracle", ["-c", "sleep 2"]), ("Reset", ["-c", "true", "--reset", "sleep 2"])] \(label, flags) -> do
                (timeoutCode, _, timeoutErr) <-
                    runOccamCLIWithStdin (["-", "-d", "sqlite", "--timeout", "0.2"] ++ flags) "SELECT 1;"
                assertEqual timeoutErr (ExitFailure 1) timeoutCode
                assertContains
                    "timeout and configured limit"
                    (label ++ " command timed out (limit 0.2s)")
                    timeoutErr
            (largeCode, _, largeErr) <-
                runOccamCLIWithStdin
                    ["-", "-d", "sqlite", "-c", "awk 'BEGIN { for(i=0;i<100000;i++) printf \"x\" }' >&2; exit 37"]
                    "SELECT 1;"
            assertEqual largeErr (ExitFailure 1) largeCode
            assertContains "bounded stderr" "stderr limited to 4096 bytes" largeErr
            assertBool "diagnostic exceeds bound" (length largeErr < 5000)
        , testCase "CLI refuses rejected or signaled initial predicates" $
            mapM_
                ( \extra ->
                    mapM_
                        ( \command -> withCLIInput "SELECT 1;" $ \input outFile -> do
                            (code, _, _) <-
                                runOccamCLI
                                    ([input, "--dialect", "sqlite", "--oracle", command, "--out", outFile, "--quiet"] ++ extra)
                            assertBool ("Noninteresting input was accepted: " ++ command) (code /= ExitSuccess)
                            exists <- doesFileExist outFile
                            assertBool "Reduction started before the initial predicate accepted" (not exists)
                        )
                        ["false", "exit 139", "kill -TERM $$"]
                )
                [[], ["--strategy", "ddmin-only"]]
        , testCase "CLI shrinks SQL while preserving the supplied predicate" $ do
            let initialSQL =
                    BSC.unlines
                        [ "CREATE TABLE t1 (a INT, b TEXT);"
                        , "CREATE TABLE t2 (c INT);"
                        , "INSERT INTO t1 VALUES (1, 'x');"
                        , "CREATE INDEX i1 ON t1 (a);"
                        , "SELECT * FROM t1 WHERE a > 0 AND 1 = 1 ORDER BY a LIMIT 1;"
                        ]
                predicate =
                    "awk '/WHERE a > 0/ { a = 1 } "
                        ++ "/CREATE TABLE t1/ { b = 1 } "
                        ++ "/INSERT INTO t1/ { c = 1 } "
                        ++ "END { exit !(a && b && c) }'"
            mapM_
                ( \extra -> withCLIInput initialSQL $ \input outFile -> do
                    (code, _, err) <-
                        runOccamCLI
                            ([input, "--dialect", "sqlite", "--oracle", predicate, "--out", outFile, "--quiet"] ++ extra)
                    assertEqual ("Reduction failed: " ++ err) ExitSuccess code
                    reduced <- BSC.readFile outFile
                    (verified, _, _) <- readCreateProcessWithExitCode (shell predicate) (BSC.unpack reduced)
                    assertEqual "Reduced SQL lost the target property" ExitSuccess verified
                    assertBool "No SQL reduction occurred" (BS.length reduced < BS.length initialSQL)
                )
                [[], ["--strategy", "ddmin-only"]]
        , testCase "exact strategy finds the minimum byte subset for a non-monotone predicate" $
            withCLIInput "-- preamble\nSELECT 'anchor';\nSELECT 'left';\nSELECT 'right';\n" $ \input outFile ->
                withCLIInput "" $ \statsFile _ -> do
                    let predicate = "awk '/anchor/ { a=1 } /left/ { l=1 } /right/ { r=1 } END { exit !(a && l==r) }'"
                        args =
                            [ input
                            , "-d"
                            , "sqlite"
                            , "-c"
                            , predicate
                            , "--strategy"
                            , "exact"
                            , "--out"
                            , outFile
                            , "--stats"
                            , statsFile
                            , "--quiet"
                            ]
                        checkStats expectedClaim expectedBounds = do
                            stats <- eitherDecodeStrict' <$> BS.readFile statsFile
                            case stats of
                                Left err -> assertFailure err
                                Right session -> do
                                    assertEqual "minimality claim" expectedClaim (cliMetrics session).minimalityClaim
                                    assertEqual
                                        "statement deletion byte bounds"
                                        (Just expectedBounds)
                                        (cliMetrics session).statementDeletionBounds
                    (limited, _, limitedErr) <- runOccamCLI (args ++ ["--max-oracle-executions", "2"])
                    assertEqual limitedErr (ExitFailure 124) limited
                    seed <- BS.readFile input
                    assertEqual "execution limit preserves the accepted seed" seed =<< BS.readFile outFile
                    checkStats
                        MinimalityNotEstablished
                        (StatementDeletionBounds (BS.length "-- preamble\nSELECT 'left';\n") (BS.length seed))
                    (complete, _, completeErr) <- runOccamCLI args
                    assertEqual completeErr ExitSuccess complete
                    let optimum = "-- preamble\nSELECT 'anchor';\n"
                    assertEqual "joint deletion reaches the minimum" optimum =<< BS.readFile outFile
                    checkStats
                        OriginalStatementDeletionOptimal
                        (StatementDeletionBounds (BS.length optimum) (BS.length optimum))
        , testCase "exact statement deletion probes each interleaved extent subsequence once" $ do
            let copy = "SELECT 1;\n"
                separator = "SELECT 2 AS deliberately_long_separator;\n\n"
                sql = BS.intercalate separator (replicate 4 copy)
                extents = [copy, "SELECT 22;\n", copy, "SELECT 333;\n", "SELECT 22;\n", copy]
                mixed = BS.concat extents
                distinctSubsets = Set.size (Set.fromList (map BS.concat (subsequences extents))) - 1
                cases =
                    [ (sql, "test \"$(grep -c '^SELECT 1;$')\" -eq 4", BS.concat (replicate 4 copy), 5)
                    , (mixed, "test \"$(wc -l)\" -eq 6", mixed, distinctSubsets)
                    ]
            forM_ cases $ \(source, predicate, expected, probes) ->
                withCLIInput source $ \input outFile -> do
                    (code, stdout, stderr) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "--oracle"
                            , predicate
                            , "--strategy"
                            , "exact"
                            , "--out"
                            , outFile
                            , "--log-level"
                            , "info"
                            , "--log-format"
                            , "json"
                            ]
                    assertEqual stderr ExitSuccess code
                    assertEqual "the exact output matches exhaustive search" expected =<< BS.readFile outFile
                    assertBool
                        ("expected " ++ show probes ++ " distinct probes, got " ++ stdout ++ stderr)
                        (("\"probes\":" ++ show probes ++ ",") `isInfixOf` (stdout ++ stderr))
        , testCase "budgeted exact rewrites retain useful accepted edits without claiming optimality" $ do
            let sql =
                    BSC.unlines
                        [ "CREATE TABLE sales(region TEXT, amount INT);"
                        , "INSERT INTO sales VALUES ('East', 10);"
                        , "INSERT INTO sales VALUES ('West', 20);"
                        , "SELECT region, SUM(amount) AS total FROM sales GROUP BY region ORDER BY region;"
                        ]
            withCLIInput sql $ \input output -> withCLIInput "" $ \statsFile _ -> do
                (code, _, err) <-
                    runOccamCLI
                        [ input
                        , "-d"
                        , "sqlite"
                        , "--result-oracle"
                        , "--strategy"
                        , "exact"
                        , "--scope"
                        , "syntax"
                        , "--max-oracle-executions"
                        , "40"
                        , "--out"
                        , output
                        , "--stats"
                        , statsFile
                        , "--quiet"
                        ]
                assertEqual err (ExitFailure 124) code
                saved <- BS.readFile output
                assertBool "saved a shorter incumbent" (BS.length saved < BS.length sql)
                contract <- generateSqliteContractTimeout 1000000 sql >>= either (assertFailure . show) pure
                assertEqual "preserved query result" OracleAccepted
                    =<< sqliteContractOracleTimeout 1000000 contract saved
                stats <- eitherDecodeStrict' <$> BS.readFile statsFile
                case stats of
                    Left problem -> assertFailure problem
                    Right session -> do
                        assertEqual "interrupted" EvaluationExecutionBudget (cliStatus session)
                        assertEqual "not proved" MinimalityNotEstablished (cliMetrics session).minimalityClaim
        , testCase "exact rewrite search crosses rejected intermediate snapshots" $
            withCLIInput "SELECT 12345, 67890;" $ \input outFile ->
                withCLIInput "" $ \statsFile _ -> do
                    let predicate = "sql=$(cat); [ \"$sql\" = 'SELECT 12345, 67890;' ] || [ \"$sql\" = 'SELECT 0, 1;' ]"
                    (code, _, err) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "-c"
                            , predicate
                            , "--strategy"
                            , "exact"
                            , "--scope"
                            , "syntax"
                            , "--out"
                            , outFile
                            , "--stats"
                            , statsFile
                            , "--quiet"
                            ]
                    assertEqual err ExitSuccess code
                    assertEqual "both exact-span edits reach the accepted minimum" "SELECT 0, 1;"
                        =<< BS.readFile outFile
                    stats <- eitherDecodeStrict' <$> BS.readFile statsFile
                    case stats of
                        Left problem -> assertFailure problem
                        Right session -> do
                            assertEqual "rewrite proof" ReachableRewriteOptimal (cliMetrics session).minimalityClaim
                            assertEqual
                                "statement deletion bounds do not describe rewrites"
                                Nothing
                                (cliMetrics session).statementDeletionBounds
        , testCase "native exact reduction keeps required schema and data"
            $ withCLIInput
                "CREATE TABLE t(v INT);\nINSERT INTO t VALUES (2);\nCREATE TABLE spare(x INT);\nSELECT sum(v) AS total FROM t;\n"
            $ \input outFile -> do
                (code, _, err) <-
                    runOccamCLI
                        [input, "-d", "sqlite", "--result-oracle", "--strategy", "exact", "--out", outFile, "--quiet"]
                assertEqual err ExitSuccess code
                assertEqual
                    "SQLite result preserved"
                    "CREATE TABLE t(v INT);\nINSERT INTO t VALUES (2);\nSELECT sum(v) AS total FROM t;\n"
                    =<< BS.readFile outFile
        , testCase "native prefix trace finds an earlier match before intervening rejections" $ do
            let first = "SELECT 1 AS answer;\n"
                sql = first <> "SELECT 0 AS answer;\nSELECT 2 AS answer;\nSELECT            1 AS answer;\n"
            withCLIInput sql $ \input outFile -> do
                (code, _, stderr) <-
                    runOccamCLI [input, "-d", "sqlite", "--result-oracle", "--out", outFile, "--quiet"]
                assertEqual stderr ExitSuccess code
                assertEqual "the earliest matching prefix survives" first =<< BS.readFile outFile
        , testCase "SQLite exact search reuses a byte-aligned preflight rejection" $ do
            let prefix = "SELECT 2 + 2 AS answer; -- rejected prefix\n"
                target = "SELECT" <> BS.replicate 64 32 <> "42 AS answer;\n"
            withCLIInput (prefix <> target) $ \input outFile -> do
                (code, stdout, stderr) <- runNativeExact "sqlite" input outFile
                assertEqual stderr ExitSuccess code
                assertEqual "the later query matches" target =<< BS.readFile outFile
                assertBool
                    "the preflight rejects the complete padded prefix"
                    ("\"preflight_prefix_certificate_coverage\":1" `isInfixOf` (stdout ++ stderr))
        , testCase "native exact search discards mismatching literal result regions" $ do
            let match = "SELECT          42 AS answer;\n"
                sql =
                    "SELECT 0 AS answer;\nSELECT '42' AS answer;\nSELECT 42 AS other;\n"
                        <> match
                        <> "SELECT                            42 AS answer;\n"
            forM_ ["sqlite", "duckdb"] $ \dialect ->
                withCLIInput sql $ \input outFile -> do
                    (code, stdout, stderr) <- runNativeExact dialect input outFile
                    assertEqual stderr ExitSuccess code
                    assertEqual "the shortest matching literal query survives" match =<< BS.readFile outFile
                    assertBool
                        "only the two matching regions remain, with one oracle probe"
                        ( "\"result_projection_regions\":2" `isInfixOf` (stdout ++ stderr)
                            && "\"probes\":1," `isInfixOf` (stdout ++ stderr)
                        )
        , testCase "SQLite savepoint certificates preserve alternate same-name openers" $ do
            let create = "CREATE TABLE t(v INT);\n"
                insert = "INSERT INTO t VALUES (1);\n"
                longOpener = "SAVEPOINT" <> BS.replicate 64 32 <> "\"MiXeD\";\n"
                shortOpener = "SAVEPOINT mixed;\n"
                update = "UPDATE t SET v = 2;\n"
                rollback = "ROLLBACK TO \"MIXED\";\n"
                release = "RELEASE mixed;\n"
                query = "SELECT v, total_changes() AS changed FROM t;\n"
                extents = [create, insert, longOpener, shortOpener, update, rollback, release, query]
                sql = BS.concat extents
                expected = BS.concat [create, insert, shortOpener, update, rollback, query]
                micros = 2000000
            contract <- generateSqliteContractTimeout micros sql >>= either (assertFailure . show) pure
            accepted <-
                filterM
                    (fmap (== OracleAccepted) . sqliteContractOracleTimeout micros contract)
                    (map BS.concat (subsequences extents))
            case map BS.length accepted of
                [] -> assertFailure "no accepted candidate"
                len : lens ->
                    assertEqual "weighted exhaustive optimum" (BS.length expected) (foldl' min len lens)
            withCLIInput sql $ \input outFile -> do
                (code, stdout, stderr) <- runNativeExact "sqlite" input outFile
                assertEqual stderr ExitSuccess code
                assertEqual "search retains the shorter opener and preserves both result columns" expected
                    =<< BS.readFile outFile
                assertBool
                    "a native savepoint rejection excluded alternate masks"
                    ( "\"transaction_certificate_coverage\":" `isInfixOf` (stdout ++ stderr)
                        && not ("\"transaction_certificate_coverage\":0," `isInfixOf` (stdout ++ stderr))
                    )
        , testCase "native reduction can delete a table sharing a catalog relation's base name" $
            forM_ ["full", "exact"] $ \strategy ->
                withCLIInput
                    "CREATE TABLE tables(x INT);\nCREATE TABLE wanted(x INT);\nSELECT EXISTS (SELECT 1 FROM information_schema.tables WHERE table_name = 'wanted') AS found;\n"
                    $ \input outFile -> do
                        (code, _, err) <-
                            runOccamCLI
                                [input, "-d", "duckdb", "--result-oracle", "--strategy", strategy, "--out", outFile, "--quiet"]
                        assertEqual err ExitSuccess code
                        assertEqual
                            "the catalog relation can resolve without the same-name table"
                            "CREATE TABLE wanted(x INT);\nSELECT EXISTS (SELECT 1 FROM information_schema.tables WHERE table_name = 'wanted') AS found;\n"
                            =<< BS.readFile outFile
        , testCase "native exact search generalizes a missing-table failure across unrelated definitions" $ do
            let spare i = BSC.pack ("CREATE TABLE spare_" ++ show (i :: Int) ++ "(v INT);\n")
                creator = "CREATE TABLE" <> BS.replicate 256 32 <> "wanted(v INT);\n"
                query = "SELECT count(*) AS answer FROM wanted;\n"
            forM_ ["sqlite", "duckdb"] $ \dialect ->
                withCLIInput (BS.concat (map spare [1 .. 6]) <> creator <> query <> "DROP TABLE spare_1;\n") $ \input outFile -> do
                    (code, stdout, stderr) <- runNativeExact dialect input outFile
                    assertEqual stderr ExitSuccess code
                    assertEqual "only the required table and query survive" (creator <> query) =<< BS.readFile outFile
                    assertBool
                        "one width-two certificate excludes every mask missing the creator"
                        ( "\"missing_relation_certificate_coverage\":1" `isInfixOf` (stdout ++ stderr)
                            && "\"certificate_widths\":[2]" `isInfixOf` (stdout ++ stderr)
                        )
        , testCase "missing-table certificates leave alternate catalog changes eligible" $ do
            let creator = "CREATE TABLE" <> BS.replicate 256 32 <> "wanted(v INT);\n"
                renamePath = "CREATE TABLE source(v INT);\nALTER TABLE source RENAME TO wanted;\n"
                query = "SELECT count(*) AS answer FROM wanted;\n"
            forM_ ["sqlite", "duckdb"] $ \dialect ->
                withCLIInput (creator <> "DROP TABLE wanted;\n" <> renamePath <> query) $ \input outFile -> do
                    (code, stdout, stderr) <- runNativeExact dialect input outFile
                    assertEqual stderr ExitSuccess code
                    assertEqual "renaming is a cheaper way to create the table" (renamePath <> query)
                        =<< BS.readFile outFile
                    assertBool
                        "the missing-table witness was used"
                        ("\"missing_relation_certificate_coverage\":1" `isInfixOf` (stdout ++ stderr))
        , testCase "native exact search compares the result of each independent table" $ do
            let creator = "CREATE TABLE first_table(v INT);\n"
                insert = "INSERT INTO first_table VALUES (7);\n"
                query = "SELECT sum(v) AS answer FROM first_table;\n"
                sql =
                    creator
                        <> "INSERT INTO first_table VALUES (4);\nINSERT INTO first_table VALUES (3);\n"
                        <> insert
                        <> query
                        <> "INSERT INTO first_table VALUES (99);\n"
                        <> "CREATE TABLE"
                        <> BS.replicate 256 32
                        <> "second_table(v INT);\n"
                        <> "INSERT INTO second_table VALUES (7);\n"
                        <> "SELECT sum(v) AS answer FROM second_table;\n"
            forM_ ["sqlite", "duckdb"] $ \dialect ->
                withCLIInput sql $ \input outFile -> do
                    (code, stdout, stderr) <- runNativeExact dialect input outFile
                    assertEqual stderr ExitSuccess code
                    assertEqual
                        "the earlier matching query needs just one preceding insert"
                        (creator <> insert <> query)
                        =<< BS.readFile outFile
                    assertBool
                        "both table queries have local and catalog regions"
                        ("\"result_projection_regions\":4" `isInfixOf` (stdout ++ stderr))
        , testCase "native result projection searches the catalog fallback with unrelated writes" $ do
            let unrelated = "CREATE TABLE loose(v INT);\n"
                creator = "CREATE TABLE" <> BS.replicate 256 32 <> "pg_tables(v INT);\n"
                query = "SELECT count(*) AS answer FROM pg_tables;\n"
                sql = unrelated <> creator <> "INSERT INTO pg_tables VALUES (1);\n" <> query
            withCLIInput sql $ \input outFile -> do
                (code, stdout, stderr) <- runNativeExact "duckdb" input outFile
                assertEqual stderr ExitSuccess code
                assertEqual "the visible catalog relation counts the unrelated table" (unrelated <> query)
                    =<< BS.readFile outFile
                assertBool
                    "the catalog fallback remained in the projected domain"
                    ("\"result_projection_regions\":2" `isInfixOf` (stdout ++ stderr))
        , testCase "text summary reports actual deltas and the whole session's oracle attempts" $
            withCLIInput "" $ \statsFile _ -> do
                let run flags input expected label = do
                        (code, sql, err) <-
                            runOccamCLIWithStdin (["-", "-d", "sqlite", "--result-oracle", "--stats", statsFile] ++ flags) input
                        assertEqual err (ExitSuccess, expected) (code, sql)
                        assertBool err (not ("1 stmts" `isInfixOf` err))
                        assertBool
                            err
                            (label `isInfixOf` err && "→ stdout" `isInfixOf` err && not ("-0.0%" `isInfixOf` err))
                        encoded <- BS.readFile statsFile
                        case eitherDecodeStrict' encoded of
                            Left failure -> assertFailure failure
                            Right stats -> assertBool err ((" (" ++ show (cliAttempts stats) ++ " oracle attempts") `isInfixOf` err)
                run [] "SELECT 1;" "SELECT 1;" "Unchanged 1 stmt · 9 B"
                run ["--scope", "syntax"] "SELECT 1 WHERE 1 = 1;" "SELECT 1;" "Reduced 1 stmt · 21 B → 9 B"
                run
                    ["--anonymize"]
                    "CREATE TABLE x(y); SELECT count(*) AS n FROM x;\n"
                    "CREATE TABLE t0(c0); SELECT count(*) AS n FROM t0;\n"
                    "Replaced 2 stmts · 48 B → 51 B (+3 B)"
                run
                    ["--anonymize"]
                    "CREATE TABLE hr(id INT); SELECT count(*) AS n FROM hr;\n"
                    "CREATE TABLE t0(c0 INT); SELECT count(*) AS n FROM t0;\n"
                    "Replaced 2 stmts · 55 B"
        , testCase "stderr barrier and stall diagnostics pinpoint global fences and actionable flags" $ do
            -- 1. Large single statement stalled in statement-only mode suggests --scope syntax.
            let fatStmt = "SELECT 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20;"
            (code1, out1, err1) <-
                runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle"] fatStmt
            assertEqual err1 (ExitSuccess, fatStmt) (code1, out1)
            assertBool err1 ("Hint try --scope syntax" `isInfixOf` err1)
            -- --quiet suppresses stall notes cleanly.
            (codeQ, outQ, errQ) <-
                runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle", "--quiet"] fatStmt
            assertEqual errQ (ExitSuccess, fatStmt) (codeQ, outQ)
            assertEqual "quiet mode emits no stderr notes" "" errQ
            -- 2. Conservative global fence reports statement ID, line number, BarrierReason, and --explain-slice.
            let fencedSQL =
                    "CREATE TABLE t(x INT);\n"
                        <> "\n"
                        <> "SELECT * FROM generate_series(1, 5);\n"
                        <> "SELECT 1;\n"
                keepAll =
                    "awk 'BEGIN{a=b=c=0} /CREATE TABLE t/{a=1} /generate_series/{b=1} /SELECT 1/{c=1} END{exit !(a&&b&&c)}'"
            (code2, out2, err2) <-
                runOccamCLIWithStdin ["-", "-d", "mysql", "-c", keepAll] fencedSQL
            assertEqual err2 (ExitSuccess, fencedSQL) (code2, out2)
            assertBool
                err2
                ("Barrier global fence in reduced SQL at #2 (line 3): SyntaxErrorBarrier" `isInfixOf` err2)
            assertBool
                err2
                ("verify --dialect mysql or SQL syntax at line 3 of the reduced SQL" `isInfixOf` err2)
            assertBool err2 ("--explain-slice 3:2" `isInfixOf` err2)
            -- --log-format json keeps stderr machine-readable without text Barrier/Hint banners.
            (codeJ, outJ, errJ) <-
                runOccamCLIWithStdin ["-", "-d", "mysql", "--log-format", "json", "-c", keepAll] fencedSQL
            assertEqual errJ (ExitSuccess, fencedSQL) (codeJ, outJ)
            assertBool errJ (not ("Barrier global fence" `isInfixOf` errJ))
            assertBool errJ (not ("Hint " `isInfixOf` errJ))
            -- Strategies without --unrestricted support never suggest removing --no-unrestricted.
            let stratFenceSQL = "SELECT * FROM generate_series(1,5);\nSELECT 1;\n"
                keepBoth = "awk '/generate_series/ {a=1} /SELECT 1/ {b=1} END {exit !(a&&b)}'"
            forM_ ["exact", "audit-only", "ddmin-only"] \strat -> do
                (codeS, outS, errS) <-
                    runOccamCLIWithStdin ["-", "-d", "mysql", "--strategy", strat, "-c", keepBoth] stratFenceSQL
                assertEqual errS (ExitSuccess, stratFenceSQL) (codeS, outS)
                assertBool
                    (strat ++ " should not suggest --no-unrestricted: " ++ errS)
                    (not ("--no-unrestricted" `isInfixOf` errS))
        , testCase "retention hint uses the reduced SQL statement IDs" $ do
            let original =
                    "CREATE TABLE products(id INT PRIMARY KEY, price INT);\n"
                        <> "INSERT INTO products VALUES(1,17);\n"
                        <> "SELECT 99;\n"
                        <> "SELECT price FROM products;\n"
            (code, reduced, err) <-
                runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle"] original
            assertEqual err ExitSuccess code
            assertBool reduced (not ("SELECT 99;" `isInfixOf` reduced))
            assertContains "hint names the reduced SQL" "inspect the reduced SQL with --explain-slice 3:1" err
            let explainArgs = ["-", "-d", "sqlite", "--explain-slice", "3:1"]
            (reducedCode, reducedExplain, reducedErr) <- runOccamCLIWithStdin explainArgs reduced
            assertEqual reducedErr ExitSuccess reducedCode
            assertContains
                "reduced root retains the table"
                "Statement #1 is retained in the static backward slice of root #3."
                reducedExplain
            (originalCode, originalExplain, originalErr) <- runOccamCLIWithStdin explainArgs original
            assertEqual originalErr ExitSuccess originalCode
            assertContains
                "same IDs on original are unrelated"
                "Statement #1 is outside the static backward slice of root #3."
                originalExplain
        , testCase "budget exit distinguishes saved checkpoints from failed reductions" $ do
            let sql = "CREATE TABLE t(a); INSERT INTO t VALUES(1); SELECT a FROM t;"
            forM_ [("1", "validation not run"), ("3", "validation incomplete"), ("4", "validation passed")] $ \(limit, result) -> do
                (code, out, err) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "--result-oracle", "--max-oracle-executions", limit] sql
                assertEqual err (ExitFailure 124, sql) (code, out)
                forM_ ["Stopped oracle budget exhausted", result, "Checkpoint", "→ stdout"] $ \part ->
                    assertBool err (part `isInfixOf` err)
        , testCase "a shared limit reached during final validation saves a provisional checkpoint" $
            withCLIInput "" $ \statsFile output -> do
                (code, out, err) <-
                    runOccamCLIWithStdin
                        [ "-"
                        , "-d"
                        , "sqlite"
                        , "--result-oracle"
                        , "--max-oracle-executions"
                        , "3"
                        , "-o"
                        , output
                        , "--stats"
                        , statsFile
                        ]
                        "SELECT 1;\nSELECT 2;\nSELECT 3;\n"
                assertEqual err (ExitFailure 124, "") (code, out)
                assertContains "incomplete validation" "Stopped oracle budget exhausted · validation incomplete" err
                assertEqual "saved the accepted checkpoint" "SELECT 3;\n" =<< BS.readFile output
                encoded <- BS.readFile statsFile
                case eitherDecodeStrict' encoded of
                    Right stats -> do
                        assertEqual "reported limit" EvaluationExecutionBudget (cliStatus stats)
                        assertEqual "one validation fit" 1 (cliMetrics stats).validationObservations
                        assertEqual "provisional" False (cliMetrics stats).validationPassed
                    Left why -> assertFailure why
        , testCase "a rejected validation never advertises an unwritten destination" $
            withCLIInput "" $ \calls output -> do
                let acceptOnce = "cat >/dev/null; test ! -s " ++ show calls ++ " && printf x >> " ++ show calls
                (code, out, err) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "-c", acceptOnce, "-o", output] "SELECT 1;"
                assertEqual err (ExitFailure 1, "") (code, out)
                assertContains
                    "reports rejection rather than infrastructure failure"
                    "Failed final validation: oracle rejected the candidate"
                    err
                assertBool "unwritten destination not advertised" (not (output `isInfixOf` err))
                assertEqual "rejected output not written" False =<< doesFileExist output
        , testCase "a final reset failure is distinguished from predicate rejection" $
            withCLIInput "" $ \calls output -> do
                -- Allow the preflight and single reduction probe; fail only on the final rechecks.
                let reset =
                        "printf x >> "
                            ++ show calls
                            ++ "; test $(wc -c < "
                            ++ show calls
                            ++ ") -le 2 || { echo PRIVATE_FIXTURE >&2; exit 41; }"
                (code, out, err) <-
                    runOccamCLIWithStdin ["-", "-d", "sqlite", "-c", "true", "--reset", reset, "-o", output] "SELECT 1;"
                assertEqual err (ExitFailure 1, "") (code, out)
                assertContains
                    "only the observed kind is reported"
                    "Failed final validation: oracle or reset command failed"
                    err
                assertBool "no external command output" (not ("PRIVATE_FIXTURE" `isInfixOf` err))
                assertEqual "failed output not written" False =<< doesFileExist output
        , testCase "selected strategies own their preflight and execution budget" $
            withCLIInput "SELECT 1; SELECT 2;" $ \input outRoot ->
                withCLIInput "" $ \calls _ -> do
                    let predicate = "cat >/dev/null; printf x >> " ++ show calls
                    mapM_
                        ( \(extra, expectedStrategy) -> do
                            let outFile = outRoot ++ "-" ++ T.unpack expectedStrategy ++ ".sql"
                                statsFile = outRoot ++ "-" ++ T.unpack expectedStrategy ++ ".json"
                            (code, _, _) <-
                                runOccamCLI
                                    ( [ input
                                      , "--dialect"
                                      , "sqlite"
                                      , "--oracle"
                                      , predicate
                                      , "--max-oracle-executions"
                                      , "1"
                                      , "--out"
                                      , outFile
                                      , "--stats"
                                      , statsFile
                                      , "--quiet"
                                      ]
                                        ++ extra
                                    )
                            assertBool "Execution-budget exhaustion must remain nonzero" (code /= ExitSuccess)
                            encoded <- BS.readFile statsFile
                            case eitherDecodeStrict' encoded :: Either String CliStats of
                                Right stats -> do
                                    let evaluation = cliMetrics stats
                                    assertEqual "Wrong selected strategy" expectedStrategy (cliStrategy stats)
                                    assertEqual
                                        "Own preflight consumes this run's cap"
                                        1
                                        (cliBudget stats).preflightAttempts
                                    assertEqual "Budget result was lost" EvaluationExecutionBudget evaluation.runStatus
                                    assertEqual
                                        "Top-level status was lost"
                                        EvaluationExecutionBudget
                                        (cliStatus stats)
                                    assertEqual
                                        "No reduction call remains after preflight"
                                        0
                                        evaluation.databaseObservations
                                    assertBool "An unchecked checkpoint is not validated" (not evaluation.validationPassed)
                                Left err -> assertFailure ("stats.json did not decode: " ++ err)
                            checkpoint <- BS.readFile outFile
                            assertEqual "Accepted input checkpoint was lost" "SELECT 1; SELECT 2;" checkpoint
                            outExists <- doesFileExist outFile
                            when outExists (removeFile outFile)
                            statsExists <- doesFileExist statsFile
                            when statsExists (removeFile statsFile)
                        )
                        [(["--strategy", "ddmin-only"], "ddmin-only"), (["--no-slicing", "--no-closure"], "full")]
                    observed <- BSC.readFile calls
                    assertEqual "Each run must physically execute its own preflight" "xx" observed
        , testCase "CLI surfaces --jobs help and rejects invalid counts" $ do
            mapM_
                ( \extra -> do
                    (helpCode, helpOut, _) <- runOccamCLI ("--help" : extra)
                    assertEqual "help must exit zero" ExitSuccess helpCode
                    assertBool "help hides --jobs" ("--jobs" `isInfixOf` helpOut)
                    mapM_
                        ( \jobs -> withCLIInput "SELECT 1;" $ \input outFile -> do
                            (code, _, _) <-
                                runOccamCLI
                                    ( [input, "--dialect", "sqlite", "--oracle", "exit 0", "--out", outFile, "--jobs", jobs, "--quiet"]
                                        ++ extra
                                    )
                            assertBool ("invalid --jobs was accepted: " ++ jobs) (code /= ExitSuccess)
                            exists <- doesFileExist outFile
                            assertBool "reduction started with invalid --jobs" (not exists)
                        )
                        ["0", "-1", "abc"]
                )
                [[], ["--strategy", "ddmin-only"]]
        , testCase "scope is cumulative and overrides both settings of a profile" $ do
            let original = "CREATE TABLE t(a INT, b INT); INSERT INTO t VALUES(1, 7); SELECT a FROM t WHERE 1 = 1;"
                syntax = "CREATE TABLE t(a INT, b INT); INSERT INTO t VALUES(1, 7); SELECT a FROM t;"
                columns = "CREATE TABLE t(a INT); INSERT INTO t VALUES(1); SELECT a FROM t;"
                check flags expected = do
                    (code, out, err) <-
                        runOccamCLIWithStdin (["-", "-d", "sqlite", "--result-oracle", "--quiet"] ++ flags) original
                    assertEqual (show flags ++ err) (ExitSuccess, expected) (code, out)
                profile = ["--config", "config/generated/profiles/ours-full.json"]
            check [] original
            check profile columns
            check (profile ++ ["--scope", "statements"]) original
            check (profile ++ ["--scope", "syntax"]) syntax
            check ["--scope", "syntax+columns"] columns
        , testCase "invalid scopes and retired switches never start the oracle" $
            withCLIInput "" $ \calls _ -> do
                let oracle = "cat >/dev/null; printf x >> " ++ show calls
                forM_
                    [ ["--scope", "bogus"]
                    , ["--scope", "syntax", "--scope", "statements"]
                    , ["--column-mode", "atomic"]
                    , ["--intra-statement"]
                    , ["--no-intra-statement"]
                    , ["--list-column-modes"]
                    ]
                    $ \flags -> do
                        (code, out, _) <- runOccamCLIWithStdin (["-", "-d", "sqlite", "-c", oracle] ++ flags) "SELECT 1;"
                        assertEqual (show flags) (ExitFailure 2, "") (code, out)
                assertEqual "oracle ran before validation" "" =<< BSC.readFile calls
        , testCase "quick guide fits a terminal; full help lists every public option" $ do
            (code, guide, diagnostics) <- runOccamCLI ["--help"]
            assertEqual "help" (ExitSuccess, "") (code, diagnostics)
            assertBool
                "quick guide should fit 80x24"
                (length (lines guide) <= 24 && all ((<= 80) . length) (lines guide))
            forM_
                [ "-d DIALECT"
                , "--result-oracle"
                , "not query text"
                , "--oracle"
                , "--dump-deps"
                , "--warnings-as-errors"
                , "--impact"
                , "--explain-slice"
                , "--explain-at"
                , "--list-dialects"
                , "--help-all"
                , "--scope"
                , "syntax+columns"
                , "--anonymize"
                ]
                $ \part ->
                    assertContains "guide" part guide
            (emptyCode, emptyOut, emptyErr) <- runOccamCLI []
            assertEqual "nothing executable: guide on stderr" (ExitFailure 2, "") (emptyCode, emptyOut)
            assertContains "empty invocation" "Usage: occam" emptyErr
            (badCode, badOut, badErr) <- runOccamCLI ["--bogus"]
            assertEqual "parse error does not pollute stdout" (ExitFailure 2, "") (badCode, badOut)
            assertContains "error points to help" "--help" badErr
            (helpCode, helpOut, _) <- runOccamCLI ["--help-all"]
            assertEqual "full help" ExitSuccess helpCode
            assertContains "lint exit policy" "--warnings-as-errors" helpOut
            assertContains "migration impact" "--impact" helpOut
            assertContains "in-place budget caveat" "only after final validation" (unwords (words helpOut))
            assertBool "Internal options are not public" (not ("--dump-facts" `isInfixOf` helpOut))
            assertBool "removed --time-limit alias leaked into help" (not ("time-limit" `isInfixOf` helpOut))
            assertBool "removed --max-evals alias leaked into help" (not ("max-evals" `isInfixOf` helpOut))
            assertBool
                "symmetric --no-result-oracle switch missing from help"
                ("--no-result-oracle" `isInfixOf` helpOut)
            assertBool "symmetric --no-verbose switch missing from help" ("--no-verbose" `isInfixOf` helpOut)
            assertEqual
                "--dump-deps appears once in help"
                1
                (length [() | row <- lines helpOut, "--dump-deps" `isPrefixOf` dropWhile (== ' ') row])
            (listCode, dialects, _) <- runOccamCLI ["--list-dialects"]
            assertEqual "dialect list must exit zero" ExitSuccess listCode
            mapM_
                ( \dialect ->
                    let name = T.unpack (dialectName dialect)
                     in assertBool ("--list-dialects hides dialect: " ++ name) (name `elem` words dialects)
                )
                ([minBound .. maxBound] :: [SQLDialect])
        , testCase "native result oracle removes irrelevant statements through the CLI" $
            mapM_
                ( \(dialect, sql) ->
                    withCLIInput sql $ \input _ -> do
                        (code, out, err) <- runOccamCLI [input, "--dialect", dialect, "--result-oracle", "--quiet"]
                        assertEqual err ExitSuccess code
                        assertEqual "only the result-producing statement remains" "SELECT 42 AS answer;" out
                )
                [ ("sqlite", "CREATE TABLE noise (x INT);SELECT 42 AS answer;CREATE TABLE tail (x INT);")
                , ("duckdb", "SELECT [1,2] AS ignored;SELECT 42 AS answer;CREATE TABLE tail (x INT);")
                ]
        , testCase "default stdout includes the best reduction under a two-call budget" $
            withCLIInput "SELECT 1; SELECT 2;" $ \input _ -> do
                let predicate = "grep -q 'SELECT 2'"
                (code, out, _) <-
                    runOccamCLI [input, "-d", "sqlite", "-c", predicate, "--max-oracle-executions", "2", "--quiet"]
                assertBool "budget exhaustion must remain nonzero" (code /= ExitSuccess)
                assertEqual "preflight must leave one call for reduction" "SELECT 2;" out
        , testCase "--out - keeps stdout pure SQL under --verbose" $
            withCLIInput "CREATE TABLE t (a INT);\nINSERT INTO t VALUES (1);\nINSERT INTO t VALUES (2);\n" $ \input _ -> do
                (code, out, _) <-
                    runOccamCLI [input, "-d", "sqlite", "--oracle", "grep -q INSERT", "--out", "-", "--verbose"]
                assertEqual "reduction failed" ExitSuccess code
                assertBool "stdout missing reduced SQL" ("INSERT" `isInfixOf` out)
        , testCase "--dump-facts emits per-statement JSON and stays hidden from --help" $
            withCLIInput "CREATE TABLE t (a INT);\nINSERT INTO t VALUES (1);\n" $ \input _ -> do
                (helpCode, helpOut, _) <- runOccamCLI ["--help"]
                assertEqual "help must exit zero" ExitSuccess helpCode
                assertBool "--dump-facts leaked into --help" (not ("dump-facts" `isInfixOf` helpOut))
                (code, out, err) <- runOccamCLI [input, "--dump-facts", "--dialect", "sqlite"]
                assertEqual ("--dump-facts failed: " ++ err) ExitSuccess code
                case eitherDecodeStrict' (BSC.pack out) :: Either String Value of
                    Left e -> assertFailure ("--dump-facts output is not JSON: " ++ e)
                    Right _ -> assertBool "missing statements key" ("\"statements\"" `isInfixOf` out)
        , explainSliceTests
        , dumpDependenciesTests
        , staticSliceAndLintTests
        , impactTests
        , testCase "informational actions exit 0 without input file" $ do
            (dCode, dOut, _) <- runOccamCLI ["--list-dialects"]
            assertEqual "--list-dialects exit code" ExitSuccess dCode
            assertBool "missing sqlite in --list-dialects" ("sqlite" `isInfixOf` dOut)
            assertBool "missing postgresql in --list-dialects" ("postgresql" `isInfixOf` dOut)
            assertBool "missing mariadb in --list-dialects" ("mariadb" `isInfixOf` dOut)

            (sCode, sOut, _) <- runOccamCLI ["--list-strategies"]
            assertEqual "--list-strategies exit code" ExitSuccess sCode
            assertBool "missing full in --list-strategies" ("full" `isInfixOf` sOut)
            assertBool "missing ddmin-only in --list-strategies" ("ddmin-only" `isInfixOf` sOut)

            (pCode, pOut, _) <- runOccamCLI ["--print-defaults"]
            assertEqual "--print-defaults exit code" ExitSuccess pCode
            case eitherDecodeStrict' (BSC.pack pOut) :: Either String (Map.Map String Value) of
                Left e -> assertFailure ("--print-defaults is not JSON: " ++ e)
                Right defaults -> do
                    assertEqual "default timeout" (Just (Number 10)) (Map.lookup "timeout" defaults)
                    assertEqual "default jobs" (Just (Number 1)) (Map.lookup "jobs" defaults)
                    assertEqual "no default dialect" Nothing (Map.lookup "dialect" defaults)
                    assertEqual "default scope" (Just (String "statements")) (Map.lookup "scope" defaults)
                    assertEqual "removed column_mode" Nothing (Map.lookup "column_mode" defaults)
                    assertEqual "removed intra_statement" Nothing (Map.lookup "intra_statement" defaults)
                    assertEqual "default strategy" (Just (String "full")) (Map.lookup "strategy" defaults)
                    assertEqual
                        "default statement_order"
                        (Just (String "bisect"))
                        (Map.lookup "statement_order" defaults)
                    assertEqual "default ast_batching" (Just (Bool False)) (Map.lookup "ast_batching" defaults)
                    assertEqual "default log level" (Just (String "warn")) (Map.lookup "log_level" defaults)
                    assertEqual "json log level" (Just (String "info")) (Map.lookup "log_level_json" defaults)
        , testCase "--completion generates valid shell scripts and supports dynamic completion" $ do
            (bCode, bOut, _) <- runOccamCLI ["--completion", "bash"]
            assertEqual "--completion bash exit code" ExitSuccess bCode
            assertBool "bash completion missing function" ("_occam()" `isInfixOf` bOut)
            assertBool "bash completion missing complete" ("-F _occam" `isInfixOf` bOut)
            assertBool "bash completion missing dynamic hook" ("--bash-completion-index" `isInfixOf` bOut)

            (zCode, zOut, _) <- runOccamCLI ["--completion", "zsh"]
            assertEqual "--completion zsh exit code" ExitSuccess zCode
            assertBool "zsh completion missing compdef" ("#compdef occam" `isInfixOf` zOut)
            assertBool "zsh completion missing compadd" ("compadd" `isInfixOf` zOut)
            assertBool "zsh completion missing dynamic hook" ("--bash-completion-enriched" `isInfixOf` zOut)

            (fCode, fOut, _) <- runOccamCLI ["--completion", "fish"]
            assertEqual "--completion fish exit code" ExitSuccess fCode
            assertBool "fish completion missing complete command" ("--command occam" `isInfixOf` fOut)
            assertBool "fish completion missing function" ("_occam" `isInfixOf` fOut)
            assertBool "fish completion missing dynamic hook" ("--bash-completion-enriched" `isInfixOf` fOut)

            -- Dynamic option completion
            (cCode, cOut, _) <-
                runOccamCLI
                    ["--bash-completion-index", "1", "--bash-completion-word", "occam", "--bash-completion-word", "--"]
            assertEqual "completion options exit code" ExitSuccess cCode
            assertBool "completion includes --print-defaults" ("--print-defaults" `isInfixOf` cOut)
            assertBool "completion includes --config" ("--config" `isInfixOf` cOut)
            assertBool "completion includes --dialect" ("--dialect" `isInfixOf` cOut)
            assertBool "completion includes --strategy" ("--strategy" `isInfixOf` cOut)
            assertBool "completion includes --warnings-as-errors" ("--warnings-as-errors" `isInfixOf` cOut)
            assertBool "completion includes --completion" ("--completion" `isInfixOf` cOut)

            -- Dynamic argument completion (completeWith)
            (dCode, dOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--dialect"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "dialect completion exit code" ExitSuccess dCode
            assertBool "completion includes postgresql" ("postgresql" `isInfixOf` dOut)
            assertBool "completion includes mysql" ("mysql" `isInfixOf` dOut)
            assertBool "completion includes mariadb" ("mariadb" `isInfixOf` dOut)
            assertBool "completion includes sqlite" ("sqlite" `isInfixOf` dOut)

            (sCode, sOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--strategy"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "strategy completion exit code" ExitSuccess sCode
            assertBool "completion includes full" ("full" `isInfixOf` sOut)
            assertBool "completion includes ddmin-only" ("ddmin-only" `isInfixOf` sOut)
            assertBool "completion includes audit-only" ("audit-only" `isInfixOf` sOut)
            assertBool "completion includes exact" ("exact" `isInfixOf` sOut)

            (mCode, mOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--completion"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "shell completion exit code" ExitSuccess mCode
            assertBool "completion includes bash" ("bash" `isInfixOf` mOut)
            assertBool "completion includes zsh" ("zsh" `isInfixOf` mOut)
            assertBool "completion includes fish" ("fish" `isInfixOf` mOut)

            (colCode, colOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--color"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "color completion exit code" ExitSuccess colCode
            assertBool "completion includes auto" ("auto" `isInfixOf` colOut)
            assertBool "completion includes always" ("always" `isInfixOf` colOut)
            assertBool "completion includes never" ("never" `isInfixOf` colOut)

            (llCode, llOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--log-level"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "log-level completion exit code" ExitSuccess llCode
            assertBool "completion includes debug" ("debug" `isInfixOf` llOut)
            assertBool "completion includes info" ("info" `isInfixOf` llOut)
            assertBool "completion includes warn" ("warn" `isInfixOf` llOut)
            assertBool "completion includes error" ("error" `isInfixOf` llOut)

            (lfCode, lfOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--log-format"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "log-format completion exit code" ExitSuccess lfCode
            assertBool "completion includes text" ("text" `isInfixOf` lfOut)
            assertBool "completion includes json" ("json" `isInfixOf` lfOut)

            (cmCode, cmOut, _) <-
                runOccamCLI
                    [ "--bash-completion-index"
                    , "2"
                    , "--bash-completion-word"
                    , "occam"
                    , "--bash-completion-word"
                    , "--scope"
                    , "--bash-completion-word"
                    , ""
                    ]
            assertEqual "scope completion" ExitSuccess cmCode
            assertEqual "cumulative levels" ["statements", "syntax", "syntax+columns"] (lines cmOut)

            -- Shell completion case-insensitivity and invalid shell rejection
            (upperCode, upperOut, _) <- runOccamCLI ["--completion", "BASH"]
            assertEqual "--completion BASH exit code" ExitSuccess upperCode
            assertBool "case-insensitive completion missing function" ("_occam()" `isInfixOf` upperOut)

            (invCode, _, invErr) <- runOccamCLI ["--completion", "powershell"]
            assertEqual "--completion powershell exit failure" (ExitFailure 2) invCode
            assertBool "invalid shell error message" ("Expected 'bash', 'zsh', or 'fish'" `isInfixOf` invErr)
        , testCase "CLI requires in-place mode to overwrite the input" $
            withCLIInput "SELECT 1; SELECT 2;" $ \input _ -> do
                (code, _, err) <- runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--out", input]
                assertEqual ("--out input must exit 2: " ++ err) (ExitFailure 2) code
                inputAfter <- BS.readFile input
                assertEqual "input file changed" "SELECT 1; SELECT 2;" inputAfter
        , testCase "unchanged in-place runs keep the last recoverable backup" $
            withCLIInput "SELECT 1;\nSELECT 2;\n" $ \input _ -> do
                let backup = input ++ ".bak"
                    run = runOccamCLI [input, "-d", "sqlite", "--result-oracle", "-i"]
                (code, _, err) <- run
                assertEqual err ExitSuccess code
                flip finally (removeFile backup) do
                    (again, _, msg) <- run
                    assertEqual msg ExitSuccess again
                    assertEqual "verified result" "SELECT 2;\n" =<< BS.readFile input
                    assertEqual "original retained" "SELECT 1;\nSELECT 2;\n" =<< BS.readFile backup
        , testCase "write errors name the destination and failed stats leave SQL and backups alone" $
            withCLIInput "SELECT 1;\nSELECT 2;\n" $ \input output -> do
                let backup = input ++ ".bak"
                    dir = input ++ ".dir"
                    args = [input, "-d", "sqlite", "-q"]
                    reduce = ["--result-oracle"]
                BS.writeFile backup "older input"
                BS.writeFile output "older output"
                createDirectory dir
                flip finally (removeFile backup >> removeDirectoryRecursive dir) do
                    forM_
                        [ reduce ++ ["-o", dir]
                        , reduce ++ ["--stats", dir, "-i"]
                        , reduce ++ ["--stats", dir, "-o", output]
                        , reduce ++ ["--trace-out", dir]
                        , ["--lint", "text", "-o", dir]
                        , ["--dump-deps", "full", "-o", dir]
                        ]
                        \flags -> do
                            (code, out, err) <- runOccamCLI (args ++ flags)
                            assertEqual err (ExitFailure 1, "") (code, out)
                            assertContains "write error" ("error: cannot write '" ++ dir ++ "'") err
                            assertEqual "one concise diagnostic" 1 (length (lines err))
                    (code, _, err) <- runOccamCLI (args ++ reduce ++ ["--log-format", "json", "-o", dir])
                    assertEqual err (ExitFailure 1) code
                    case eitherDecodeStrict' (TE.encodeUtf8 (T.pack err)) of
                        Right Object {} -> assertContains "JSON write error" "cannot write" err
                        _ -> assertFailure err
                    assertEqual "input preserved" "SELECT 1;\nSELECT 2;\n" =<< BS.readFile input
                    assertEqual "backup preserved" "older input" =<< BS.readFile backup
                    assertEqual "output preserved" "older output" =<< BS.readFile output
        , testCase "CLI preserves original and existing backup on incomplete validation" $
            withCLIInput "SELECT 1;\nSELECT 2;\nSELECT 3;\n" $ \input _ -> do
                let backup = input ++ ".bak"
                BS.writeFile backup "existing backup"
                flip finally (removeFile backup) $
                    forM_ ["2", "3"] $ \limit -> do
                        (code, _, err) <-
                            runOccamCLI
                                [input, "-d", "sqlite", "-c", "grep -q 'SELECT 3'", "--max-oracle-executions", limit, "--in-place"]
                        assertEqual err (ExitFailure 124) code
                        assertContains "unchanged notice" "input and backup unchanged" err
                        let afterCandidate = dropWhile (not . isInfixOf "Candidate") (dropWhile (not . isInfixOf "Stopped") (lines err))
                        assertBool err (any (isInfixOf "input and backup unchanged") afterCandidate)
                        BS.readFile input >>= assertEqual "input bytes" "SELECT 1;\nSELECT 2;\nSELECT 3;\n"
                        BS.readFile backup >>= assertEqual "backup bytes" "existing backup"
        , testCase "CLI preserves input and backup permissions for in-place output" $
            withCLIInput "SELECT 1; SELECT 2;" $ \input _ -> do
                let backup = input ++ ".bak"
                BS.writeFile backup "old backup"
                flip finally (removeFile backup) $
                    OracleChecks.checkInPlacePermissions input backup $ do
                        (code, _, err) <-
                            runOccamCLI [input, "--in-place", "--dialect", "sqlite", "--result-oracle", "--quiet"]
                        assertEqual err ExitSuccess code
                        original <- BS.readFile backup
                        assertEqual "backup contains the original input" "SELECT 1; SELECT 2;" original
        , testCase "CLI rejects --stats paths that collide with input or output" $
            withCLIInput "SELECT 1;" $ \input outFile -> do
                (inputCode, _, inputErr) <-
                    runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--stats", input]
                assertEqual ("--stats input must exit 2: " ++ inputErr) (ExitFailure 2) inputCode
                inputAfter <- BS.readFile input
                assertEqual "input was overwritten by stats" "SELECT 1;" inputAfter

                (outputCode, _, outputErr) <-
                    runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--out", outFile, "--stats", outFile]
                assertEqual ("--stats output must exit 2: " ++ outputErr) (ExitFailure 2) outputCode

                let backup = input ++ ".bak"
                (backupCode, _, backupErr) <-
                    runOccamCLI [input, "-d", "sqlite", "-i", "-c", "exit 0", "--stats", backup]
                assertEqual ("--stats backup must exit 2: " ++ backupErr) (ExitFailure 2) backupCode
                backupExists <- doesFileExist backup
                when backupExists (removeFile backup)
        , testCase "CLI strictly rejects conflicting arguments with exit code 2" $ do
            (code1, _, err1) <-
                runOccamCLI ["input.sql", "-d", "sqlite", "--verbose", "--quiet", "-c", "exit 0"]
            assertEqual "verbose + quiet must exit 2" (ExitFailure 2) code1
            assertBool
                "wrong error for verbose + quiet"
                ("Cannot specify both --verbose and --quiet" `isInfixOf` err1)

            (code2, _, err2) <- runOccamCLI ["input.sql", "-d", "sqlite", "-i", "-o", "out.sql", "-c", "exit 0"]
            assertEqual "in-place + out must exit 2" (ExitFailure 2) code2
            assertBool
                "wrong error for in-place + out"
                ("Cannot specify both --in-place and --out" `isInfixOf` err2)

            (code3, _, err3) <- runOccamCLI ["-", "-d", "sqlite", "-i", "-c", "exit 0"]
            assertEqual "in-place on stdin must exit 2" (ExitFailure 2) code3
            assertBool "wrong error for in-place on stdin" ("Cannot modify stdin in place" `isInfixOf` err3)

            (code4, _, err4) <-
                runOccamCLI ["input.sql", "-d", "sqlite", "--strategy", "ddmin-only", "--slicing", "-c", "exit 0"]
            assertEqual "ddmin-only + slicing must exit 2" (ExitFailure 2) code4
            assertBool
                "wrong error for ddmin-only + slicing"
                ("--slicing conflicts with --strategy ddmin-only" `isInfixOf` err4)

            (code5, _, err5) <-
                runOccamCLI
                    ["input.sql", "-d", "sqlite", "--strategy", "audit-only", "--scope", "syntax", "-c", "exit 0"]
            assertEqual "audit-only + intra-statement must exit 2" (ExitFailure 2) code5
            assertBool
                "wrong error for audit-only + intra-statement"
                ("--scope conflicts with --strategy audit-only" `isInfixOf` err5)

            (code6, _, err6) <-
                runOccamCLI
                    ["input.sql", "-d", "sqlite", "--strategy", "ddmin-only", "--scope", "syntax", "-c", "exit 0"]
            assertEqual "ddmin-only + intra-statement must exit 2" (ExitFailure 2) code6
            assertBool
                "wrong error for ddmin-only + intra-statement"
                ("--scope conflicts with --strategy ddmin-only" `isInfixOf` err6)

            (code7, _, err7) <-
                runOccamCLI
                    ["input.sql", "-d", "sqlite", "--strategy", "audit-only", "--unrestricted", "-c", "exit 0"]
            assertEqual "audit-only + unrestricted must exit 2" (ExitFailure 2) code7
            assertBool
                "wrong error for audit-only + unrestricted"
                ("--unrestricted conflicts with --strategy audit-only" `isInfixOf` err7)

            (code8, _, err8) <-
                runOccamCLI
                    [ "input.sql"
                    , "-d"
                    , "sqlite"
                    , "--strategy"
                    , "audit-only"
                    , "--statement-order"
                    , "complement-first"
                    , "-c"
                    , "exit 0"
                    ]
            assertEqual "audit-only + statement-order must exit 2" (ExitFailure 2) code8
            assertBool
                "wrong error for audit-only + statement-order"
                ("--statement-order conflicts with --strategy audit-only" `isInfixOf` err8)

            (code11, _, err11) <-
                runOccamCLI ["input.sql", "-d", "sqlite", "--ast-batching", "-c", "exit 0"]
            assertEqual "ast-batching without intra-statement must exit 2" (ExitFailure 2) code11
            assertBool
                "wrong error for ast-batching without intra-statement"
                ("--ast-batching requires --scope syntax" `isInfixOf` err11)
        , testCase "CLI exposes search policy flags in completion and stats" $
            withCLIInput "SELECT 1234, 1234, 9999, 9999;" $ \input outFile -> do
                let statsFile = outFile ++ ".stats.json"
                (ordCompCode, ordCompOut, _) <-
                    runOccamCLI
                        [ "--bash-completion-index"
                        , "2"
                        , "--bash-completion-word"
                        , "occam"
                        , "--bash-completion-word"
                        , "--statement-order"
                        , "--bash-completion-word"
                        , ""
                        ]
                assertEqual "statement-order completion exit code" ExitSuccess ordCompCode
                assertBool "completion excludes ranked-fallback" (not ("ranked-fallback" `isInfixOf` ordCompOut))
                assertBool "completion includes ranked" ("ranked" `isInfixOf` ordCompOut)
                assertBool "completion includes subset-first" ("subset-first" `isInfixOf` ordCompOut)
                assertBool "completion includes complement-first" ("complement-first" `isInfixOf` ordCompOut)
                assertBool "completion includes byte-weighted" ("byte-weighted" `isInfixOf` ordCompOut)
                assertBool "completion includes bisect" ("bisect" `isInfixOf` ordCompOut)

                (code, _, err) <-
                    runOccamCLI
                        [ input
                        , "-c"
                        , "sql=$(cat); [ \"$sql\" = 'SELECT 1234, 1234, 9999, 9999;' ] || [ \"$sql\" = 'SELECT 0, 0, 9999, 9999;' ]"
                        , "--dialect"
                        , "sqlite"
                        , "--scope"
                        , "syntax"
                        , "--ast-batching"
                        , "--out"
                        , outFile
                        , "--stats"
                        , statsFile
                        , "--quiet"
                        ]
                assertEqual ("CLI policy run failed: " ++ err) ExitSuccess code
                reduced <- BS.readFile outFile
                assertEqual "ast-batching coupled shrink works through CLI" "SELECT 0, 0, 9999, 9999;" reduced
                statsBytes <- BS.readFile statsFile
                case eitherDecodeStrict' statsBytes :: Either String Value of
                    Left e -> assertFailure ("stats.json did not decode: " ++ e)
                    Right val -> do
                        assertBool
                            "stats missing statement_order"
                            ("\"statement_order\":\"bisect\"" `BSC.isInfixOf` statsBytes)
                        assertBool "stats missing ast_batching" ("\"ast_batching\":true" `BSC.isInfixOf` statsBytes)
                        let _ = val
                        pure ()
                removeFile statsFile
        , testCase "CLI preserves ranked as an override and as the ddmin-only default" $
            withCLIInput "SELECT 42;" $ \input outFile ->
                withCLIInput "" $ \statsFile _ ->
                    forM_ [["--statement-order", "ranked"], ["--strategy", "ddmin-only"]] $ \flags -> do
                        (code, _, err) <-
                            runOccamCLI
                                ( [ input
                                  , "--dialect"
                                  , "sqlite"
                                  , "--oracle"
                                  , "grep -q '^SELECT 42;'"
                                  , "--out"
                                  , outFile
                                  , "--stats"
                                  , statsFile
                                  , "--quiet"
                                  ]
                                    ++ flags
                                )
                        assertEqual err ExitSuccess code
                        stats <- BS.readFile statsFile
                        assertBool "stats record ranked search" ("\"statement_order\":\"ranked\"" `BS.isInfixOf` stats)
        , testCase "CLI requires explicit --dialect with exit code 2 before starting any oracle" $
            withCLIInput "SELECT 1;" $ \input _ ->
                withCLIInput "" $ \calls _ -> do
                    let oracle = "cat >/dev/null; printf x >> " ++ show calls
                    (code, _, err) <- runOccamCLI [input, "--oracle", oracle]
                    assertEqual "omitted --dialect must exit 2" (ExitFailure 2) code
                    assertBool "missing --dialect error text" ("Missing required --dialect" `isInfixOf` err)
                    observed <- BSC.readFile calls
                    assertEqual "oracle ran despite missing --dialect" "" observed

                    (dumpCode, _, dumpErr) <- runOccamCLI [input, "--dump-facts"]
                    assertEqual "--dump-facts without --dialect must exit 2" (ExitFailure 2) dumpCode
                    assertBool "missing --dialect error text for --dump-facts" ("--dialect" `isInfixOf` dumpErr)

                    (mariaCode, mariaOut, mariaErr) <- runOccamCLI [input, "--dump-facts", "-d", "mariadb"]
                    assertEqual ("mariadb --dump-facts failed: " ++ mariaErr) ExitSuccess mariaCode
                    assertBool "mariadb --dump-facts missing statements" ("\"statements\"" `isInfixOf` mariaOut)
        , testCase "CLI rejects missing input files with exit code 1" $ do
            (code, _, err) <-
                runOccamCLI ["nonexistent-test-file-never-created.sql", "-d", "sqlite", "-c", "exit 0"]
            assertEqual "missing input file must exit 1" (ExitFailure 1) code
            assertBool "error message mentions missing file" ("No such file or directory" `isInfixOf` err)
        , testCase "--quiet suppresses jobs without reset warning" $
            withCLIInput "CREATE TABLE t (a INT);\nINSERT INTO t VALUES (1);\n" $ \input _ -> do
                (code, _, err) <-
                    runOccamCLI [input, "-d", "sqlite", "-c", "grep -q INSERT", "-j", "2", "--quiet", "--out", "-"]
                assertEqual "reduction should succeed" ExitSuccess code
                assertBool "warning should be suppressed by --quiet" (not ("state contamination" `isInfixOf` err))
        , testCase "--log-format json keeps reduction diagnostics parseable" $
            withCLIInput "SELECT 42;" $ \input _ -> do
                let args = [input, "-d", "sqlite", "--log-format", "json"]
                    checkLines output = do
                        assertBool "expected JSON diagnostics" (not (null output))
                        forM_ (lines output) $ \line ->
                            case eitherDecodeStrict' (TE.encodeUtf8 (T.pack line)) of
                                Right Object {} -> pure ()
                                _ -> assertFailure ("stderr line is not a JSON object: " ++ line)
                (success, sql, logs) <- runOccamCLI (args ++ ["--result-oracle"])
                assertEqual logs ExitSuccess success
                assertEqual "stdout carries reduced SQL" "SELECT 42;" sql
                checkLines logs
                (failure, failedSql, diagnostics) <- runOccamCLI (args ++ ["--oracle", "false"])
                assertEqual diagnostics (ExitFailure 1) failure
                assertEqual "a rejected initial input has no result" "" failedSql
                assertBool "expected the predicate error" ("initial predicate check failed" `isInfixOf` diagnostics)
                checkLines diagnostics
        , testCase "CLI reads stdin only with explicit '-' and rejects omitted input" $ do
            (okCode, okOut, okErr) <-
                runOccamCLIWithStdin
                    ["-", "--dialect", "sqlite", "--result-oracle", "--quiet"]
                    "CREATE TABLE noise (x INT);SELECT 42 AS answer;"
            assertEqual ("explicit '-' stdin reduction failed: " ++ okErr) ExitSuccess okCode
            assertEqual "explicit '-' reduced SQL mismatch" "SELECT 42 AS answer;" okOut

            (missCode, _, missErr) <-
                runOccamCLIWithStdin ["-d", "sqlite", "-c", "exit 0", "--quiet"] "SELECT 1;"
            assertBool "omitted input must be rejected even when stdin is piped" (missCode /= ExitSuccess)
            assertBool "missing input error should name INPUT.sql" ("Missing: INPUT.sql" `isInfixOf` missErr)
        , testCase "CLI rejects --stats - stdout collision before reading stdin" $ do
            bin <- getOccamBinary
            let baseProc =
                    if bin == "cabal"
                        then proc "cabal" ["run", "-v0", "occam", "--", "-", "-d", "sqlite", "-c", "exit 0", "--stats", "-"]
                        else proc bin ["-", "-d", "sqlite", "-c", "exit 0", "--stats", "-"]
                cliProc =
                    baseProc
                        { std_in = CreatePipe
                        , std_out = CreatePipe
                        , std_err = CreatePipe
                        }
            withCreateProcess cliProc $ \mIn _ mErr ph -> do
                -- Intentionally keep stdin open without EOF; validation must fail fast.
                res <- timeout 10000000 (waitForProcess ph)
                case res of
                    Nothing -> do
                        terminateProcess ph
                        _ <- waitForProcess ph
                        assertFailure "CLI blocked on stdin before rejecting --stats - collision"
                    Just code -> do
                        errText <- maybe (pure "") (fmap BSC.unpack . BSC.hGetContents) mErr
                        assertEqual ("--stats - with stdout must exit 2: " ++ errText) (ExitFailure 2) code
                        assertBool
                            "wrong error for --stats - with stdout"
                            ("--stats - cannot be combined" `isInfixOf` errText)
                forM_ mIn hClose
        , testCase "scope config roundtrips defaults and reports effective scope in stats" $ do
            let check config override expected =
                    withCLIInput config $ \cfg outFile -> do
                        (code, out, err) <-
                            runOccamCLIWithStdin
                                ( [ "-"
                                  , "-d"
                                  , "sqlite"
                                  , "--config"
                                  , cfg
                                  , "--result-oracle"
                                  , "--out"
                                  , outFile
                                  , "--stats"
                                  , "-"
                                  , "--quiet"
                                  ]
                                    ++ override
                                )
                                "SELECT 1;"
                        assertEqual err ExitSuccess code
                        case (eitherDecodeStrict' (BSC.pack out) >>= parseEither (withObject "stats" (.: "reduction_settings"))) ::
                                Either String (Map.Map String Value) of
                            Left decodeErr -> assertFailure decodeErr
                            Right settings -> do
                                assertEqual "effective scope" (Just (String expected)) (Map.lookup "scope" settings)
                                assertEqual "retired column_mode" Nothing (Map.lookup "column_mode" settings)
                                assertEqual "retired intra_statement" Nothing (Map.lookup "intra_statement" settings)
            forM_ ["statements", "syntax", "syntax+columns"] $ \scope ->
                check (BSC.pack ("{\"scope\":" ++ show scope ++ "}")) [] (T.pack scope)
            check "{\"scope\":\"syntax+columns\"}" ["--scope", "statements"] "statements"
            fullProfile <- BS.readFile "config/generated/profiles/ours-full.json"
            forM_ ["ddmin-only", "audit-only"] $ \strategy -> do
                check fullProfile ["--strategy", strategy] "statements"
            (defaultsCode, defaults, defaultsErr) <- runOccamCLI ["--print-defaults"]
            assertEqual defaultsErr ExitSuccess defaultsCode
            check (BSC.pack defaults) [] "statements"
            forM_ ["{\"column_mode\":\"off\"}", "{\"intra_statement\":false}"] $ \old ->
                withCLIInput old $ \config _ -> do
                    (code, _, err) <-
                        runOccamCLIWithStdin ["-", "-d", "sqlite", "--config", config, "--lint", "json"] "SELECT 1;"
                    assertEqual err (ExitFailure 2) code
                    assertContains "retired key error" "Unknown --config key" err
        , testCase "--print-defaults matches Dhall-compiled config/generated/occam_defaults.json" $ do
            (pCode, pOut, pErr) <- runOccamCLI ["--print-defaults"]
            assertEqual ("--print-defaults failed: " ++ pErr) ExitSuccess pCode
            dhallBytes <- BS.readFile "config/generated/occam_defaults.json"
            case ( eitherDecodeStrict' (BSC.pack pOut) :: Either String Value
                 , eitherDecodeStrict' dhallBytes :: Either String Value
                 ) of
                (Right cliVal, Right dhallVal) ->
                    assertEqual "CLI --print-defaults drifted from config/generated/occam_defaults.json" dhallVal cliVal
                (Left e, _) -> assertFailure ("--print-defaults JSON decode failed: " ++ e)
                (_, Left e) -> assertFailure ("config/generated/occam_defaults.json decode failed: " ++ e)
        , testCase "--config applies Dhall profile JSON and CLI flags override it" $ do
            let sql = "CREATE TABLE t (a INT, b INT);\nINSERT INTO t VALUES (1, 999);\nSELECT a FROM t;\n"
            withCLIInput sql $ \input outRoot -> do
                let outFull = outRoot ++ "-full.sql"
                    statsFull = outRoot ++ "-full.json"
                (c1, _, e1) <-
                    runOccamCLI
                        [ input
                        , "--dialect"
                        , "sqlite"
                        , "--result-oracle"
                        , "--config"
                        , "config/generated/profiles/ours-full.json"
                        , "--out"
                        , outFull
                        , "--stats"
                        , statsFull
                        , "--quiet"
                        ]
                assertEqual ("--config ours-full failed: " ++ e1) ExitSuccess c1
                reduced <- BSC.readFile outFull
                assertBool
                    "ours-full atomic column mode should strip unused column b or simplify"
                    (BS.length reduced < BS.length sql)

                let outOverride = outRoot ++ "-override.sql"
                    statsOverride = outRoot ++ "-override.json"
                (c2, _, e2) <-
                    runOccamCLI
                        [ input
                        , "--dialect"
                        , "sqlite"
                        , "--result-oracle"
                        , "--config"
                        , "config/generated/occam_defaults.json"
                        , "--strategy"
                        , "ddmin-only"
                        , "--out"
                        , outOverride
                        , "--stats"
                        , statsOverride
                        , "--quiet"
                        ]
                assertEqual ("--config override failed: " ++ e2) ExitSuccess c2
                encoded <- BS.readFile statsOverride
                case eitherDecodeStrict' encoded :: Either String CliStats of
                    Left err -> assertFailure ("stats decode failed: " ++ err)
                    Right stats -> assertEqual "CLI --strategy must override config" "ddmin-only" (cliStrategy stats)
        , testCase "--no-result-oracle overrides a config-file true" $
            withCLIInput "SELECT 1;\nSELECT 2;\n" $ \input outFile -> do
                withCLIInput "{\"result_oracle\": true}" $ \cfg _ -> do
                    (code, _, err) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "--config"
                            , cfg
                            , "--no-result-oracle"
                            , "-c"
                            , "exit 0"
                            , "--out"
                            , outFile
                            , "--quiet"
                            , "--no-verbose"
                            ]
                    assertEqual ("--no-result-oracle override failed: " ++ err) ExitSuccess code
                    exists <- doesFileExist outFile
                    assertBool "external oracle ran after override" exists
        , testCase "--config rejects unknown keys, internal conflicts, and missing files" $
            withCLIInput "SELECT 1;" $ \input outFile -> do
                (badFileCode, _, badFileErr) <-
                    runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--config", "nonexistent-occam-config.json"]
                assertEqual "missing --config must exit 2" (ExitFailure 2) badFileCode
                assertBool "missing --config error mentions --config" ("--config" `isInfixOf` badFileErr)

                withCLIInput "{\"unknown_field\": 1}" $ \badKeyCfg _ -> do
                    (badKeyCode, _, badKeyErr) <-
                        runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--config", badKeyCfg, "--out", outFile]
                    assertEqual "unknown --config key must exit 2" (ExitFailure 2) badKeyCode
                    assertBool "unknown key message should mention key name" ("unknown_field" `isInfixOf` badKeyErr)

                withCLIInput "{\"strategy\": \"ddmin-only\", \"slicing\": true}" $ \conflictCfg _ -> do
                    (confCode, _, confErr) <-
                        runOccamCLI [input, "-d", "sqlite", "-c", "exit 0", "--config", conflictCfg, "--out", outFile]
                    assertEqual "conflicting --config options must exit 2" (ExitFailure 2) confCode
                    assertBool "conflict error should mention ddmin-only" ("ddmin-only" `isInfixOf` confErr)
        ]

traceCliTests :: TestTree
traceCliTests =
    testGroup
        "Trace output"
        [ testCase "config output preserves stdout and native slice analysis" $
            withCLIInput "CREATE TABLE t(x); INSERT INTO t VALUES (5); CREATE TABLE spare(y); SELECT x FROM t;" $ \input _ ->
                withCLIInput "" $ \tracePath _ ->
                    withCLIInput (BSC.pack ("{\"trace_out\":" ++ show tracePath ++ "}")) $ \config _ -> do
                        let args = [input, "-d", "sqlite", "--result-oracle", "--quiet"]
                        (baseline, original, baselineErr) <- runOccamCLI args
                        (code, output, err) <- runOccamCLI (args ++ ["--config", config])
                        assertEqual baselineErr ExitSuccess baseline
                        assertEqual err ExitSuccess code
                        assertEqual "trace never changes reduced stdout" original output
                        entries <- readTrace tracePath
                        checkTrace (BSC.pack output) entries
                        assertBool "recorded the native result statement" $
                            or [isJust (snapshotResult snapshot) | TraceRecord _ (TraceAnalysisSnapshot snapshot) <- entries]
                        assertBool "candidate contains original statement IDs" $
                            or
                                [isDeletion (candidatePatch candidate) | TraceRecord _ (TraceCandidateQueued candidate) <- entries]
        , testCase "exact rewrite traces derive the accepted minimum from rejected SQL" $
            withCLIInput "SELECT 12345, 67890;" $ \input outFile ->
                withCLIInput "" $ \tracePath _ -> do
                    let predicate = "sql=$(cat); [ \"$sql\" = 'SELECT 12345, 67890;' ] || [ \"$sql\" = 'SELECT 0, 1;' ]"
                    (code, _, err) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "-c"
                            , predicate
                            , "--strategy"
                            , "exact"
                            , "--scope"
                            , "syntax"
                            , "--out"
                            , outFile
                            , "--trace-out"
                            , tracePath
                            , "--quiet"
                            ]
                    assertEqual err ExitSuccess code
                    expected <- BS.readFile outFile
                    assertEqual "fixture optimum" "SELECT 0, 1;" expected
                    entries <- readTrace tracePath
                    checkTrace expected entries
                    let snapshots =
                            Map.fromList
                                [(snapshotId snapshot, snapshot) | TraceRecord _ (TraceAnalysisSnapshot snapshot) <- entries]
                        candidates =
                            [ (candidateId proposal, (source, bytes, candidatePatch proposal))
                            | TraceRecord _ (TraceCandidateQueued proposal) <- entries
                            , Just source <- [Map.lookup (candidateSnapshotId proposal) snapshots]
                            , Right bytes <- [applyTracePatch source (candidatePatch proposal)]
                            ]
                        rejected =
                            Set.fromList
                                [ bytes
                                | TraceRecord _ (TraceCandidateRetired ident execution) <- entries
                                , executionOutcome execution == Just OracleRejected
                                , Just (_, bytes, _) <- [lookup ident candidates]
                                ]
                    assertBool "accepted local patch uses a rejected parent snapshot" $
                        or
                            [ Set.member (unTraceBytes (snapshotSQL source)) rejected
                            | (_, (source, bytes, PatchSpanEdits _)) <- candidates
                            , bytes == expected
                            ]
                    assertBool "rewrite bounds certify the final result" $
                        TraceExactBound ExactReachableRewrites (BS.length expected) (BS.length expected)
                            `elem` map traceEvent entries
        , testCase "SQL file, stats stdout and trace stay separate" $
            withCLIInput "CREATE TABLE spare(y);SELECT 2;" $ \input output ->
                withCLIInput "" $ \tracePath _ -> do
                    (code, json, err) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "--result-oracle"
                            , "-o"
                            , output
                            , "--stats"
                            , "-"
                            , "--trace-out"
                            , tracePath
                            , "-q"
                            ]
                    assertEqual err ExitSuccess code
                    case eitherDecodeStrict' (TE.encodeUtf8 (T.pack json)) of
                        Left failure -> assertFailure failure
                        Right stats -> assertEqual "stdout contains CLI stats" EvaluationCompleted (cliStatus stats)
                    sql <- BS.readFile output
                    assertEqual "only SQL in the output file" "SELECT 2;" sql
                    checkTrace sql =<< readTrace tracePath
        , testCase "trace cannot overwrite an existing in-place backup" $
            withCLIInput "SELECT 1;" $ \input _ -> do
                let backup = input ++ ".bak"
                BS.writeFile backup "earlier backup"
                flip finally (removeFile backup) $ do
                    (code, out, err) <-
                        runOccamCLI [input, "-d", "sqlite", "--result-oracle", "-i", "--trace-out", backup]
                    assertEqual err (ExitFailure 2, "") (code, out)
                    assertEqual "backup preserved" "earlier backup" =<< BS.readFile backup
                    assertEqual "input preserved" "SELECT 1;" =<< BS.readFile input
        , testCase "trace path collisions are rejected before writing files" $
            withCLIInput "SELECT 1;" $ \input output -> do
                let args = [input, "-d", "sqlite", "--result-oracle", "--quiet"]
                forM_
                    [ ["--trace-out", input]
                    , ["--out", output, "--trace-out", output]
                    , ["--stats", output, "--trace-out", output]
                    , ["--trace-out", "-"]
                    ]
                    $ \options -> do
                        (code, _, err) <- runOccamCLI (args ++ options)
                        assertEqual err (ExitFailure 2) code
                        assertEqual "input preserved" "SELECT 1;" =<< BS.readFile input
                assertEqual "no outputs created" False =<< doesFileExist output
        , testCase "rejected preflight writes a terminal trace status" $
            withCLIInput "SELECT 1;" $ \input _ ->
                withCLIInput "" $ \tracePath _ -> do
                    (code, _, _) <-
                        runOccamCLI [input, "-d", "sqlite", "-c", "false", "--trace-out", tracePath, "--quiet"]
                    assertBool "preflight rejected" (code /= ExitSuccess)
                    entries <- readTrace tracePath
                    case reverse entries of
                        TraceRecord _ (TraceRunFinished summary) : _ -> do
                            assertEqual "terminal status" "preflight-failed" (resultStatus summary)
                            assertEqual "no successful validation" False (resultValidationPassed summary)
                        _ -> assertFailure "trace should include the failed preflight status"
        , testCase "--anonymize updates trace incumbent, emits anonymize stage, and records setting in stats" $ do
            let shortSql = "CREATE TABLE u(i INT); SELECT i FROM u;\n"
                predicate = "awk '/CREATE TABLE/ {c=1} /SELECT/ {s=1} END {exit !(c && s)}'"
            withCLIInput shortSql $ \input outFile ->
                withCLIInput "" $ \tracePath _ -> do
                    (code, statsOut, err) <-
                        runOccamCLI
                            [ input
                            , "-d"
                            , "sqlite"
                            , "-c"
                            , predicate
                            , "--anonymize"
                            , "--out"
                            , outFile
                            , "--stats"
                            , "-"
                            , "--trace-out"
                            , tracePath
                            , "--quiet"
                            ]
                    assertEqual err ExitSuccess code
                    anonOut <- BS.readFile outFile
                    assertBool
                        ("anonymized output grew past initial short names: " ++ BSC.unpack anonOut)
                        (BS.length anonOut > BS.length shortSql && "t0" `BS.isInfixOf` anonOut && "c0" `BS.isInfixOf` anonOut)
                    entries <- readTrace tracePath
                    checkTrace anonOut entries
                    let events = map traceEvent entries
                    assertBool
                        "trace records anonymize stage start"
                        (TraceStageStarted "anonymize" `elem` events)
                    assertBool
                        "trace records anonymize stage finish"
                        (any (\case TraceStageFinished "anonymize" _ _ _ -> True; _ -> False) events)
                    case ( eitherDecodeStrict' (BSC.pack statsOut)
                            >>= parseEither (withObject "stats" (.: "reduction_settings"))
                         ) ::
                            Either String (Map.Map String Value) of
                        Left decodeErr -> assertFailure decodeErr
                        Right settings ->
                            assertEqual "anonymize recorded in stats" (Just (Bool True)) (Map.lookup "anonymize" settings)
        ]
    where
        readTrace path = do
            bytes <- BS.readFile path
            either assertFailure pure (traverse decodeTraceLine (BSC.lines bytes))
        isDeletion (PatchStatementDeletions _) = True
        isDeletion _ = False
