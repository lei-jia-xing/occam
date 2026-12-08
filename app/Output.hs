{-# LANGUAGE OverloadedRecordDot #-}

-- | Atomic output writers, path collision validation, statement counting, and CLI stats summaries.
module Output (
    computeSessionStats,
    countStatementsForCLI,
    dumpDependencyGraph,
    dumpStatementFacts,
    explainSliceRetention,
    exitCliError,
    exitTimeout,
    readInputBytes,
    resolveOutputTargets,
    writeReductionOutputs,
) where

import Control.Monad (forM_, unless, when)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (GeneralCategory (Format), generalCategory, isControl)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Occam.AtomicFile (writeAtomicBytes, writeAtomicBytesWithPermissionsOf, writeAtomicLazyBytes)
import Occam.Core (
    BarrierScope (..),
    NameRef (nameRefName),
    ScopedBarrier (..),
    Span (..),
    Statement (..),
    StatementId (..),
    nameText,
 )
import Occam.Dependency (DependencyGraph (graphFastEdges), analyzeStatementsWithBarriers)
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationStatus (..),
    Stats (..),
    sqlDialectName,
 )
import Occam.Facts (StatementUnit (unitStatement))
import Occam.Logger (Logger, logError)
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect,
    ServerConfig (..),
    countStatements,
    defaultParseOptions,
    factDumpJson,
    parseSQL,
    parserErrorMessage,
 )
import Occam.Reducer (
    ReductionConfig (..),
    columnModeName,
    statementSearchPolicyName,
 )
import Occam.Slicer (backwardSliceFast)
import Options (ReductionStrategy, SliceRequest (..), strategyName)
import System.Directory (canonicalizePath, doesFileExist)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hFlush, hPutStrLn, stderr, stdout)

-- | Terminate immediately with exit status @2@ for CLI usage\/validation failures.
exitCliError :: IO a
exitCliError = exitWith (ExitFailure 2)

-- | Terminate immediately with exit status @124@ when reduction hits timeout\/budget limits.
exitTimeout :: IO a
exitTimeout = exitWith (ExitFailure 124)

writeAtomicFile :: FilePath -> BS.ByteString -> IO ()
writeAtomicFile "-" content = do
    BS.putStr content
    hFlush stdout
writeAtomicFile path content = writeAtomicBytes path content

writeAtomicLazy :: FilePath -> BSL.ByteString -> IO ()
writeAtomicLazy "-" content = do
    BSL.putStr content
    hFlush stdout
writeAtomicLazy path content = writeAtomicLazyBytes path content

rejectPathCollision :: Maybe FilePath -> Maybe FilePath -> String -> IO ()
rejectPathCollision left right message =
    when (isJust left && left == right) (failCliPath message)

failCliPath :: String -> IO a
failCliPath message = do
    hPutStrLn stderr ("error: " ++ message)
    exitCliError

-- | Ensure stats and output file paths do not collide with inputs or backups.
validateOutputPaths :: FilePath -> FilePath -> Bool -> Bool -> Maybe FilePath -> IO ()
validateOutputPaths input target writesStdout inPlace statsFile = do
    inputPath <- traverse canonicalizePath (if input == "-" then Nothing else Just input)
    targetPath <- traverse canonicalizePath (if writesStdout then Nothing else Just target)
    unless inPlace $
        rejectPathCollision
            inputPath
            targetPath
            "--out path must differ from the input path (use --in-place)"
    forM_ statsFile (validateStatsPath input writesStdout inPlace inputPath targetPath)

validateStatsPath ::
    FilePath -> Bool -> Bool -> Maybe FilePath -> Maybe FilePath -> FilePath -> IO ()
validateStatsPath _ True _ _ _ "-" =
    failCliPath "--stats - cannot be combined with writing reduced SQL to stdout"
validateStatsPath _ False _ _ _ "-" = pure ()
validateStatsPath input _ inPlace inputPath targetPath stats = do
    statsPath <- Just <$> canonicalizePath stats
    rejectPathCollision statsPath inputPath "--stats path must differ from the input path"
    rejectPathCollision statsPath targetPath "--stats path must differ from the output path"
    when inPlace $ do
        backupPath <- Just <$> canonicalizePath (input ++ ".bak")
        rejectPathCollision statsPath backupPath "--stats path must differ from the in-place backup path"

-- | Ensure output and @--stats@ paths do not collide with the input file, backup, or each other.
resolveOutputTargets ::
    FilePath ->
    Maybe FilePath ->
    Bool ->
    Maybe FilePath ->
    Maybe FilePath ->
    IO (Bool, FilePath, FilePath)
resolveOutputTargets inputFile outputFile inPlace statsFile traceFile = do
    let targetMinimalPath = fromMaybe (if inPlace then inputFile else "-") outputFile
        writeToStdout = targetMinimalPath == "-"
        statsPath = fromMaybe "" statsFile
    validateOutputPaths inputFile targetMinimalPath writeToStdout inPlace statsFile
    forM_ traceFile \trace -> do
        when (trace == "-" || null trace) $
            failCliPath "--trace-out requires a file path"
        path <- Just <$> canonicalizePath trace
        let reserved = [inputFile, targetMinimalPath] ++ maybe [] pure statsFile ++ [inputFile ++ ".bak" | inPlace]
        forM_ (filter (/= "-") reserved) \existing -> do
            other <- Just <$> canonicalizePath existing
            rejectPathCollision
                path
                other
                "--trace-out path must differ from input, output, backup and stats paths"
    pure (writeToStdout, targetMinimalPath, statsPath)

-- | Atomically write reduced SQL, optional @.bak@ backup, and optional @stats.json@ output.
writeReductionOutputs ::
    Logger ->
    FilePath ->
    Bool ->
    Bool ->
    FilePath ->
    FilePath ->
    BS.ByteString ->
    BS.ByteString ->
    Stats ->
    EvaluationMetrics ->
    IO ()
writeReductionOutputs logger inputFile inPlace writeToStdout targetMinimalPath statsPath initialSQL reducedSQL stats evaluation = do
    let canWriteOutput =
            evaluation.validationPassed
                || evaluation.runStatus `elem` [EvaluationTimeout, EvaluationExecutionBudget]
    unless canWriteOutput do
        let msg = "refusing to write output because final candidate failed target validation"
        logError logger "cli" (T.pack msg)
        hPutStrLn stderr ("error: " ++ msg)

    when (not writeToStdout && canWriteOutput) do
        if inPlace
            then do
                writeAtomicBytesWithPermissionsOf inputFile (inputFile ++ ".bak") initialSQL
                writeAtomicBytesWithPermissionsOf inputFile targetMinimalPath reducedSQL
            else writeAtomicFile targetMinimalPath reducedSQL

    unless (null statsPath) do
        writeAtomicLazy statsPath (encode stats)

    when (writeToStdout && canWriteOutput) do
        BS.putStr reducedSQL
        hFlush stdout

-- | Read the initial SQL input from stdin (@-@) or a file, exiting with a CLI error if missing.
readInputBytes :: Maybe Logger -> FilePath -> IO BS.ByteString
readInputBytes _ "-" = BS.getContents
readInputBytes mLogger inputFile = do
    fileExists <- doesFileExist inputFile
    unless fileExists do
        let msg = "cannot open '" ++ inputFile ++ "': No such file or directory"
        forM_ mLogger (\logger -> logError logger "cli" (T.pack msg))
        hPutStrLn stderr ("error: " ++ msg)
        exitFailure
    BS.readFile inputFile

-- | Count statements in a SQL buffer for CLI reporting, exiting cleanly on parse failure.
countStatementsForCLI :: Logger -> SQLDialect -> BS.ByteString -> IO Int
countStatementsForCLI logger dialect sql = do
    result <- countStatements dialect sql
    case result of
        Left err -> do
            let message = "SQL parser failed while counting statements: " <> T.pack (show err)
            logError logger "parser" message
            hPutStrLn stderr ("error: " ++ T.unpack message)
            exitFailure
        Right count -> pure count

-- | Assemble the serialized 'Stats' report for a completed reduction session.
computeSessionStats ::
    Int ->
    Int ->
    BS.ByteString ->
    Int ->
    UTCTime ->
    UTCTime ->
    Bool ->
    ReductionConfig ->
    ReductionStrategy ->
    EvaluationConfig ->
    EvaluationMetrics ->
    Stats
computeSessionStats initialBytes initialStmts reducedSQL reducedStmts initialStart initialEnd cacheEnabled reductionConfig strategy budgetConfig evaluation =
    Stats
        { initial_bytes = initialBytes
        , reduced_bytes = reducedBytes
        , reduction_ratio = ratio
        , initial_statements = initialStmts
        , reduced_statements = reducedStmts
        , oracle_executions = totalOracleExecutions
        , oracle_attempts = totalOracleAttempts
        , initial_oracle_observations = budgetConfig.preflightAttempts
        , cache_hits = totalHits
        , cache_misses = totalMisses
        , cache_joins = evaluation.cacheJoins
        , cache_hit_ratio = hitRatio
        , cancelled_observations = evaluation.cancelledObservations
        , status = evaluation.runStatus
        , reduction_settings = reductionSettings cacheEnabled reductionConfig strategy
        , evaluation_budget = budgetConfig
        , evaluation_metrics = evaluation
        , initial_oracle_seconds = initialOracleSeconds
        , elapsed_seconds = evaluation.totalSeconds
        }
    where
        totalHits = evaluation.cacheHits
        totalMisses = evaluation.cacheMisses
        totalLookups = totalHits + totalMisses
        hitRatio =
            if totalLookups > 0
                then fromIntegral totalHits / fromIntegral totalLookups
                else 0.0
        reducedBytes = BS.length reducedSQL
        ratio =
            if initialBytes > 0
                then (1.0 - (fromIntegral reducedBytes / fromIntegral initialBytes :: Double)) * 100.0
                else 0.0
        initialOracleSeconds = realToFrac (diffUTCTime initialEnd initialStart)
        totalOracleExecutions =
            budgetConfig.preflightAttempts
                + evaluation.databaseObservations
                + evaluation.validationDatabaseObservations
        totalOracleAttempts =
            budgetConfig.preflightAttempts
                + evaluation.oracleAttempts
                + evaluation.validationObservations

reductionSettings :: Bool -> ReductionConfig -> ReductionStrategy -> Value
reductionSettings cacheEnabled ReductionConfig {..} strategy =
    object
        [ "slicing" .= reductionSlicing
        , "closure" .= reductionClosure
        , "statement_order" .= statementSearchPolicyName reductionStatementSearch
        , "intra_statement" .= reductionIntraStatement
        , "ast_batching" .= reductionAstBatching
        , "column_mode" .= columnModeName reductionColumnMode
        , "unrestricted" .= reductionUnrestricted
        , "cache" .= cacheEnabled
        , "dialect" .= sqlDialectName reductionDialect
        , "strategy" .= strategyName strategy
        ]

-- | Parse the input SQL and print per-statement frontend facts and edits to stdout (@--dump-facts@).
dumpStatementFacts :: SQLDialect -> Bool -> FilePath -> IO ()
dumpStatementFacts dialect fkOn inputFile = do
    sql <- readInputBytes Nothing inputFile
    let baseOptions = defaultParseOptions dialect
        parseOptions
            | fkOn =
                baseOptions
                    { parseServerConfig =
                        (parseServerConfig baseOptions) {serverForeignKeyChecks = Just True}
                    }
            | otherwise = baseOptions
    parsed <- parseSQL parseOptions sql
    case parsed of
        Left err -> do
            hPutStrLn stderr ("error: failed to parse input: " ++ T.unpack (parserErrorMessage err))
            exitFailure
        Right result -> BSL.putStr (encode (factDumpJson dialect result) <> "\n")

{- | Explain a witness in the conservative graph for this supplied SQL snapshot.
No candidate is generated or executed.
-}
explainSliceRetention :: SQLDialect -> FilePath -> SliceRequest -> IO ()
explainSliceRetention dialect inputFile (SliceRequest root target) = do
    (statements, graph, barriers) <- readDependencySnapshot dialect inputFile
    requireStatement "root" root statements
    requireStatement "statement" target statements
    case shortestDependencyPath (graphFastEdges graph) root target of
        Nothing ->
            putStrLn
                ( "Statement #"
                    ++ show target
                    ++ " is outside the static backward slice of root #"
                    ++ show root
                    ++ "."
                )
        Just path -> do
            if root == target
                then putStrLn ("Statement #" ++ show root ++ " is the selected root.")
                else
                    putStrLn
                        ( "Statement #"
                            ++ show target
                            ++ " is retained in the static backward slice of root #"
                            ++ show root
                            ++ "."
                        )
            putStrLn "Graph path (dependent -> prerequisite; UTF-8 byte ranges):"
            forM_ (zip ("  " : repeat "  -> ") path) \(prefix, sid) ->
                forM_ (IntMap.lookup sid statements) \stmt -> do
                    putStrLn (prefix ++ T.unpack (statementLabel stmt <> " " <> statementPreview stmt))
            let observed =
                    [ (sid, barrier)
                    | sid <- path
                    , barrier <- Map.findWithDefault [] (StatementId sid) barriers
                    ]
            unless (null observed) do
                putStrLn "Barrier actions observed on path statements (not edge attributions):"
                forM_ observed \(sid, barrier) ->
                    putStrLn
                        ( "  #"
                            ++ show sid
                            ++ ": "
                            ++ show (barrierReason barrier)
                            ++ " ("
                            ++ T.unpack (scopeLabel (barrierScope barrier))
                            ++ ")"
                        )
    putStrLn
        "This is the conservative input graph under static session defaults, not a reduction trace."
    putStrLn "No oracle was run. This does not decide whether deletion would be accepted."

{- | Print the conservative input graph, or the real induced backward slice.
Graphviz is not invoked by Occam.
-}
dumpDependencyGraph :: SQLDialect -> FilePath -> Maybe Int -> IO ()
dumpDependencyGraph dialect inputFile root = do
    (statements, graph, barriers) <- readDependencySnapshot dialect inputFile
    forM_ root \sid -> requireStatement "root" sid statements
    let visible =
            maybe (IntMap.keysSet statements) (`backwardSliceFast` graph) root
                `IntSet.intersection` IntMap.keysSet statements
        -- Numeric statement IDs never contain any input text.
        nodeId sid = "s" <> T.pack (show sid)
        line row = BS.putStr (TE.encodeUtf8 (row <> "\n"))
    line "digraph occam_dependencies {"
    line "  graph [rankdir=LR, charset=\"UTF-8\"];"
    line "  node [shape=box];"
    forM_ (IntMap.toAscList (IntMap.restrictKeys statements visible)) \(sid, stmt) -> do
        let observed = Map.findWithDefault [] (StatementId sid) barriers
            barrierLines =
                [ "Barrier: "
                    <> T.pack (show (barrierReason barrier))
                    <> " ("
                    <> scopeLabel (barrierScope barrier)
                    <> ")"
                | barrier <- observed
                ]
            label = dotLabel (statementLabel stmt : statementPreview stmt : barrierLines)
            barrierAttrs = if null observed then "" else ", style=filled, fillcolor=\"#fff3cd\""
            rootAttrs = if root == Just sid then ", peripheries=2" else ""
        line ("  " <> nodeId sid <> " [label=" <> label <> barrierAttrs <> rootAttrs <> "];")
    forM_ (IntMap.toAscList (IntMap.restrictKeys (graphFastEdges graph) visible)) \(sid, dependencies) ->
        forM_ (IntSet.toAscList (IntSet.intersection dependencies visible)) \dep ->
            line ("  " <> nodeId sid <> " -> " <> nodeId dep <> ";")
    line "}"

readDependencySnapshot ::
    SQLDialect ->
    FilePath ->
    IO (IntMap.IntMap Statement, DependencyGraph, Map.Map StatementId [ScopedBarrier])
readDependencySnapshot dialect inputFile = do
    sql <- readInputBytes Nothing inputFile
    parseSQL (defaultParseOptions dialect) sql >>= \case
        Left err -> do
            hPutStrLn stderr ("error: failed to parse input: " ++ T.unpack (parserErrorMessage err))
            exitFailure
        Right parsed ->
            let units = parsedUnits parsed
                statements = IntMap.fromList [(unStatementId (stmtId stmt), stmt) | stmt <- map unitStatement units]
                (graph, barriers) = analyzeStatementsWithBarriers (parsedInitialSession parsed) units
             in pure (statements, graph, barriers)

requireStatement :: String -> Int -> IntMap.IntMap Statement -> IO ()
requireStatement label sid statements
    | IntMap.null statements = failCliPath "input contains no SQL statements"
    | not (IntMap.member sid statements) =
        failCliPath
            ( label
                ++ " #"
                ++ show sid
                ++ " does not exist (valid statement IDs: 1.."
                ++ show (IntMap.size statements)
                ++ ")"
            )
    | otherwise = pure ()

statementLabel :: Statement -> T.Text
statementLabel stmt =
    let Span start end = stmtSpan stmt
     in "#"
            <> T.pack (show (unStatementId (stmtId stmt)))
            <> " ["
            <> T.pack (show start)
            <> ","
            <> T.pack (show end)
            <> ")"

statementPreview :: Statement -> T.Text
statementPreview stmt =
    let preview = T.unwords (T.words (TE.decodeUtf8With lenientDecode (stmtRaw stmt)))
     in displayText (T.take 96 preview <> if T.length preview > 96 then "…" else "")

displayText :: T.Text -> T.Text
displayText = T.map (\c -> if isControl c || generalCategory c == Format then '�' else c)

scopeLabel :: BarrierScope -> T.Text
scopeLabel = \case
    GlobalScope -> "global"
    RelationScope nr -> "relation " <> displayText (nameText (nameRefName nr))
    SchemaScope name -> "schema " <> displayText (nameText name)
    other -> displayText (T.pack (show other))

{- | Escape the quoted DOT token as well as Graphviz's escString
substitutions (\\N, \\G, \\n, etc.). Only the caller's line breaks are
introduced as Graphviz escapes; input backslashes always stay literal.
-}
dotLabel :: [T.Text] -> T.Text
dotLabel lines' = "\"" <> T.intercalate "\\n" (map (T.concatMap escape) lines') <> "\""
    where
        escape '"' = "\\\""
        escape '\\' = "\\\\"
        escape c = T.singleton c

{- | Breadth-first search; increasing statement IDs break ties within each
adjacency list. Predecessors stored in @parents@ form a genuine witness.
-}
shortestDependencyPath :: IntMap.IntMap IntSet.IntSet -> Int -> Int -> Maybe [Int]
shortestDependencyPath edges root target = walk (Seq.singleton root) (IntMap.singleton root root)
    where
        walk !pending !parents = case Seq.viewl pending of
            Seq.EmptyL -> Nothing
            node Seq.:< remaining
                | node == target -> reconstruct parents target []
                | otherwise ->
                    let (more, nextParents) =
                            IntSet.foldl'
                                (add node)
                                (remaining, parents)
                                (IntMap.findWithDefault IntSet.empty node edges)
                     in walk more nextParents
        add parent (pending, parents) node
            | IntMap.member node parents = (pending, parents)
            | otherwise = (pending Seq.|> node, IntMap.insert node parent parents)
        reconstruct parents node later
            | node == root = Just (root : later)
            | otherwise = do
                parent <- IntMap.lookup node parents
                reconstruct parents parent (node : later)
