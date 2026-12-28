{-# LANGUAGE OverloadedRecordDot #-}

-- | Atomic output writers, path collision validation, statement counting, and CLI stats summaries.
module Output (
    OutputPlan,
    computeSessionStats,
    countStatementsForCLI,
    dumpDependencyGraph,
    dumpStatementFacts,
    explainSliceRetention,
    lintStaticSQL,
    sliceStaticSQL,
    exitCliError,
    exitTimeout,
    readInputBytes,
    reportCliError,
    resolveOutputTargets,
    statsDestination,
    withTraceOutput,
    writeReductionOutputs,
) where

import Control.Monad (filterM, forM_, unless, when)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (
    GeneralCategory (Format),
    digitToInt,
    generalCategory,
    isControl,
    isDigit,
    toLower,
 )
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (find, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Occam.AtomicFile (writeAtomicBytes, writeAtomicBytesWithPermissionsOf, writeAtomicLazyBytes)
import Occam.Core (
    BarrierScope (..),
    Ident (identText),
    NameRef (..),
    ReadMode (..),
    ScopedBarrier (..),
    SessionInit,
    Span (..),
    Statement (..),
    StatementId (..),
    WriteKind (..),
    nameText,
 )
import Occam.Dependency (
    DependencyGraph (graphFastEdges),
    DependencyWitness (..),
    analyzeStatementsForLintDetailed,
    analyzeStatementsWithBarriers,
    analyzeStatementsWithWitnesses,
 )
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationStatus (..),
    Stats (..),
    sqlDialectName,
 )
import Occam.Facts (StatementUnit (unitStatement))
import Occam.Frontend.Pipeline (parseFrontendFiles)
import Occam.Logger (LogConfig (logFormat), LogFormat (..), Logger (loggerConfig), logError)
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    ParserError,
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
    statementSearchPolicyName,
 )
import Occam.Slicer (backwardSliceFast, reduceStatementDependencies)
import Occam.StaticAnalysis (
    LintReport (..),
    LintSummary (..),
    MigrationFile (..),
    MultiSliceResult (..),
    SliceDirection,
    SliceLineRef (..),
    analyzeStaticRisksDetailed,
    analyzeStaticRisksMulti,
    displayFileLabel,
    renderLintSarif,
    renderLintText,
    sameFileKey,
    selectLintTargets,
    staticSliceMultiSQL,
 )
import Occam.Trace (TraceSink (..), encodeTraceLine, nullTraceSink)
import Options (
    LintFormat (..),
    ReductionStrategy,
    SliceRequest (..),
    ValidatedOptions (..),
    scopeName,
    strategyName,
 )
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (takeExtension, (</>))
import System.IO (IOMode (AppendMode), hFlush, hPutStrLn, stderr, stdout, withBinaryFile)

-- | Terminate immediately with exit status @2@ for CLI usage\/validation failures.
exitCliError :: IO a
exitCliError = exitWith (ExitFailure 2)

-- | Terminate immediately with exit status @124@ when reduction hits timeout\/budget limits.
exitTimeout :: IO a
exitTimeout = exitWith (ExitFailure 124)

writeAtomicLazy :: FilePath -> BSL.ByteString -> IO ()
writeAtomicLazy "-" content = do
    BSL.putStr content
    hFlush stdout
writeAtomicLazy path content = writeAtomicLazyBytes path content

rejectPathCollision :: Logger -> Maybe FilePath -> Maybe FilePath -> T.Text -> IO ()
rejectPathCollision logger left right message =
    when (isJust left && left == right) (failCliPath logger message)

-- | Send a CLI error through the output format selected for this invocation.
reportCliError :: Logger -> T.Text -> T.Text -> IO ()
reportCliError logger component message = case logFormat (loggerConfig logger) of
    FormatJSON -> logError logger component message
    FormatText -> hPutStrLn stderr ("error: " ++ T.unpack message)

failCliPath :: Logger -> T.Text -> IO a
failCliPath logger message = do
    reportCliError logger "cli" message
    exitCliError

data SQLTarget = ToStdout | ToFile !FilePath | ReplaceInput !FilePath !FilePath

-- | Only a checked plan can reach the trace and reduction writers.
data OutputPlan = OutputPlan
    { planSQL :: !SQLTarget
    , planStats :: !(Maybe FilePath)
    , planTrace :: !(Maybe FilePath)
    }

statsDestination :: OutputPlan -> Maybe FilePath
statsDestination = planStats

-- | Compare canonical paths, but keep the user's paths for atomic writes and diagnostics.
resolveOutputTargets :: Logger -> ValidatedOptions -> IO OutputPlan
resolveOutputTargets logger ValidatedOptions {..} = do
    let sql
            | valInPlace = ReplaceInput valInputFile (valInputFile ++ ".bak")
            | Just file <- valOut, file /= "-" = ToFile file
            | otherwise = ToStdout
        reject = rejectPathCollision logger
    input <- canonicalInputPath valInputFile
    output <- case sql of
        ToStdout -> pure Nothing
        ToFile file -> resolveSeparateOutput logger input file
        ReplaceInput {} -> pure input

    backup <- case sql of
        ReplaceInput _ file | isJust valStatsFile || isJust valTraceFile -> canonicalFile file
        _ -> pure Nothing
    stats <- case valStatsFile of
        Nothing -> pure Nothing
        Just "-" -> case sql of
            ToStdout -> failCliPath logger "--stats - cannot be combined with writing reduced SQL to stdout"
            _ -> pure Nothing
        Just file -> do
            path <- canonicalFile file
            reject path input "--stats path must differ from the input path"
            reject path output "--stats path must differ from the output path"
            reject path backup "--stats path must differ from the in-place backup path"
            pure path
    forM_ valTraceFile \trace -> do
        when (trace == "-" || null trace) $
            failCliPath logger "--trace-out requires a file path"
        path <- canonicalFile trace
        forM_ [input, output, backup, stats] \other ->
            reject path other "--trace-out path must differ from input, output, backup and stats paths"
    pure OutputPlan {planSQL = sql, planStats = valStatsFile, planTrace = valTraceFile}

canonicalFile :: FilePath -> IO (Maybe FilePath)
canonicalFile file = Just <$> canonicalizePath file

canonicalInputPath :: FilePath -> IO (Maybe FilePath)
canonicalInputPath "-" = pure Nothing
canonicalInputPath file = canonicalFile file

resolveSeparateOutput :: Logger -> Maybe FilePath -> FilePath -> IO (Maybe FilePath)
resolveSeparateOutput logger input file = do
    path <- canonicalFile file
    rejectPathCollision logger input path "--out path must differ from the input path"
    pure path

withTraceOutput :: OutputPlan -> (TraceSink -> IO a) -> IO a
withTraceOutput OutputPlan {planTrace = Nothing} action = action nullTraceSink
withTraceOutput OutputPlan {planTrace = Just path} action = do
    -- Replace an existing destination before streaming, so an alias cannot
    -- truncate the underlying input file.
    writeAtomicBytes path BS.empty
    withBinaryFile path AppendMode $ \handle ->
        action (TraceSink (\record -> BSL.hPut handle (encodeTraceLine record) >> hFlush handle))

{- | Commit file output before stats, but flush stdout SQL only after stats.
Failed validation can still produce statistics without advertising a SQL path.
-}
writeReductionOutputs ::
    Logger -> OutputPlan -> BS.ByteString -> BS.ByteString -> Stats -> IO (Maybe FilePath)
writeReductionOutputs logger OutputPlan {planSQL, planStats} initialSQL reducedSQL stats = do
    let evaluation = stats.evaluation_metrics
        canWriteOutput =
            evaluation.validationPassed
                || evaluation.runStatus `elem` [EvaluationTimeout, EvaluationExecutionBudget]
        writeStats = forM_ planStats \path -> unless (null path) $ writeAtomicLazy path (encode stats)
    case (canWriteOutput, planSQL) of
        (False, _) -> do
            reportCliError
                logger
                "cli"
                "refusing to write output because final candidate failed target validation"
            writeStats
            pure Nothing
        (True, ToStdout) -> do
            writeStats
            BS.putStr reducedSQL
            hFlush stdout
            pure (Just "-")
        (True, ToFile path) -> do
            writeAtomicBytes path reducedSQL
            writeStats
            pure (Just path)
        (True, ReplaceInput _ _) | not evaluation.validationPassed -> do
            reportCliError
                logger
                "cli"
                "input and backup unchanged: final validation incomplete; use --out FILE on a new run to retain a checkpoint"
            writeStats
            pure Nothing
        (True, ReplaceInput input backup) -> do
            writeAtomicBytesWithPermissionsOf input backup initialSQL
            writeAtomicBytesWithPermissionsOf input input reducedSQL
            writeStats
            pure (Just input)

-- | Read the initial SQL input from stdin (@-@) or a file, exiting with a CLI error if missing.
readInputBytes :: Logger -> FilePath -> IO BS.ByteString
readInputBytes _ "-" = BS.getContents
readInputBytes logger inputFile = do
    isDir <- doesDirectoryExist inputFile
    when isDir do
        reportCliError
            logger
            "cli"
            ("directory inputs are only supported with --lint or --slice: " <> T.pack inputFile)
        exitCliError
    fileExists <- doesFileExist inputFile
    unless fileExists do
        reportCliError logger "cli" ("cannot open '" <> T.pack inputFile <> "': No such file or directory")
        exitFailure
    BS.readFile inputFile

-- | Count statements in a SQL buffer for CLI reporting, exiting cleanly on parse failure.
countStatementsForCLI :: Logger -> SQLDialect -> BS.ByteString -> IO Int
countStatementsForCLI logger dialect sql = do
    result <- countStatements dialect sql
    case result of
        Left err -> do
            let message = "SQL parser failed while counting statements: " <> T.pack (show err)
            reportCliError logger "parser" message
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
    Bool ->
    ReductionConfig ->
    ReductionStrategy ->
    EvaluationConfig ->
    EvaluationMetrics ->
    Stats
computeSessionStats initialBytes initialStmts reducedSQL reducedStmts initialStart initialEnd cacheEnabled anonymize reductionConfig strategy budgetConfig evaluation =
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
        , reduction_settings = reductionSettings cacheEnabled anonymize reductionConfig strategy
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

reductionSettings :: Bool -> Bool -> ReductionConfig -> ReductionStrategy -> Value
reductionSettings cacheEnabled anonymize ReductionConfig {..} strategy =
    object
        [ "slicing" .= reductionSlicing
        , "closure" .= reductionClosure
        , "statement_order" .= statementSearchPolicyName reductionStatementSearch
        , "scope" .= scopeName reductionIntraStatement reductionColumnMode
        , "ast_batching" .= reductionAstBatching
        , "unrestricted" .= reductionUnrestricted
        , "cache" .= cacheEnabled
        , "anonymize" .= anonymize
        , "dialect" .= sqlDialectName reductionDialect
        , "strategy" .= strategyName strategy
        ]

-- | Parse the input SQL and print per-statement frontend facts and edits to stdout (@--dump-facts@).
dumpStatementFacts :: Logger -> SQLDialect -> Bool -> FilePath -> IO ()
dumpStatementFacts logger dialect fkOn inputFile = do
    sql <- readInputBytes logger inputFile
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
            reportCliError logger "parser" ("failed to parse input: " <> parserErrorMessage err)
            exitFailure
        Right result -> BSL.putStr (encode (factDumpJson dialect result) <> "\n")

{- | Explain a witness in the conservative graph for this supplied SQL snapshot.
No candidate is generated or executed.
-}
explainSliceRetention :: Logger -> SQLDialect -> FilePath -> SliceRequest -> IO ()
explainSliceRetention logger dialect inputFile (SliceRequest root target) = do
    (statements, graph, barriers, parsed) <- readDependencySnapshot logger dialect inputFile
    requireStatement logger "root" root statements
    requireStatement logger "statement" target statements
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
            let links = zip path (drop 1 path)
            unless (null links) do
                let requests =
                        Map.fromListWith
                            Set.union
                            [(StatementId from, Set.singleton (StatementId to)) | (from, to) <- links]
                    (_, witnesses) = analyzeStatementsWithWitnesses (parsedInitialSession parsed) (parsedUnits parsed) requests
                putStrLn "Dependency witnesses (one modeled contribution per edge, when available):"
                forM_ links \(from, to) -> do
                    let reason = Map.lookup (StatementId from) witnesses >>= Map.lookup (StatementId to)
                    putStrLn ("  #" ++ show from ++ " -> #" ++ show to ++ ": " ++ renderDependencyWitness reason)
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

renderDependencyWitness :: Maybe DependencyWitness -> String
renderDependencyWitness = \case
    Nothing -> "unattributed static dependency"
    Just (RelationReadWitness ref mode columns) ->
        "modeled relation read: "
            ++ boundRelation ref
            ++ " ("
            ++ readLabel mode
            ++ columnLabel "requested columns" columns
            ++ ")"
    Just (RelationWriteWitness ref kind columns) ->
        "modeled relation write: "
            ++ boundRelation ref
            ++ " ("
            ++ writeLabel kind
            ++ columnLabel "written columns" columns
            ++ ")"
    Just (RelationNameWitness ref) -> "modeled name binding history for " ++ boundRelation ref
    Just TransactionWitness -> "transaction context"
    Just ConservativeTransactionWitness -> "conservative transaction history"
    Just BarrierHistoryWitness -> "conservative barrier or session history"
    Just ReplayHistoryWitness -> "conservative replay history"
    where
        boundRelation ref =
            (if nameRefTemp ref then "temporary " else "")
                ++ T.unpack (displayText (nameText (nameRefName ref)))
        readLabel ReadSchema = "schema"
        readLabel ReadData = "data"
        readLabel ReadRowCount = "row count"
        readLabel ReadRowExistence = "row existence"
        readLabel _ = "special input"
        writeLabel (InsertWrite _) = "insert"
        writeLabel (UpdateWrite _) = "update"
        writeLabel (DeleteWrite _) = "delete"
        writeLabel MergeWrite {} = "merge"
        writeLabel TruncateWrite {} = "truncate"
        columnLabel _ [] = ""
        columnLabel label columns = "; " ++ label ++ ": " ++ T.unpack (T.intercalate ", " (map (displayText . identText) columns))

{- | Print the conservative input graph, or the real induced backward slice.
Graphviz is not invoked by Occam. Unless @fullEdges@ holds, the emitted
edges are the transitive reduction of the visible graph: reachability (and
therefore every backward slice) is preserved, while edges already implied
by a longer dependency path are omitted so the drawing stays readable.
-}
dumpDependencyGraph :: Logger -> SQLDialect -> FilePath -> Maybe Int -> Bool -> IO ()
dumpDependencyGraph logger dialect inputFile root fullEdges = do
    (statements, graph, barriers, _) <- readDependencySnapshot logger dialect inputFile
    forM_ root \sid -> requireStatement logger "root" sid statements
    let visible =
            maybe (IntMap.keysSet statements) (`backwardSliceFast` graph) root
                `IntSet.intersection` IntMap.keysSet statements
        visibleEdges =
            IntMap.map
                (`IntSet.intersection` visible)
                (IntMap.restrictKeys (graphFastEdges graph) visible)
        drawnEdges =
            if fullEdges then visibleEdges else reduceStatementDependencies visibleEdges
        -- Numeric statement IDs never contain any input text.
        nodeId sid = "s" <> T.pack (show sid)
        line row = BS.putStr (TE.encodeUtf8 (row <> "\n"))
    line "digraph occam_dependencies {"
    line "  graph [rankdir=LR, charset=\"UTF-8\", nodesep=0.35, ranksep=0.75];"
    line "  node [shape=box, fontsize=10];"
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
            label = dotLabel (statementLabel stmt : dotPreviewLines stmt ++ barrierLines)
            barrierAttrs = if null observed then "" else ", style=filled, fillcolor=\"#fff3cd\""
            rootAttrs = if root == Just sid then ", peripheries=2" else ""
        line ("  " <> nodeId sid <> " [label=" <> label <> barrierAttrs <> rootAttrs <> "];")
    forM_ (IntMap.toAscList drawnEdges) \(sid, dependencies) ->
        forM_ (IntSet.toAscList dependencies) \dep ->
            line ("  " <> nodeId sid <> " -> " <> nodeId dep <> ";")
    line "}"

{- | Emit an exact-byte backward or forward SQL slice derived from the static
dependency graph with global barriers relaxed so dump boilerplate does not glue
unrelated objects together. Supports an ordered sequence of SQL files and
directories (expanded in natural @*.sql@ order). No SQL is executed.
-}
sliceStaticSQL ::
    Logger ->
    SQLDialect ->
    [FilePath] ->
    SliceDirection ->
    [SliceLineRef] ->
    [T.Text] ->
    Maybe FilePath ->
    IO ()
sliceStaticSQL logger dialect rawInputs direction lineRefs objects outPath = do
    (inputFiles, aliases) <- expandMigrationInputs logger rawInputs
    (initialSession, files) <- readMigrationFiles logger dialect inputFiles
    let resolveLine = \case
            SliceFileLine path lineNo -> SliceFileLine (resolveMigrationAlias aliases path) lineNo
            lineRef -> lineRef
    result <-
        either (failCliPath logger) pure $
            staticSliceMultiSQL dialect initialSession files direction (map resolveLine lineRefs) objects
    when (msrRelaxedGlobalBarriers result > 0) $
        hPutStrLn
            stderr
            ( "note: relaxed "
                ++ show (msrRelaxedGlobalBarriers result)
                ++ " statement(s) with global effects while slicing; review output if session settings or procedural bodies matter."
            )
    forM_ (msrSqliteRollbackNotes result) $
        hPutStrLn stderr . ("note: " ++) . T.unpack
    writeBytesDestination logger inputFiles outPath (msrCombinedSQL result)

{- | Run static migration and dependency risk checks without executing SQL.
Replays ordered SQL files and directories so live catalog and transaction state
carry across migrations. Optional @--only@ filters findings to specific file(s)
while still replaying the full sequence. Writes the full report before exiting
nonzero on errors, or on warnings when the caller requests it.
-}
lintStaticSQL ::
    Logger ->
    SQLDialect ->
    [FilePath] ->
    [FilePath] ->
    Bool ->
    LintFormat ->
    Maybe FilePath ->
    IO ()
lintStaticSQL logger dialect rawInputs onlyFiles warningsAsErrors fmt outPath = do
    (inputFiles, aliases) <- expandMigrationInputs logger rawInputs
    (defaultArtifact, report) <- case (onlyFiles, inputFiles) of
        ([], [inputFile]) -> do
            (sql, parsed) <- readParsedSnapshot logger dialect inputFile
            let units = parsedUnits parsed
                initialSession = parsedInitialSession parsed
                (graph, _, lintDetails) = analyzeStatementsForLintDetailed initialSession units
            pure
                ( T.pack inputFile
                , analyzeStaticRisksDetailed dialect initialSession sql units graph lintDetails
                )
        _ -> do
            (initialSession, files) <- readMigrationFiles logger dialect inputFiles
            scoped <-
                either (failCliPath logger) pure $
                    selectLintTargets (map (T.pack . resolveMigrationAlias aliases) onlyFiles) files
            let fallbackUri = case inputFiles of
                    f : _ -> T.pack f
                    [] -> "-"
            pure (fallbackUri, analyzeStaticRisksMulti dialect initialSession scoped)
    let rendered = case fmt of
            LintText -> TE.encodeUtf8 (renderLintText report)
            LintJSON -> BSL.toStrict (encode report <> "\n")
            LintSARIF -> BSL.toStrict (encode (renderLintSarif defaultArtifact report) <> "\n")
    writeBytesDestination logger inputFiles outPath rendered
    let summary = lintSummary report
    when (summaryErrors summary > 0 || (warningsAsErrors && summaryWarnings summary > 0)) exitFailure

{- | Replay each canonical input once, preserving the exact supplied aliases
to its first representative for explicit file selectors.
-}
expandMigrationInputs :: Logger -> [FilePath] -> IO ([FilePath], [(FilePath, FilePath)])
expandMigrationInputs logger inputs = do
    expanded <- concat <$> traverse expandOne inputs
    dedupCanonical expanded
    where
        expandOne "-" = pure ["-"]
        expandOne path = do
            isDir <- doesDirectoryExist path
            if not isDir
                then pure [path]
                else do
                    names <- sortOn naturalKey <$> listDirectory path
                    let sqlPaths = [path </> name | name <- names, map toLower (takeExtension name) == ".sql"]
                    files <- filterM doesFileExist sqlPaths
                    when (null files) $
                        failCliPath logger ("directory contains no .sql files: " <> T.pack path)
                    pure files

        dedupCanonical = go Map.empty [] []
            where
                go _ acc aliases [] = pure (reverse acc, reverse aliases)
                go seen acc aliases (p : rest) = do
                    canon <- if p == "-" then pure "-" else canonicalizePath p
                    case Map.lookup canon seen of
                        Just representative -> go seen acc ((p, representative) : aliases) rest
                        Nothing -> go (Map.insert canon p seen) (p : acc) aliases rest

-- Only resolve a supplied alias with the same native path identity as
-- the selector. Bare basename lookup remains the static analyzer's job.
resolveMigrationAlias :: [(FilePath, FilePath)] -> FilePath -> FilePath
resolveMigrationAlias aliases query =
    maybe query snd (find (sameFileKey (T.pack query) . T.pack . fst) aliases)

data NatChunk = NatText !String | NatNum !Integer
    deriving (Eq, Ord)

naturalKey :: String -> ([NatChunk], String)
naturalKey s = (chunks s, s)
    where
        chunks [] = []
        chunks str@(c : _)
            | isDigit c =
                let (ds, rest) = span isDigit str
                    num = foldl' (\acc d -> acc * 10 + toInteger (digitToInt d)) 0 ds
                 in NatNum num : chunks rest
            | otherwise =
                let (ts, rest) = break isDigit str
                 in NatText (map toLower ts) : chunks rest

readMigrationFiles ::
    Logger ->
    SQLDialect ->
    [FilePath] ->
    IO (SessionInit, [MigrationFile])
readMigrationFiles logger dialect inputFiles = case NE.nonEmpty inputFiles of
    Nothing -> failCliPath logger "no input SQL files provided"
    Just paths -> do
        sources <- traverse (readInputBytes logger) paths
        parsed <-
            either (\(path, err) -> reportParseError logger (Just (displayFileLabel (T.pack path))) err) pure $
                parseFrontendFiles (defaultParseOptions dialect) (NE.zip paths sources)
        let files = zipWith3 migration inputFiles (NE.toList sources) (NE.toList parsed)
        pure (parsedInitialSession (NE.head parsed), files)
    where
        migration path sql parsed = MigrationFile (T.pack path) sql (parsedUnits parsed) True

writeBytesDestination :: Logger -> [FilePath] -> Maybe FilePath -> BS.ByteString -> IO ()
writeBytesDestination _ _ Nothing content = BS.putStr content
writeBytesDestination _ _ (Just "-") content = BS.putStr content
writeBytesDestination logger inputFiles (Just path) content = do
    forM_ inputFiles \inputFile -> do
        input <- canonicalInputPath inputFile
        _ <- resolveSeparateOutput logger input path
        pure ()
    writeAtomicBytes path content

readParsedSnapshot ::
    Logger ->
    SQLDialect ->
    FilePath ->
    IO (BS.ByteString, ParsedSQL)
readParsedSnapshot logger dialect inputFile = do
    sql <- readInputBytes logger inputFile
    parsed <-
        parseSQL (defaultParseOptions dialect) sql >>= either (reportParseError logger Nothing) pure
    pure (sql, parsed)

reportParseError :: Logger -> Maybe T.Text -> ParserError -> IO a
reportParseError logger source err = do
    reportCliError
        logger
        "parser"
        ( "failed to parse input"
            <> maybe "" (\label -> " '" <> label <> "'") source
            <> ": "
            <> parserErrorMessage err
        )
    exitFailure

readDependencySnapshot ::
    Logger ->
    SQLDialect ->
    FilePath ->
    IO (IntMap.IntMap Statement, DependencyGraph, Map.Map StatementId [ScopedBarrier], ParsedSQL)
readDependencySnapshot logger dialect inputFile = do
    (_, parsed) <- readParsedSnapshot logger dialect inputFile
    let units = parsedUnits parsed
        statements = IntMap.fromList [(unStatementId (stmtId stmt), stmt) | stmt <- map unitStatement units]
        (graph, barriers) = analyzeStatementsWithBarriers (parsedInitialSession parsed) units
    pure (statements, graph, barriers, parsed)

requireStatement :: Logger -> T.Text -> Int -> IntMap.IntMap Statement -> IO ()
requireStatement logger label sid statements
    | IntMap.null statements = failCliPath logger "input contains no SQL statements"
    | not (IntMap.member sid statements) =
        failCliPath
            logger
            ( label
                <> " #"
                <> T.pack (show sid)
                <> " does not exist (valid statement IDs: 1.."
                <> T.pack (show (IntMap.size statements))
                <> ")"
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
        (prefix, suffix) = T.splitAt 96 preview
     in displayText (prefix <> if T.null suffix then "" else "…")

{- | The DOT preview, wrapped to short lines so nodes stay compact. The
total content matches 'statementPreview'; only line breaks differ.
-}
dotPreviewLines :: Statement -> [T.Text]
dotPreviewLines = map displayText . wrapPreviewLines 40 . T.words . statementPreview

wrapPreviewLines :: Int -> [T.Text] -> [T.Text]
wrapPreviewLines _ [] = [""]
wrapPreviewLines width (word : rest) = go word rest
    where
        go cur [] = [cur]
        go cur (next : more)
            | T.length cur + 1 + T.length next <= width = go (cur <> " " <> next) more
            | otherwise = cur : go next more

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
