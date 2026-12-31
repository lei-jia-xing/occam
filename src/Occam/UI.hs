{-# LANGUAGE OverloadedRecordDot #-}

-- | Terminal progress rendering and summary formatting for CLI reduction runs.
module Occam.UI (
    UIConfig (..),
    UI (..),
    FinishNoteKind (..),
    FinishNote (..),
    FinishSummary (..),
    newUI,
    formatSize,
    formatRatio,
    formatInt,
) where

import Control.Monad (forM_, when)
import Data.Char (toUpper)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Time.Clock (diffUTCTime)
import Numeric (showFFloat)
import Occam.Evaluation (
    EvaluationMetrics (..),
    EvaluationProgress (..),
    EvaluationStatus (..),
    Stats (..),
 )
import Occam.Oracle (OracleStatus (InfrastructureError, Rejected, TimedOut))
import System.Console.ANSI (
    Color (..),
    ColorIntensity (..),
    ConsoleIntensity (..),
    ConsoleLayer (..),
    SGR (..),
    hSupportsANSI,
    setSGRCode,
 )
import System.IO (hFlush, hPutStrLn, stderr)
import System.ProgressBar (
    Label (..),
    OnComplete (..),
    Progress (..),
    ProgressBarWidth (..),
    Style (..),
    Timing (..),
    defStyle,
    hNewProgressBar,
    updateProgress,
 )

-- | Visual and verbosity settings controlling terminal UI progress output.
data UIConfig = UIConfig
    { uiTargetFile :: !FilePath
    , uiInitialBytes :: !Int
    , uiInitialStmts :: !Int
    , uiDialect :: !Text
    , uiQuiet :: !Bool
    , uiVerbose :: !Bool
    , uiUseColor :: !Bool
    }
    deriving (Eq, Show)

data ProgressInfo = ProgressInfo
    { piPhase :: !Text
    , piCurrentStmts :: !Int
    , piInitialStmts :: !Int
    , piCurrentBytes :: !Int
    , piTotalRuns :: !Int
    , piCacheHits :: !Int
    }

data NonTTYState = NonTTYState
    { ntPhase :: !Text
    , ntStmts :: !Int
    , ntBytes :: !Int
    }

-- | Category of a post-reduction diagnostic note emitted on @stderr@.
data FinishNoteKind
    = NoteBarrier
    | NoteHint
    | NoteWarning
    deriving (Eq, Show)

-- | Concise actionable diagnostic line appended to the terminal summary.
data FinishNote = FinishNote
    { noteKind :: !FinishNoteKind
    , noteText :: !Text
    }
    deriving (Eq, Show)

-- | Parameters required to render the final reduction summary.
data FinishSummary = FinishSummary
    { finishStats :: !Stats
    , finishChanged :: !Bool
    , finishAnonymizeRequested :: !Bool
    , finishMinimalPath :: !(Maybe FilePath)
    , finishStatsPath :: !FilePath
    , finishNotes :: ![FinishNote]
    }

-- | Callbacks consuming reduction progress updates and final run summaries.
data UI = UI
    { uiOnProgress :: !(EvaluationProgress -> IO ())
    , uiFinish :: !(FinishSummary -> IO ())
    }

-- | Format byte counts into human-readable units (e.g. "271 B", "1.3 KB", "4.2 MB").
formatSize :: Int -> String
formatSize bytes
    | bytes < 1024 = show bytes ++ " B"
    | bytes < 1024 * 1024 =
        let kb = fromIntegral bytes / 1024.0 :: Double
         in showFFloat (Just 1) kb " KB"
    | otherwise =
        let mb = fromIntegral bytes / (1024.0 * 1024.0) :: Double
         in showFFloat (Just 1) mb " MB"

-- | Format percentage with one decimal place.
formatRatio :: Double -> String
formatRatio r = showFFloat (Just 1) r "%"

-- | Format an integer with thousands commas (e.g. 1420 -> "1,420").
formatInt :: Int -> String
formatInt n
    | n < 0 = '-' : formatInt (negate n)
    | n < 1000 = show n
    | otherwise =
        let (rest, last3) = n `quotRem` 1000
            last3Str = case show last3 of
                [d] -> "00" ++ [d]
                [d1, d2] -> '0' : [d1, d2]
                s -> s
         in formatInt rest ++ "," ++ last3Str

-- | Right-aligned, fixed-width bold action verb in Cargo / uv CLI style.
renderAction :: Bool -> Color -> String -> String
renderAction useColor color verb =
    let padded = replicate (max 0 (10 - length verb)) ' ' ++ verb
     in if useColor
            then
                setSGRCode [SetConsoleIntensity BoldIntensity, SetColor Foreground Vivid color]
                    ++ padded
                    ++ setSGRCode [Reset]
                    ++ " "
            else padded ++ " "

-- | Human-readable action verbs for known stage identifiers.
stageVerbTable :: [(Text, String)]
stageVerbTable =
    [ ("slicing", "Slicing")
    , ("closure-search", "Closure")
    , ("graph-free-search", "Ddmin")
    , ("unrestricted-fallback", "Fallback")
    , ("statement-audit", "Audit")
    , ("intra-statement-rewrites", "Rewriting")
    , ("anonymize", "Anonymize")
    ]

-- | Map internal stage identifiers to human-readable action verbs.
stageVerb :: Text -> String
stageVerb stage = fromMaybe fallback (lookup stage stageVerbTable)
    where
        fallback = case T.unpack stage of
            [] -> "Working"
            (c : cs) -> toUpper c : cs

-- | Initialize the UI, selecting a quiet, TTY, or non-TTY renderer.
newUI :: UIConfig -> IO UI
newUI config
    | uiQuiet config || uiVerbose config = pure quietUI
    | otherwise = do
        tty <- hSupportsANSI stderr
        if tty then newTTYUI config else newNonTTYUI config

-- | Renderer that stays silent unless it is the only UI.
quietUI :: UI
quietUI =
    UI
        { uiOnProgress = const (pure ())
        , uiFinish = const (pure ())
        }

targetDescription :: UIConfig -> String
targetDescription UIConfig {uiTargetFile}
    | uiTargetFile == "-" = "<stdin>"
    | otherwise = uiTargetFile

formatStatements :: Int -> String
formatStatements n = formatInt n ++ if n == 1 then " stmt" else " stmts"

printReductionHeader :: Bool -> UIConfig -> IO ()
printReductionHeader useColor config@UIConfig {..} = do
    hPutStrLn
        stderr
        ( renderAction useColor Cyan "Reducing"
            ++ targetDescription config
            ++ " ("
            ++ formatStatements uiInitialStmts
            ++ " · "
            ++ formatSize uiInitialBytes
            ++ " · "
            ++ T.unpack uiDialect
            ++ ")"
        )
    hFlush stderr

initialProgressInfo :: UIConfig -> ProgressInfo
initialProgressInfo UIConfig {..} =
    ProgressInfo
        { piPhase = "slicing"
        , piCurrentStmts = uiInitialStmts
        , piInitialStmts = uiInitialStmts
        , piCurrentBytes = uiInitialBytes
        , piTotalRuns = 0
        , piCacheHits = 0
        }

ttyProgressStyle :: Bool -> Style ProgressInfo
ttyProgressStyle useColor =
    defStyle
        { styleWidth = TerminalWidth 80
        , styleOnComplete = Clear
        , styleOpen = ""
        , styleClose = ""
        , styleDone = '━'
        , styleCurrent = '╺'
        , styleTodo = '─'
        , stylePrefix = Label $ \p _ ->
            let verb = stageVerb (piPhase (progressCustom p))
             in TL.pack (renderAction useColor Cyan verb)
        , stylePostfix = Label $ \p timing ->
            let inf = progressCustom p
                stmts = piCurrentStmts inf
                initS = piInitialStmts inf
                bytes = piCurrentBytes inf
                runs = piTotalRuns inf
                hits = piCacheHits inf
                elapsed = realToFrac (diffUTCTime (timingLastUpdate timing) (timingStart timing)) :: Double
                hitPct =
                    if runs > 0
                        then (fromIntegral hits / fromIntegral runs :: Double) * 100.0
                        else 0.0
                elapsedStr = showFFloat (Just 1) elapsed "s"
                hitStr = showFFloat (Just 0) hitPct "% hit"
                metaColor = if useColor then setSGRCode [SetColor Foreground Dull White] else ""
                resetCode = if useColor then setSGRCode [Reset] else ""
             in TL.pack
                    ( "  "
                        ++ formatInt stmts
                        ++ "/"
                        ++ formatStatements initS
                        ++ " ("
                        ++ formatSize bytes
                        ++ ")"
                        ++ metaColor
                        ++ " · "
                        ++ formatInt runs
                        ++ " candidates · "
                        ++ hitStr
                        ++ " · "
                        ++ elapsedStr
                        ++ resetCode
                    )
        , styleEscapePrefix = const TL.empty
        , styleEscapeOpen = const TL.empty
        , styleEscapeClose = const TL.empty
        , styleEscapePostfix = const TL.empty
        , styleEscapeDone =
            if useColor
                then const (TL.pack (setSGRCode [SetColor Foreground Vivid Green]))
                else const TL.empty
        , styleEscapeCurrent =
            if useColor
                then const (TL.pack (setSGRCode [SetColor Foreground Vivid Yellow]))
                else const TL.empty
        , styleEscapeTodo =
            if useColor
                then const (TL.pack (setSGRCode [SetColor Foreground Dull Black]))
                else const TL.empty
        }

-- | TTY renderer with the library progress bar on stderr.
newTTYUI :: UIConfig -> IO UI
newTTYUI config@UIConfig {..} = do
    printReductionHeader useColor config
    let pbTodo = max 1 (uiInitialStmts + 1)
        pbStyle = ttyProgressStyle useColor
    pb <- hNewProgressBar stderr pbStyle 10.0 (Progress 0 pbTodo (initialProgressInfo config))
    let finish summary = do
            updateProgress pb (\p -> p {progressDone = progressTodo p})
            printSummary useColor summary
    pure UI {uiOnProgress = updateProgress pb . applyTTYProgress uiInitialStmts, uiFinish = finish}
    where
        useColor = uiUseColor

applyTTYProgress :: Int -> EvaluationProgress -> Progress ProgressInfo -> Progress ProgressInfo
applyTTYProgress _ (ProgressStage newStage) p =
    p {progressCustom = (progressCustom p) {piPhase = newStage}}
applyTTYProgress _ (ProgressCandidateTested callIndex cacheHit _accepted) p =
    p {progressCustom = inf {piTotalRuns = callIndex, piCacheHits = hits'}}
    where
        inf = progressCustom p
        hits' = if cacheHit then piCacheHits inf + 1 else piCacheHits inf
applyTTYProgress initialStmts (ProgressCandidateAccepted newBytes mNewStmts) p =
    p
        { progressDone = max (progressDone p) (initialStmts - newStmts)
        , progressCustom =
            inf
                { piCurrentStmts = min oldStmts newStmts
                , piCurrentBytes = min (piCurrentBytes inf) newBytes
                }
        }
    where
        inf = progressCustom p
        oldStmts = piCurrentStmts inf
        newStmts = fromMaybe oldStmts mNewStmts

-- | Non-TTY renderer that prints one line per accepted shrink.
newNonTTYUI :: UIConfig -> IO UI
newNonTTYUI config@UIConfig {..} = do
    printReductionHeader False config

    stateRef <-
        newIORef
            NonTTYState
                { ntPhase = "slicing"
                , ntStmts = uiInitialStmts
                , ntBytes = uiInitialBytes
                }

    let handleProgress = \case
            ProgressStage newStage ->
                modifyIORef' stateRef (\s -> s {ntPhase = newStage})
            ProgressCandidateTested {} ->
                pure ()
            ProgressCandidateAccepted newBytes mNewStmts -> do
                oldBytes <- ntBytes <$> readIORef stateRef
                when (newBytes < oldBytes) do
                    oldStmts <- ntStmts <$> readIORef stateRef
                    let newStmts = fromMaybe oldStmts mNewStmts
                    modifyIORef' stateRef (\s -> s {ntStmts = newStmts, ntBytes = newBytes})
                    phase <- ntPhase <$> readIORef stateRef
                    hPutStrLn
                        stderr
                        ( renderAction False Cyan (stageVerb phase)
                            ++ formatInt newStmts
                            ++ "/"
                            ++ formatStatements uiInitialStmts
                            ++ " ("
                            ++ formatSize newBytes
                            ++ ")"
                        )
                    hFlush stderr

        finish = printSummary False

    pure UI {uiOnProgress = handleProgress, uiFinish = finish}

-- | Show actual deltas, even when both sizes round to the same KB or MB.
resultSize :: Stats -> String
resultSize stats =
    statements ++ " · " ++ bytes
    where
        before = formatSize stats.initial_bytes
        after = formatSize stats.reduced_bytes
        saved = stats.initial_bytes - stats.reduced_bytes
        pct = formatRatio stats.reduction_ratio
        statements
            | stats.initial_statements /= stats.reduced_statements =
                formatInt stats.initial_statements ++ " → " ++ formatStatements stats.reduced_statements
            | otherwise = formatStatements stats.reduced_statements
        bytes
            | saved == 0 = after
            | saved < 0 =
                let grown = formatInt (negate saved) ++ " B"
                 in if before == after
                        then after ++ " (+" ++ grown ++ ")"
                        else before ++ " → " ++ after ++ " (+" ++ grown ++ ")"
            | before == after || pct == "0.0%" = after ++ " (-" ++ formatInt saved ++ " B)"
            | otherwise = before ++ " → " ++ after ++ " (-" ++ pct ++ ")"

-- | Budget status alone does not say whether the saved candidate passed validation.
validationLabel :: EvaluationMetrics -> String
validationLabel metrics
    | metrics.validationPassed = "validation passed"
    | metrics.validationObservations == 0 = "validation not run"
    | Map.member Rejected metrics.validationOutcomes = "validation rejected"
    | otherwise = "validation incomplete"

printSummary :: Bool -> FinishSummary -> IO ()
printSummary useColor FinishSummary {..} = do
    let stats = finishStats
        metrics = stats.evaluation_metrics
        destination "-" = "stdout"
        destination path = path
        output = maybe "" ((" → " ++) . destination) finishMinimalPath
        statsInfo = if null finishStatsPath then "" else " (stats: " ++ destination finishStatsPath ++ ")"
        line color label text = hPutStrLn stderr (renderAction useColor color label ++ text)
        attempts =
            formatInt stats.oracle_attempts
                ++ if stats.oracle_attempts == 1 then " oracle attempt" else " oracle attempts"
        elapsed = if stats.elapsed_seconds < 0.1 then "<0.1s" else showFFloat (Just 1) stats.elapsed_seconds "s"
        cache
            | metrics.cacheUsed && stats.cache_hits + stats.cache_misses > 0 =
                " · " ++ formatRatio (100 * stats.cache_hit_ratio) ++ " cache hit"
            | otherwise = ""
        anonymizeNote
            | not finishAnonymizeRequested = ""
            | metrics.anonymizeCompleted = " · anonymization complete"
            | otherwise = " · anonymization incomplete"
        stopped reason = do
            line Yellow "Stopped" (reason ++ " · " ++ validationLabel metrics ++ anonymizeNote)
            line
                Yellow
                (maybe "Candidate" (const "Checkpoint") finishMinimalPath)
                (resultSize stats ++ output ++ statsInfo)
        failed reason = line Red "Failed" (reason ++ output ++ statsInfo)
        failedValidation
            | Map.member Rejected metrics.validationOutcomes =
                failed "final validation: oracle rejected the candidate"
            | Map.member TimedOut metrics.validationOutcomes = failed "final validation: check timed out"
            | Map.member InfrastructureError metrics.validationOutcomes =
                failed "final validation: oracle or reset command failed"
            | otherwise = failed "final validation"
    case stats.status of
        EvaluationCompleted
            | metrics.validationPassed -> do
                let label
                        | stats.reduced_bytes < stats.initial_bytes = "Reduced"
                        | finishChanged = "Replaced"
                        | otherwise = "Unchanged"
                line Green label (resultSize stats)
                line
                    Green
                    "Finished"
                    ( "in "
                        ++ elapsed
                        ++ " ("
                        ++ attempts
                        ++ cache
                        ++ ")"
                        ++ output
                        ++ statsInfo
                    )
            | otherwise -> failedValidation
        EvaluationTimeout -> stopped "time budget exhausted"
        EvaluationExecutionBudget -> stopped "oracle budget exhausted"
        EvaluationError -> failed "runtime error"
        EvaluationValidationFailed -> failedValidation
        EvaluationValidationIncomplete -> failed "validation incomplete"
    forM_ finishNotes \FinishNote {..} -> case noteKind of
        NoteBarrier -> line Yellow "Barrier" (T.unpack noteText)
        NoteHint -> line Cyan "Hint" (T.unpack noteText)
        NoteWarning -> line Yellow "Warning" (T.unpack noteText)
    hFlush stderr
