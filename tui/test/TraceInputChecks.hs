module Main (main) where

import Brick.BChan (BChan, newBChan, readBChan, writeBChan)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Text qualified as T
import Occam.Core (Span (..), StatementId (..))
import Occam.Trace (
    TraceBytes (..),
    TraceEvent (..),
    TraceExactDomain (..),
    TraceRecord (..),
    TraceRun (..),
    TraceRunResult (..),
    TraceSnapshot (..),
    encodeTraceLine,
 )
import SqlDiffChecks (checkSqlDiff)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import TraceInput (streamLines)
import ViewState

main :: IO ()
main =
    getArgs >>= \case
        [] -> do
            mapM_ checkExitDrain [0, 23]
            checkTimelineChanges
            checkSqlDiff
        ["append", tracePath, suffix] -> BL.readFile suffix >>= BL.appendFile tracePath
        _ -> die "Unexpected trace-input-test arguments"

checkExitDrain :: Int64 -> IO ()
checkExitDrain prefixLength = withSystemTempDirectory "occam-tui-drain" $ \work -> do
    let tracePath = work </> "trace.jsonl"
        suffixPath = work </> "suffix.jsonl"
        sql = BS.replicate 40000 32 <> "SELECT 1;"
        bytes = BS.length sql
        started = TraceRecord 0 (TraceRunStarted (TraceRun "sqlite" "full" "default" 1 bytes 1))
        finished =
            [ TraceRecord
                1
                ( TraceAnalysisSnapshot
                    (TraceSnapshot 1 (TraceBytes sql) [(StatementId 1, Span 40000 bytes)] [] [] Nothing False)
                )
            , TraceRecord 2 (TraceIncumbentChanged 1)
            , TraceRecord 3 (TraceRunFinished (TraceRunResult "completed" "none" True bytes 1 2 0 0 0))
            ]
        (prefix, suffix) = BL.splitAt prefixLength (foldMap encodeTraceLine finished)
    BL.writeFile tracePath (encodeTraceLine started <> prefix)
    BL.writeFile suffixPath suffix
    testBinary <- getExecutablePath
    observedExit <- newIORef False
    channel <- newBChan 8
    let writerStopped = do
            seen <- atomicModifyIORef' observedExit (True,)
            when seen $ die "Writer status was polled after exit"
            -- The reader has just reached EOF. Let the child append its last records before reporting exit.
            callProcess testBinary ["append", tracePath, suffixPath]
            pure False
    problem <- withBinaryFile tracePath ReadMode (streamLines channel (Just writerStopped))
    for_ problem (die . T.unpack)
    writeBChan channel (InputEnded Nothing Nothing)
    received <- collectRecords channel
    unless (received == started : finished) $
        die ("Lost final trace records after writer exit, with prefix length " ++ show prefixLength)

checkTimelineChanges :: IO ()
checkTimelineChanges = do
    let snapshot ident sql = TraceAnalysisSnapshot (TraceSnapshot ident (TraceBytes sql) [] [] [] Nothing False)
        start =
            [ TraceRecord 0 (TraceRunStarted (TraceRun "sqlite" "full" "default" 1 18 2))
            , TraceRecord 1 (snapshot 0 "SELECT 1;SELECT 2;")
            , TraceRecord 2 (TraceIncumbentChanged 0)
            , TraceRecord 3 (TraceStageStarted "slicing")
            ]
        finish =
            [ TraceRecord 4 (snapshot 1 "SELECT 2;")
            , TraceRecord 5 (TraceIncumbentChanged 1)
            , TraceRecord 6 (TraceStageFinished "slicing" 3 18 9)
            , TraceRecord 7 (TraceStageStarted "statement-audit")
            , TraceRecord 8 (TraceStageFinished "statement-audit" 1 9 9)
            , TraceRecord 9 (TraceExactBound ExactStatementDeletions 9 9)
            , TraceRecord 10 (TraceRunFinished (TraceRunResult "completed" "none" True 9 1 2 0 0 0))
            ]
        liveStart = appendUpdate (TraceBatch start) (initialState True)
        liveSetup = appendUpdate (TraceBatch (take 1 start)) (initialState True)
        liveFinish = appendUpdate (TraceBatch finish) liveStart
        replay = appendUpdate (TraceBatch (start ++ finish)) (initialState False)
    unless (null (historyRows 24 liveSetup) && null (historyRows 24 (pausePlayback liveSetup))) $
        die "Changes should skip the setup record before the first incumbent"
    unless (cursor liveStart == 2) $
        die "Live Changes should hold the latest milestone across hidden records"
    unless (cursor liveFinish == 10) $ die "Live Changes should follow through the final status"
    unless (map fst (historyRows 24 replay) == [2, 5, 9, 10]) $
        die "Changes should show SQL updates, exact bounds, and final status"
    unless (cursor (moveFrame 1 replay) == 5) $ die "Changes should step over hidden records"
    unless (cursor (moveToEdge (-1) replay) == 2 && cursor (moveToEdge 1 replay) == 10) $
        die "Changes should navigate from the initial SQL to the final status"
    unless (cursor (searchFrames 1 replay {query = "9 B"}) == 5) $
        die "Search should find the displayed change label"
    unless (cursor (moveFrame 1 (applyFilter All replay)) == 3) $
        die "All events should restore raw trace navigation"
    unless (cursor (moveStage 1 replay) == 3) $
        die "Stage navigation should remain available from Changes"
    let held = appendUpdate (TraceBatch finish) (moveToEdge 1 liveStart)
    unless (cursor held == 2 && not (following held)) $
        die "Timeline G should hold the visible event during live updates"

collectRecords :: BChan Update -> IO [TraceRecord]
collectRecords channel =
    readBChan channel >>= \case
        TraceBatch records -> (records ++) <$> collectRecords channel
        InputEnded _ _ -> pure []
