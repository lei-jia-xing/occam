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
    TraceRecord (..),
    TraceRun (..),
    TraceRunResult (..),
    TraceSnapshot (..),
    encodeTraceLine,
 )
import System.Environment (getArgs, getExecutablePath)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import TraceInput (streamLines)
import ViewState (Update (..))

main :: IO ()
main =
    getArgs >>= \case
        [] -> mapM_ checkExitDrain [0, 23]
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

collectRecords :: BChan Update -> IO [TraceRecord]
collectRecords channel =
    readBChan channel >>= \case
        TraceBatch records -> (records ++) <$> collectRecords channel
        InputEnded _ _ -> pure []
