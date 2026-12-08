-- | Stream trace records from a replay file or a child Occam process.
module TraceInput (replayTrace, runTrace, streamLines) where

import Brick.BChan (BChan, writeBChan)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (IOException, bracket, catch, finally)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime)
import Occam.Trace (TraceRecord, decodeTraceLine)
import System.Directory (doesFileExist, getFileSize, getModificationTime, makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (
    Handle,
    IOMode (..),
    SeekMode (AbsoluteSeek),
    hIsTerminalDevice,
    hSeek,
    stdin,
    stdout,
    withBinaryFile,
 )
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (..),
    ProcessHandle,
    StdStream (..),
    getProcessExitCode,
    interruptProcessGroupOf,
    proc,
    terminateProcess,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)
import ViewState (Update (..))

replayTrace :: FilePath -> BChan Update -> IO ()
replayTrace tracePath channel = reportReadErrors channel do
    failure <- withBinaryFile tracePath ReadMode (streamLines channel Nothing)
    writeBChan channel (InputEnded Nothing failure)

runTrace :: Maybe FilePath -> [String] -> BChan Update -> IO a -> IO (a, ExitCode)
runTrace save args channel openView =
    withSystemTempDirectory "occam-tui" $ \work -> do
        tracePath <- makeAbsolute (fromMaybe (work </> "run.jsonl") save)
        baseline <- fileVersion tracePath
        executable <- fromMaybe "occam" <$> lookupEnv "OCCAM_BIN"
        interactive <- hIsTerminalDevice stdin
        let outputPath = work </> "stdout"
            errorPath = work </> "stderr"
        outcome <- withBinaryFile outputPath WriteMode $ \output ->
            withBinaryFile errorPath WriteMode $ \errors ->
                withCreateProcess (child executable tracePath interactive output errors) $ \_ _ _ process -> do
                    result <- openViewWithReader process tracePath errorPath baseline `finally` interruptRunning process
                    code <- waitForProcess process
                    pure (result, code)
        -- The terminal has been restored, so the reducer's stdout can be piped by callers.
        withBinaryFile outputPath ReadMode copyOutput
        pure outcome
    where
        child executable tracePath interactive output errors =
            (proc executable (["--trace-out", tracePath] ++ args))
                { std_in = if interactive then NoStream else Inherit
                , std_out = UseHandle output
                , std_err = UseHandle errors
                , create_group = True
                }

        openViewWithReader process tracePath errorPath baseline =
            withReader (reportReadErrors channel (watchProcess process tracePath errorPath baseline)) openView

        watchProcess process tracePath errorPath baseline = do
            ready <- waitForTrace process tracePath baseline
            failure <-
                if ready
                    then withBinaryFile tracePath ReadMode (streamLines channel (Just (running process)))
                    else pure Nothing
            code <- waitForProcess process
            message <- case failure of
                Just err -> pure (Just err)
                Nothing | code /= ExitSuccess -> do
                    tailOutput <- readErrorTail errorPath
                    pure
                        (Just ("occam exited " <> T.pack (show code) <> if T.null tailOutput then "" else "\n" <> tailOutput))
                Nothing -> pure Nothing
            writeBChan channel (InputEnded (Just code) message)

        copyOutput input = do
            bytes <- BS.hGetSome input 32768
            unless (BS.null bytes) (BS.hPut stdout bytes >> copyOutput input)

withReader :: IO () -> IO a -> IO a
withReader producer consumer = bracket (forkIO producer) killThread (const consumer)

reportReadErrors :: BChan Update -> IO () -> IO ()
reportReadErrors channel action =
    action `catch` \(err :: IOException) ->
        writeBChan channel (InputEnded Nothing (Just (T.pack (show err))))

interruptRunning :: ProcessHandle -> IO ()
interruptRunning process = do
    active <- running process
    when active $ do
        interruptProcessGroupOf process
        retired <- timeout 2000000 (waitForProcess process)
        case retired of
            Just _ -> pure ()
            Nothing -> terminateProcess process

running :: ProcessHandle -> IO Bool
running process = (== Nothing) <$> getProcessExitCode process

fileVersion :: FilePath -> IO (Maybe (UTCTime, Integer))
fileVersion path =
    ( do
        exists <- doesFileExist path
        if exists then Just <$> ((,) <$> getModificationTime path <*> getFileSize path) else pure Nothing
    )
        `catch` \(err :: IOException) -> if isDoesNotExistError err then pure Nothing else ioError err

waitForTrace :: ProcessHandle -> FilePath -> Maybe (UTCTime, Integer) -> IO Bool
waitForTrace process path previous = do
    current <- fileVersion path
    case current of
        Just _ | current /= previous -> pure True
        _ -> do
            active <- running process
            if active
                then threadDelay 25000 >> waitForTrace process path previous
                else do
                    final <- fileVersion path
                    pure (maybe False (const (final /= previous)) final)

readErrorTail :: FilePath -> IO T.Text
readErrorTail path = withBinaryFile path ReadMode $ \handle -> do
    size <- getFileSize path
    hSeek handle AbsoluteSeek (max 0 (size - 2048))
    T.strip . decodeUtf8With lenientDecode <$> BS.hGet handle 2048

{- | Buffer incomplete lines across reads. Poll a live writer at EOF, then
drain any remaining bytes after observing its exit.
-}
streamLines :: BChan Update -> Maybe (IO Bool) -> Handle -> IO (Maybe T.Text)
streamLines channel writerStatus handle = next writerStatus 1 []
    where
        next checkWriter !line fragments = do
            chunk <- BS.hGetSome handle 32768
            if BS.null chunk
                then case checkWriter of
                    Nothing -> finish line fragments
                    Just stillWriting -> do
                        active <- stillWriting
                        if active
                            then threadDelay 25000 >> next checkWriter line fragments
                            -- The writer may have appended bytes between this EOF and the exit check.
                            else next Nothing line fragments
                else parseChunk checkWriter line fragments [] chunk

        finish _ [] = pure Nothing
        finish line fragments =
            case decodeTraceLine (BS.concat (reverse fragments)) of
                Left err -> pure (Just (lineError line err))
                Right entry -> publish [entry] >> pure Nothing

        parseChunk checkWriter !line fragments events chunk =
            let (before, after) = BS.break (== 10) chunk
             in if BS.null after
                    then do
                        publish events
                        next checkWriter line (if BS.null before then fragments else before : fragments)
                    else case decodeTraceLine (BS.concat (reverse (before : fragments))) of
                        Left err -> publish events >> pure (Just (lineError line err))
                        Right entry -> parseChunk checkWriter (line + 1) [] (entry : events) (BS.drop 1 after)

        publish :: [TraceRecord] -> IO ()
        publish [] = pure ()
        publish events = writeBChan channel (TraceBatch (reverse events))

        lineError :: Int -> String -> T.Text
        lineError line err = "Trace line " <> T.pack (show line) <> " · " <> T.pack err
