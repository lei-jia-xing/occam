{-# LANGUAGE CPP #-}

module Main (main) where

import Brick (customMain)
import Brick.BChan (BChan, newBChan)
import Control.Concurrent (forkIO, killThread)
import Control.Exception (bracket)
import Control.Monad (void)
import Graphics.Vty qualified as V
import Graphics.Vty.CrossPlatform (mkVty)
import Options.Applicative
import System.Environment (getArgs, withArgs)
import System.Exit (die, exitWith)
import System.IO (hIsTerminalDevice, stdin, stdout)
import TraceInput (replayTrace, runTrace)
import View (app)
import ViewState (Update, ViewState, initialState)

#ifndef mingw32_HOST_OS
import Graphics.Vty.Platform.Unix (mkVtyWithSettings)
import Graphics.Vty.Platform.Unix.Settings (UnixSettings (..), currentTerminalName)
import System.Posix.IO (OpenMode (ReadWrite), closeFd, defaultFileFlags, openFd)
#endif

data Command = Replay FilePath | Run (Maybe FilePath)

commands :: ParserInfo Command
commands =
    info
        ( helper
            <*> hsubparser
                ( command "replay" (info replay (progDesc "Replay a saved Occam JSONL trace"))
                    <> command "run" (info liveCommand (progDesc "Follow Occam live with arguments after --"))
                )
        )
        (fullDesc <> progDesc "Inspect Occam reduction decisions in a terminal")
    where
        replay = Replay <$> strArgument (metavar "TRACE.jsonl")
        liveCommand =
            Run <$> optional (strOption (long "save-trace" <> metavar "FILE" <> help "Keep the trace at FILE"))

main :: IO ()
main = do
    argv <- getArgs
    let (options, forwarded) = case argv of
            "run" : _ -> break (== "--") argv
            _ -> (argv, [])
    cli <- withArgs options (execParser commands)
    channel <- newBChan 32
    case cli of
        Replay path ->
            bracket (forkIO (replayTrace path channel)) killThread (const (void (openView False channel)))
        Run file -> case forwarded of
            "--" : args@(_ : _) -> do
                (_, code) <- runTrace file args channel (openView True channel)
                exitWith code
            _ -> die "usage: occam-tui run [--save-trace FILE] -- <occam-args...>"

openView :: Bool -> BChan Update -> IO ViewState
openView isLive channel = do
    inputTerminal <- hIsTerminalDevice stdin
    outputTerminal <- hIsTerminalDevice stdout
    let launch builder = do
            terminal <- builder
            customMain terminal builder (Just channel) app (initialState isLive)
    if inputTerminal && outputTerminal
        then launch (mkVty V.defaultConfig)
        else withControllingTerminal launch

withControllingTerminal :: (IO V.Vty -> IO a) -> IO a
#ifdef mingw32_HOST_OS
withControllingTerminal _ = die "occam-tui requires a terminal on stdin and stdout"
#else
withControllingTerminal launch =
    bracket (openFd "/dev/tty" ReadWrite defaultFileFlags) closeFd $ \fd -> do
        term <- maybe (die "occam-tui requires TERM") pure =<< currentTerminalName
        let settings = UnixSettings 1 100 fd fd term
        launch (mkVtyWithSettings V.defaultConfig settings)
#endif
