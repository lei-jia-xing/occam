-- | Coordinate asynchronous cancellation with a cooperative native interrupt.
module Occam.Oracle.Interrupt (runInterruptibly) where

import Control.Concurrent (
    forkIO,
    forkIOWithUnmask,
    killThread,
    newEmptyMVar,
    putMVar,
    takeMVar,
    threadDelay,
    tryReadMVar,
 )
import Control.Exception (SomeException, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (when)
import Data.Maybe (isNothing)

-- | Never let a caller release the connection while the worker still uses it.
runInterruptibly :: IO () -> IO a -> IO a
runInterruptibly interrupt work = mask_ $ do
    done <- newEmptyMVar
    worker <- forkIOWithUnmask $ \unmask ->
        try @SomeException (unmask work) >>= putMVar done
    -- killThread can block inside a foreign call. Conversely a native
    -- interrupt can miss a call that hasn't started yet. Keep interrupting
    -- until the worker has also unwound its statement finalizers.
    let drain = do
            interrupt
            pending <- isNothing <$> tryReadMVar done
            when pending (threadDelay 1000 >> drain)
        cancel = uninterruptibleMask_ $ do
            _ <- forkIO (killThread worker)
            drain
    result <- takeMVar done `onException` cancel
    either throwIO pure result
