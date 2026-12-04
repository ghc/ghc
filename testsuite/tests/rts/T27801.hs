{-# LANGUAGE ScopedTypeVariables #-}
-- 'closeFdWith' must wake a thread that is parked in 'threadWaitRead', by
-- throwing an 'IOError' to it.
--
-- That is the one thing the documentation of 'threadWaitRead' promises, and
-- nothing checked it.  T10590 next door closes the descriptor behind the IO
-- manager's back instead, and deliberately requires nothing of the outcome
-- beyond not crashing, because what happens then is unspecified -- see #10590
-- and #27801.  This test covers the other side: the supported way to close,
-- where the outcome is not a matter of opinion.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad (void)
import Foreign.C
import Foreign.Marshal.Array
import Foreign.Storable
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import GHC.Conc.IO (closeFdWith)
import System.IO
import qualified System.Posix.Internals as SPI
import qualified System.Posix.Types as SPT

pipe :: IO (CInt, CInt)
pipe = allocaArray 2 $ \fds -> do
    throwErrnoIfMinus1_ "pipe" $ SPI.c_pipe fds
    rd <- peekElemOff fds 0
    wr <- peekElemOff fds 1
    return (rd, wr)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    (r, w) <- pipe
    outcome <- newEmptyMVar

    -- Park a reader on r.  Nothing will ever be written to the pipe, so only
    -- the close below can end this wait.
    t <- forkIO $ do
           res <- try (threadWaitRead (SPT.Fd r))
           void (tryPutMVar outcome (verdict res))
    waitUntilParked t

    -- The close runs in its own thread, and a watchdog stands behind it, so
    -- that a wait -- or a close -- that never finishes is reported rather
    -- than left to time the test out.
    _ <- forkIO $ closeFdWith (\(SPT.Fd fd) -> void (SPI.c_close fd)) (SPT.Fd r)
    _ <- forkIO $ threadDelay 5000000 >> void (tryPutMVar outcome "still blocked")

    takeMVar outcome >>= putStrLn
    void (SPI.c_close w)

verdict :: Either IOException () -> String
verdict (Left _)   = "woken with an exception"
verdict (Right ()) = "returned without an exception"

-- Wait until the reader is really parked in 'threadWait', so that the close
-- happens while a registration is on record rather than racing it.
waitUntilParked :: ThreadId -> IO ()
waitUntilParked t = go (2000 :: Int)
  where
    go 0 = return ()
    go n = do
      st <- threadStatus t
      case st of
        ThreadBlocked BlockedOnMVar -> return ()
        ThreadFinished              -> return ()
        _                           -> threadDelay 100 >> go (n - 1)
