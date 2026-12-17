-- A thread that waits to read a pipe must wake up when the write end of the
-- pipe is closed.

import Control.Concurrent
import GHC.Conc (threadStatus, ThreadStatus(..))
import System.IO.Error
import System.Posix.IO
import System.Posix.Types

main :: IO ()
main = do
  (r, w) <- createPipe
  v <- waitRead r
  closeFd w
  takeMVar v >>= putStrLn

waitRead :: Fd -> IO (MVar String)
waitRead fd = do
  v <- newEmptyMVar
  t <- forkIO $ tryIOError (threadWaitRead fd) >>=
         putMVar v . either (show . ioeGetErrorType) (const "woken")
  waitUntilBlocked t
  return v

waitUntilBlocked :: ThreadId -> IO ()
waitUntilBlocked t = do
  s <- threadStatus t
  case s of
    ThreadRunning -> yield >> waitUntilBlocked t
    _             -> return ()
