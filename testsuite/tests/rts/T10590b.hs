-- It is a program error to close an fd while a thread waits on it, but the
-- RTS must not crash. #10590 was such a crash in the select I/O manager, when
-- another waiting thread became ready in the same I/O manager poll. So we
-- also close the write end of a second pipe, which wakes a thread that waits
-- to read it, as in T10590a.
--
-- What the thread that waits on the closed fd gets depends on the I/O
-- manager, so we do not check it.

import Control.Concurrent
import GHC.Conc (threadStatus, ThreadStatus(..))
import System.IO.Error
import System.Posix.IO
import System.Posix.Types

main :: IO ()
main = do
  (r1, w1) <- createPipe
  (r2, _w2) <- createPipe
  v1 <- waitRead r1
  _ <- waitRead r2
  closeFd w1
  closeFd r2
  takeMVar v1 >>= putStrLn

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
