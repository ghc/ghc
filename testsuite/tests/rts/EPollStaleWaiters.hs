-- It is a program error to close an fd while a thread waits on it. The epoll
-- I/O manager does not notice the close. It finds out from epoll_ctl, when a
-- thread waits on the fd number again or when a waiting thread is cancelled.
-- The threads that still wait on the closed file must then get a
-- ResourceVanished exception. A thread that waits on a new file with the same
-- fd number must wake normally.

import Control.Concurrent
import GHC.Conc (threadStatus, ThreadStatus(..))
import System.IO.Error
import System.Posix.IO
import System.Posix.Types

main :: IO ()
main = do
  (r1, _w1) <- createPipe
  (_, v1) <- waitRead r1
  (r, w) <- createPipe
  _ <- dupTo r r1  -- closes r1 and makes it refer to the new pipe
  (_, v2) <- waitRead r1
  _ <- fdWrite w "x"
  takeMVar v1 >>= putStrLn
  takeMVar v2 >>= putStrLn

  (r2, _w2) <- createPipe
  (_, v3) <- waitRead r2
  (t4, _) <- waitRead r2
  closeFd r2
  killThread t4
  takeMVar v3 >>= putStrLn

waitRead :: Fd -> IO (ThreadId, MVar String)
waitRead fd = do
  v <- newEmptyMVar
  t <- forkIO $ tryIOError (threadWaitRead fd) >>=
         putMVar v . either (show . ioeGetErrorType) (const "woken")
  waitUntilBlocked t
  return (t, v)

waitUntilBlocked :: ThreadId -> IO ()
waitUntilBlocked t = do
  s <- threadStatus t
  case s of
    ThreadRunning -> yield >> waitUntilBlocked t
    _             -> return ()
