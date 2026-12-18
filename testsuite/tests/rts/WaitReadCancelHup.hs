-- After a threadWaitRead is cancelled, the epoll I/O manager can still get a
-- HUP event for the fd, when the write end of the pipe is closed. It must
-- accept a HUP for an fd with no waiters. With four pipes, one epoll_wait
-- gives more events than the I/O manager has waits. We compile with -debug
-- for the assertions in the RTS.

import Control.Concurrent
import Control.Monad
import System.Posix.IO
import System.Timeout

main :: IO ()
main = do
  pipes <- replicateM 4 createPipe
  forM_ pipes $ \(r, _) -> timeout 10000 (threadWaitRead r)
  mapM_ (closeFd . snd) pipes
  threadDelay 100000
  putStrLn "done"
