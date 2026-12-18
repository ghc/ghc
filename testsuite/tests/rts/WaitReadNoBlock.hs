-- A threadWaitRead that does not block must not leave the thread marked as
-- blocked on I/O, or a later exception to the thread crashes the RTS.
--
-- With these two fds, only the epoll I/O manager ends the wait without
-- blocking. select, selectbis and poll block first, and mio waits outside
-- the RTS. For them the test checks only that the wait and the exception
-- work.

import Control.Concurrent
import Control.Monad
import System.IO
import System.IO.Error
import System.Posix.IO
import System.Posix.Types
import System.Timeout

main :: IO ()
main = do
  -- epoll cannot watch a regular file (EPERM), so the wait succeeds at once.
  -- A pipe with data does not do: epoll watches it and the thread blocks.
  writeFile "WaitReadNoBlock.tmp" "x"
  fd <- openFile "WaitReadNoBlock.tmp" ReadMode >>= handleToFd
  waitThenInterrupt fd

  -- epoll_ctl fails with EBADF for a closed fd, so the wait fails at once.
  (r, _w) <- createPipe
  closeFd r
  waitThenInterrupt r

-- We ignore the result of the wait. It depends on the I/O manager. Also,
-- when the IOError is forced, it calls strerror with a safe foreign call.
-- The return from that call marks the thread as not blocked, which hides
-- the bug.
--
-- The thread must stay runnable until the exception from timeout comes. If
-- it blocks, in threadDelay for example, the exception cancels that block
-- and the bug does not show. yield lets the thread that throws the exception
-- run.
waitThenInterrupt :: Fd -> IO ()
waitThenInterrupt fd = do
  _ <- tryIOError (threadWaitRead fd)
  timeout 100000 (forever yield :: IO ()) >>= print
