-- A thread waits on an fd that another thread closes, so select fails with
-- EBADF. Then the selectbis I/O manager tests each fd alone. A signal that is
-- pending at the same time must not stop the program.

import Control.Concurrent
import Control.Exception
import System.Posix.IO
import System.Posix.Signals

main :: IO ()
main = do
  done <- newEmptyMVar
  _ <- installHandler sigUSR1 (Catch (putMVar done ())) Nothing
  (r, _w) <- createPipe
  started <- newEmptyMVar
  _ <- forkIO $ do
    putMVar started ()
    res <- try (threadWaitRead (fromIntegral r)) :: IO (Either IOException ())
    putStrLn (either (const "waiter: failed") (const "waiter: ready") res)
  takeMVar started
  yield
  closeFd r
  raiseSignal sigUSR1
  takeMVar done
  threadDelay 100000
  putStrLn "ok"
