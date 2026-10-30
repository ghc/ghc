-- #28060: a finalizer that a GC schedules runs before the main thread goes on,
-- not at the RTS timer's next context switch. But a chain of finalizers, each
-- making the weak pointer of the next, does not keep the main thread waiting
-- till the last has run: not where each allocates more than the nursery, which
-- the second round tries again after the finalizers of the first, nor where
-- each ends by using up the nursery, nor where each leaves that to new threads.
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Bits
import Data.IORef

main :: IO ()
main = do
  let alloc n = forM_ [n .. n + 100] $ \i ->  -- 100 KB, more than the nursery
        evaluate (bit (8000 + i) :: Integer)
      large n = void $ evaluate (bit (800000 + n) :: Integer)  -- 100 KB at once
      fork n = forkIO (large n) >> void (forkIO $ large n)
      chain ran use = newIORef () >>= \r -> void $ mkWeakIORef r $ do
        n <- readIORef ran
        writeIORef ran (n + 1)
        when (n < 100000) $ chain ran use >> use n
  forM_ [(1, alloc), (2, alloc), (3, large), (4, fork)] $ \(i, use) -> do
    ran <- newIORef 0
    chain ran use
    forM_ [i .. i + 4] alloc
    let more k = readIORef ran >>= \n -> when (n == 0 && k < 100) $ do
          newIORef () >>= \r -> void $ mkWeakIORef r (pure ())
          evaluate (popCount (bit (100000000 + k) :: Integer)) >> more (k + 1)
    more 0  -- after a delay, main first has to run for long enough
    readIORef ran >>= \n -> when (n == 0 || n > 100000) $ print (i, n)
    writeIORef ran 100000
    replicateM_ 10 yield  -- lets finalizers and threads of this round finish
