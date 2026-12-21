import Control.Concurrent
import Control.Monad
import GHC.Stack.CloneStack (cloneThreadStack)
import GHC.Stats

clones :: Int
clones = 32

-- A cloned stack (chunk) is a large object.
-- So, cloning a stack performs large object allocations and we ensure
-- that we run the garbage collector promptly when the stack is cloned often.
-- This is important when a thread clones the stack of a thread regularly, otherwise
-- we might retain large objects longer than necessary.
-- We simply test that cloning a stack triggers a GC often enough,
-- but give no upper limit.
--
-- This test catches this property by setting the large object limit to be smaller
-- than the stack chunk size. Thus, every stack clone will allocate more than the limit allows
-- forcing a GC.
main :: IO ()
main = do
  block <- newEmptyMVar
  t <- forkIO (takeMVar block)
  s0 <- getRTSStats
  replicateM_ clones (cloneThreadStack t)
  s1 <- getRTSStats
  let gcCount = fromIntegral (gcs s1 - gcs s0)
  -- Each clone needs to cause a GC, otherwise we are retaining the previous copied stack.
  when (gcCount < clones - 1) $
    putStrLn (show clones ++ " clones with " ++ show gcCount ++ " GCs")
  putMVar block ()
