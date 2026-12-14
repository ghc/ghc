-- Idle capabilities must wake up to steal the sparks of a busy capability.
-- The main thread stays runnable, so its own capability never runs the
-- sparks. With +RTS -qg -I0, neither a GC nor the idle GC wakes the idle
-- capabilities.
import Control.Concurrent
import Control.Exception (evaluate)
import GHC.Conc
import GHC.Clock (getMonotonicTime)
import System.Exit

main :: IO ()
main = do
  -- Let the workers of the other capabilities go to sleep as spare workers.
  threadDelay 100000
  let xs = [sum [1 .. n] | n <- [100000 .. 100031 :: Int]]
  mapM_ (\x -> x `par` return ()) xs
  t0 <- getMonotonicTime
  let wait = do
        n <- numSparks
        t <- getMonotonicTime
        if n == 0 then return ()
        else if t - t0 > 10 then die ("sparks not stolen: " ++ show n ++ " left")
        else yield >> wait
  wait
  -- Keep xs alive until here. The GC drops the sparks of dead closures, and
  -- then numSparks would be 0 although no capability stole a spark.
  _ <- evaluate (sum xs)
  return ()
