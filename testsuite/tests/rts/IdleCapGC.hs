-- A GC that the idle capabilities do not take part in (+RTS -qg) must not
-- wake them up. Count the voluntary context switches of the process over
-- many GCs: each wake-up of an idle capability gives at least one.
import Control.Concurrent
import Control.Monad
import System.Exit
import System.Mem

foreign import ccall unsafe "voluntary_switches" voluntarySwitches :: IO Int

main :: IO ()
main = do
  -- Let the workers of the other capabilities go to sleep as spare workers.
  threadDelay 100000
  a <- voluntarySwitches
  replicateM_ 1000 performMajorGC
  b <- voluntarySwitches
  when (b - a >= 100) $
    die ("idle capabilities woke up: " ++ show (b - a)
         ++ " voluntary context switches")
