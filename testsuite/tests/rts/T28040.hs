-- #28040: gcdetails_threads must count the threads that took part in the
-- collection, not the capabilities. With -qn1 exactly one thread takes
-- part, whatever the -N value and the number of cores. So no collection
-- is parallel and the parallel GC totals stay at 0.
import GHC.Stats (RTSStats (..), GCDetails (..), getRTSStats)
import System.Mem (performGC)

main :: IO ()
main = do
  performGC
  s <- getRTSStats
  print (gcdetails_threads (gc s))
  print (copied_bytes s > 0)
  print (par_copied_bytes s)
