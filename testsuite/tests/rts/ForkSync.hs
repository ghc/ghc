-- The child of forkProcess must not inherit a sync from a thread that is
-- gone. Here the ticker flushes the eventlog on every tick, and each flush
-- requests a sync without a capability. If that came after forkProcess got
-- all the capabilities and before fork(), the child used to inherit
-- pending_sync and hang before it ran the forked action. The window is
-- short, so we fork many times.
-- The child does not run hs_exit: with a flush on every tick, hs_exit can
-- deadlock with a flush that the ticker starts just before the shutdown.
import Control.Concurrent
import Control.Monad
import System.Exit
import System.Mem
import System.Posix.Process
import System.Posix.Signals

main :: IO ()
main = forM_ [1 .. 1000 :: Int] $ \i -> do
  pid <- forkProcess (performMajorGC >> exitImmediately ExitSuccess)
  ok <- wait pid (5000 :: Int)
  unless ok $ do
    signalProcess sigKILL pid
    die ("child " ++ show i ++ " hung")
  where
    -- Poll, so that a hung child does not hang the test too.
    wait _ 0 = return False
    wait pid k = do
      st <- getProcessStatus False False pid
      case st of
        Just (Exited ExitSuccess) -> return True
        Just s -> die ("child: " ++ show s)
        Nothing -> threadDelay 1000 >> wait pid (k - 1)
