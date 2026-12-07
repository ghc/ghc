-- The child of forkProcess keeps the signal handlers of the parent.

import System.Exit
import System.Posix.Process
import System.Posix.Signals

main :: IO ()
main = do
  _ <- installHandler sigUSR1 (Catch (return ())) Nothing
  pid <- forkProcess $ do
    old <- installHandler sigUSR1 Default Nothing
    case old of
      Catch _ -> exitSuccess
      _ -> exitWith (ExitFailure 3)
  getProcessStatus True False pid >>= print
