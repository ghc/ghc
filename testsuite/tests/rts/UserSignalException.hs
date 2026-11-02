-- An exception from a signal handler is reported, as it is for a thread from
-- forkIO.

import Control.Concurrent
import Control.Exception
import GHC.Conc (setUncaughtExceptionHandler)
import System.Posix.Signals

main :: IO ()
main = do
  setUncaughtExceptionHandler $ \e ->
    putStrLn ("uncaught: " ++ maybe "other" show (fromException e :: Maybe IOException))
  _ <- installHandler sigUSR1 (Catch (throwIO (userError "from handler"))) Nothing
  raiseSignal sigUSR1
  threadDelay 200000
  putStrLn "done"
