-- On SIGQUIT the RTS writes a message, and the program continues.

import Control.Concurrent
import System.Posix.Signals

main :: IO ()
main = do
  raiseSignal sigQUIT
  threadDelay 100000
  putStrLn "still running"
