-- It is a program error to wait on an fd after it is closed, because the fd
-- number can be used again for a new file. But while it is not used again,
-- threadWaitRead must throw an exception.

import Control.Concurrent
import System.IO.Error
import System.Posix.IO

main :: IO ()
main = do
  (r, _w) <- createPipe
  closeFd r
  tryIOError (threadWaitRead r) >>=
    putStrLn . either (show . ioeGetErrorType) (const "woken")
