-- threadWaitRead on an fd that cannot be open must throw an exception. The
-- epoll I/O manager must not use such an fd as an index into its tables.

import Control.Concurrent
import System.IO.Error
import System.Posix.Types

main :: IO ()
main = mapM_ wait [-1, maxBound]
  where
    wait fd = tryIOError (threadWaitRead (Fd fd)) >>=
                putStrLn . either (show . ioeGetErrorType) (const "woken")
