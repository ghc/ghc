-- A signal interrupts a safe foreign call. When the main thread yields, the
-- handler must run before the main thread makes the next foreign call.

import Control.Concurrent
import Data.IORef
import Foreign.C
import System.Posix.Signals

foreign import ccall safe "pause" c_pause :: IO CInt
foreign import ccall unsafe "ualarm" c_ualarm :: CUInt -> CUInt -> IO CUInt

main :: IO ()
main = do
  ran <- newIORef False
  _ <- installHandler sigALRM (Catch (writeIORef ran True)) Nothing
  -- SIGALRM every 0.1s, so that a late handler gives a count above 1
  _ <- c_ualarm 100000 100000
  let loop :: Int -> IO Int
      loop n = do
        _ <- c_pause
        yield
        done <- readIORef ran
        if done then return n else loop (n + 1)
  n <- loop 1
  _ <- c_ualarm 0 0
  print n
