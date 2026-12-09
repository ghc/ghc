-- hSetEcho masks SIGTTOU around tcsetattr, and then restores the old mask.
-- The mask is per OS thread, so both must happen on the same OS thread.
-- Call hSetEcho from a thread that is not bound, while other threads use the
-- OS threads for safe foreign calls, so that it can change OS thread. Then
-- check that no OS thread has SIGTTOU still masked.
import Control.Concurrent
import Control.Monad
import Data.Bits
import Data.List (isPrefixOf)
import Foreign.C
import Numeric (readHex)
import System.Directory (listDirectory)
import System.IO
import System.Posix.IO (fdToHandle)
import System.Posix.Signals (sigTTOU)
import System.Posix.Terminal (openPseudoTerminal)

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt

-- The name and the signal mask of each OS thread of the process.
osThreads :: IO [(String, Integer)]
osThreads = do
  tids <- listDirectory "/proc/self/task"
  forM tids $ \tid -> do
    ls <- lines <$> readFile ("/proc/self/task/" ++ tid ++ "/status")
    let field f = case [drop 1 (dropWhile (/= '\t') l) | l <- ls, f `isPrefixOf` l] of
          [v] -> v
          _ -> error ("no " ++ f)
    case readHex (field "SigBlk:") of
      [(mask, "")] -> pure (field "Name:", mask)
      _ -> error "bad SigBlk"

main :: IO ()
main = do
  (_, slave) <- openPseudoTerminal
  h <- fdToHandle slave
  replicateM_ 4 (forkIO (forever (c_usleep 50 >> yield)))
  done <- newEmptyMVar
  _ <- forkIO (mapM_ (hSetEcho h . even) [1 .. 200000 :: Int] >> putMVar done ())
  takeMVar done
  ts <- osThreads
  -- The ticker thread masks all signals.
  let masked = [n | (n, m) <- ts, n /= "ghc_ticker", testBit m (fromIntegral sigTTOU - 1)]
  putStrLn ("OS threads with SIGTTOU still masked: " ++ show (length masked))
