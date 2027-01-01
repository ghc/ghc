{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
module Main (main) where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int32, Int64)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

newtype Counter = Counter Int32

{-# NOINLINE counters #-}
counters :: IORef (Int32, Map.Map Int32 Int64)
counters = unsafePerformIO (newIORef (0, Map.empty))

change :: Int64 -> Counter -> IO Int64
change by (Counter identity) = atomicModifyIORef' counters $ \(next, counts) ->
  let count = Map.findWithDefault 0 identity counts + by
  in ((next, Map.insert identity count counts), count)

main :: IO ()
main = do
  atomicModifyIORef' counters (\(n, m) -> ((n + 1, Map.insert 1 0 m), ()))
  _ <- change 1 (Counter 1)
  n <- change 0 (Counter 1)
  print n
