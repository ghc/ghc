module Main where

import Control.Concurrent
import Control.Exception
import System.IO.Unsafe

cleanupDone :: MVar ()
cleanupDone = unsafePerformIO newEmptyMVar
{-# NOINLINE cleanupDone #-}

f :: () -> IO ()
f () = throwIO (ErrorCall "boom") `finally` g ()

g :: () -> IO ()
g () = putStrLn "cleanup" >> putMVar cleanupDone ()

main :: IO ()
main = f ()
