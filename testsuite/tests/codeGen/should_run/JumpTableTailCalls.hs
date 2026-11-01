{-# LANGUAGE MagicHash #-}

-- All alternatives of f but one are tail calls alone. With shortcutting (-O2)
-- their entries in the jump table can name the functions called, which leaves
-- the table with one block to jump to. The jump must stay all the same.
module Main (main) where

import Data.IORef
import GHC.Exts
import System.IO.Unsafe

r :: IORef Int
r = unsafePerformIO (newIORef 0)
{-# NOINLINE r #-}

a1, a2, a3, a4, a5, a6 :: IO ()
a1 = modifyIORef' r (+ 1)
a2 = modifyIORef' r (+ 20)
a3 = modifyIORef' r (+ 300)
a4 = modifyIORef' r (+ 4000)
a5 = modifyIORef' r (+ 50000)
a6 = modifyIORef' r (* 3)
{-# NOINLINE a1 #-}
{-# NOINLINE a2 #-}
{-# NOINLINE a3 #-}
{-# NOINLINE a4 #-}
{-# NOINLINE a5 #-}
{-# NOINLINE a6 #-}

f :: Int# -> Int# -> IO ()
f y n = case n of
  0# -> a1
  1# -> a2
  2# -> a3
  3# -> a4
  4# -> a5
  5# -> modifyIORef' r (+ I# (y *# y))
  _  -> a6
{-# NOINLINE f #-}

main :: IO ()
main = mapM_ (\(I# n) -> f 7# n >> readIORef r >>= print) [0 .. 9]
