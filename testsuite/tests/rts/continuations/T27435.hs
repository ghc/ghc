{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Regression test for #27435: a PromptTag# is a bare header, the
--   smallest heap object there is, and the compacting GC (+RTS -c)
--   must cope with objects of that size.

module Main where

import ContIO
import System.Mem (performMajorGC)
import Data.IORef
import Control.Monad (forM_, replicateM_)

data Box = Box !(IO Int -> IO Int)

capture :: PromptTag Int -> IORef [Box] -> IO ()
capture tag ref =
  prompt tag (do
    x <- control0 tag (\k -> do modifyIORef' ref (Box k :); return 999)
    return (x + 1)) >> return ()

main :: IO ()
main = do
  ref <- newIORef [] :: IO (IORef [Box])
  tag <- newPromptTag :: IO (PromptTag Int)
  forM_ [1..5000::Int] $ \_ -> capture tag ref
  replicateM_ 20 performMajorGC
  boxes <- readIORef ref
  total <- newIORef (0 :: Int)
  forM_ [1..5::Int] $ \_ -> do
    forM_ boxes $ \(Box k) -> do
      v <- k (return 41)
      modifyIORef' total (+ v)
    performMajorGC
  t <- readIORef total
  print t
