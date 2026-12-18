{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

-- In each `g`, the call (g True (error "imprecise")) does not evaluate
-- its second argument: it calls a function that throws a precise
-- exception.  So `g` must not be strict in `x`, and we should see the
-- precise exception, not the imprecise one.

import T28333_A
import T28333_B
import GHC.IO
import Control.Exception

g1, g2, g3, g4, g5, g6 :: Bool -> Int -> IO Int
g1 b x = if b then IO (f1 1)     else x `seq` return (x+1)
g2 b x = if b then IO (f2 1)     else x `seq` return (x+1)
g3 b x = if b then IO (f3 False) else x `seq` return (x+1)
g4 b x = if b then IO (f4 True)  else x `seq` return (x+1)
g5 b x = if b then IO (f5 1)     else x `seq` return (x+1)
g6 b x = if b then IO (\s -> f6 True s 1) else x `seq` return (x+1)
{-# NOINLINE g1 #-}
{-# NOINLINE g2 #-}
{-# NOINLINE g3 #-}
{-# NOINLINE g4 #-}
{-# NOINLINE g5 #-}
{-# NOINLINE g6 #-}

try_it :: (Bool -> Int -> IO Int) -> IO ()
try_it g = (g True (error "imprecise") >>= print)
             `catch` \(ErrorCall m) -> putStrLn ("Caught: " ++ m)

main :: IO ()
main = do { try_it g1; try_it g2; try_it g3; try_it g4; try_it g5; try_it g6 }
