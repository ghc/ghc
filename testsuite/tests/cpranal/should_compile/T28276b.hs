-- A function returning a NOINLINE data structure should not get the CPR
-- property: a case on `x` never cancels, so the wrapper of `f` would rebox
-- `x` at every call.  See the exception to (R1) in
-- Note [CPR for data structures] in GHC.Core.Opt.CprAnal

module T28276b where

x :: (Int, Int)
x = (1, 2)
{-# NOINLINE x #-}

f :: Bool -> Int -> (Int, Int)
f b n = if b then x else (n, n+1)
{-# NOINLINE f #-}

g :: Int -> [(Int, Int)]
g n = [f (even k) k | k <- [1..n]]
