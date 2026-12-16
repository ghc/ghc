module Main where

import T22439r_A

-- `f` is a lambda (under a cast), so (f `seq` x) is just `x`.
-- But `f` has a bottoming demand signature <L>b, and arity analysis
-- must not conclude that `f` itself is bottom, and hence that `g` is.
-- See Note [Arity trimming] in GHC.Core.Opt.Arity

g :: Int -> Int
g x = f `seq` x
{-# NOINLINE g #-}

k :: Int -> Int
k y = g y + 1

main :: IO ()
main = print (k 5)
