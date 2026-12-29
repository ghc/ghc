{-# LANGUAGE MagicHash, ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- Like T28300h, but the possibly-diverging evaluation is in a non-recursive
-- join point:
--      f = \x. join j m = woo (check# (x + m)) in
--              joinrec go n = case n of { 0# -> j 3; _ -> go (n -# 1#) } in
--              go 10#
-- With -fpedantic-bottoms `j` must get arity 1, not 2: (j 3) evaluates
-- (check# (x+3)).  But GHC used a cheap-and-cheerful arity analysis for
-- non-recursive join points, which took no account of -fpedantic-bottoms,
-- and gave `j` arity 2.  That arity propagated to `go`, and thence to `f`,
-- which was eta-expanded; so (f (-3) `seq` ()) wrongly converged (#28383).
-- See (PB3) in Note [Pedantic bottoms], and (ATNR2) in
-- Note [arityType for non-recursive let-bindings], in GHC.Core.Opt.Arity.

import Control.Exception
import GHC.Exts

woo :: Int# -> Int -> Int
woo a b = error ("woo" ++ show (I# a + b))
{-# NOINLINE woo #-}

check# :: Int -> Int#
check# (I# n) = if isTrue# (n ># 3#) then n else error "check"
{-# NOINLINE check# #-}

f :: Int -> Int -> Int
f x = go 10#
  where
    j m = woo (check# (x + m))
    {-# NOINLINE j #-}

    go 0# = j 3
    go n  = go (n -# 1#)
{-# NOINLINE f #-}

main :: IO ()
main = do { r <- try (evaluate (f (-3) `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
