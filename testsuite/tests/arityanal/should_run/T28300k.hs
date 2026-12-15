{-# LANGUAGE MagicHash, ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- A variant of T28300i, in which the floated bottoming binding is the loop
-- breaker of a recursive group.  Float-out gives
--      Rec { f   = \x. MkT (lvl x)
--          ; lvl = \x. woo (check# (...case f (x-11) of MkT g -> g `seq` x...)) }
-- With -fpedantic-bottoms `lvl` should get arity 1 (see T28300h).  But
-- float-out used to give it arity 2, as well as a bottoming signature of
-- depth 2.  The Simplifier corrects the arity when it simplifies the binding
-- of `lvl`; but `lvl` is the loop breaker, so that happens last.  Meanwhile,
-- in the right-hand side of `lvl` itself, `f` inlines, and `g` becomes
-- (lvl (x-11)), which looked like a partial application, and so a value;
-- and the Simplifier discarded the `seq`.  But that `seq` must evaluate
-- (check# 0), which diverges.
-- See (PB4) in Note [Pedantic bottoms] in GHC.Core.Opt.Arity.

import Control.Exception
import GHC.Exts

woo :: Int# -> Int -> a
woo a b = error ("woo" ++ show (I# a + b))
{-# NOINLINE woo #-}

check# :: Int -> Int#
check# (I# n) = if isTrue# (n ># 3#) then n else error "check"
{-# NOINLINE check# #-}

data T = MkT (Int -> Int)

f :: Int -> T
f x = MkT (woo (check# (if x > 10
                        then case f (x-11) of MkT g -> g `seq` x
                        else x)))

main :: IO ()
main = do { r <- try (evaluate (case f 11 of MkT g -> g `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
