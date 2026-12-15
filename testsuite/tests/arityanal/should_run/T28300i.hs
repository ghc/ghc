{-# LANGUAGE MagicHash, ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- A variant of T28300h, in which the float-out pass floats the RHS of `f`
-- to top level, giving
--      lvl = \x. woo (check# x)       -- Arity 1, signature <L><L>b
--      f   = \x. lvl x
-- With -fpedantic-bottoms `lvl` rightly gets arity 1 (see T28300h).  But its
-- bottoming signature, which float-out gives it, has depth 2; and that
-- tempted GHC to give `f` arity 2 (#28300).  Then the Simplifier thinks
-- that (f 0) is a partial application, and so a value, and discards the
-- `seq`.  But (f 0) `seq` () must diverge, because (check# 0) does.
-- See (PB4) in Note [Pedantic bottoms] in GHC.Core.Opt.Arity.

import Control.Exception
import GHC.Exts

woo :: Int# -> Int -> a
woo a b = error ("woo" ++ show (I# a + b))
{-# NOINLINE woo #-}

check# :: Int -> Int#
check# (I# n) = if isTrue# (n ># 3#) then n else error "check"
{-# NOINLINE check# #-}

f :: Int -> Int -> a
f x = woo (check# x)
{-# NOINLINE f #-}

main :: IO ()
main = do { r <- try (evaluate ((f 0 :: Int -> ()) `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
