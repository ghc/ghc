{-# LANGUAGE MagicHash, UnboxedTuples #-}
{-# OPTIONS_GHC -fno-strictness #-}
module T28333_A where

import GHC.Exts
import Control.Exception

-- No demand analysis in this module, so the only bottoming signatures come
-- from `exprIsDeadEnd_maybe`: see Note [Bottoming bindings] in
-- GHC.Core.Opt.Simplify.Utils.
-- All these functions can throw a /precise/ exception, so none of them may
-- get a signature that says `b` (botDiv):
--   * f1 and f5 get `x` (exnDiv)
--   * f2, f3 and f4 get no bottoming signature, because `exprIsDeadEnd_maybe`
--     gives up on a case with alternatives; see (DE2) and (DE3) in
--     Note [exprIsDeadEnd_maybe] in GHC.Core.Opt.Arity.  They guard against
--     teaching it to look into case alternatives, and getting the
--     Divergence wrong.

type M a = State# RealWorld -> (# State# RealWorld, a #)

precise :: String -> SomeException
precise s = toException (ErrorCall ("precise " ++ s))
{-# NOINLINE precise #-}

-- Just raiseIO#
f1 :: Int -> M Int
f1 n = raiseIO# (precise (show n))
{-# NOINLINE f1 #-}

-- raiseIO# under a case with one alternative
f2 :: Int -> M Int
f2 n = case n of I# x -> raiseIO# (precise (show (I# (x +# 1#))))
{-# NOINLINE f2 #-}

-- A case with a precise exception in the first alternative,
-- and an imprecise one in the second
f3 :: Bool -> M Int
f3 b = case b of
         False -> raiseIO# (precise "f3")
         True  -> error "f3: imprecise"
{-# NOINLINE f3 #-}

-- The same, with the alternatives the other way round
f4 :: Bool -> M Int
f4 b = case b of
         False -> error "f4: imprecise"
         True  -> raiseIO# (precise "f4")
{-# NOINLINE f4 #-}

-- raiseIO# in the scrutinee of a case.  The Simplifier discards the
-- alternative, leaving  (case raiseIO# .. of {})
f5 :: Int -> M Int
f5 n s = case raiseIO# (precise "f5") s of
           (# s1, b #) -> (# s1, if b then n else n+1 #)
{-# NOINLINE f5 #-}
