-- A variant of T28257a, with /mutually/ recursive join points.  When the
-- Simplifier pushes a non-trivial continuation into the RHS of a join point,
-- the join point's arity (idArity) must be discarded too.
-- See Note [Zapping analysis results for join points] in GHC.Core.Opt.Simplify.Utils
--
-- Thanks to `oneShot`, `j1` and `j2` both (correctly) get idArity 2, for `x`
-- and `y`.  Then `hide` inlines and the Simplifier pushes `arg` into both
-- RHSs.  Now the right arity for `j2` is 1, because `expensive` is called
-- before \z.  `j2` is the loop breaker (only it is NOINLINE), so `j1` is
-- simplified first.  If the stale arity of `j2` survived, `findRhsArity`
-- would think (j2 (x-1)) is a cheap function of one more argument, and give
-- `j1` arity 2; and then `f` would be eta-expanded to arity 3, recomputing
-- `expensive` for every call of a partial application (f n p).
-- `f` should have arity 2.

module T28257b where

import GHC.Exts( oneShot )

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

hide :: ((Int,Int) -> Int -> Int) -> (Int,Int) -> Int -> Int
hide g p = g p
{-# INLINE [1] hide #-}

f :: Int -> (Int,Int) -> Int -> Int
f n arg
  = hide (let j1, j2 :: Int -> (Int,Int) -> Int -> Int
              j1 x = case x of
                       0 -> oneShot $ \y -> \z -> z + 1
                       _ -> j2 (x-1)
              j2 x = case x of
                       0 -> oneShot $ \y -> case y of
                              (a,c) -> case expensive (a + c + n) of
                                         t -> \z -> t + z
                       _ -> j1 (x-1)
              {-# NOINLINE j2 #-}
          in j1 n)
         arg
