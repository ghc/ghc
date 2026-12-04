-- A recursive variant of T28257.  When the Simplifier pushes a non-trivial
-- continuation into the RHS of a join point, the join point's demand info
-- (idDemandInfo) must be discarded, as well as its signatures.
-- See Note [Zapping analysis results for join points] in GHC.Core.Opt.Simplify.Utils
--
-- The early demand analysis (-fstrictness-before=1) gives `j` a call demand
-- whose inner one-shot card is for `y`, the argument supplied by the context.
-- Then `hide` inlines and the Simplifier pushes `arg` into j's RHS, which now
-- returns \z.  If the stale demand info survived, findRhsArity (which uses it
-- for recursive join points) would treat \z as one-shot, give `j` arity 2,
-- and `f` would be eta-expanded to arity 3, recomputing `expensive` for every
-- call of a partial application (f n p).  `f` should have arity 2.

module T28257a where

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

hide :: ((Int,Int) -> Int -> Int) -> (Int,Int) -> Int -> Int
hide g p = g p
{-# INLINE [1] hide #-}

f :: Int -> (Int,Int) -> Int -> Int
f n arg
  = hide (let j :: Int -> (Int,Int) -> Int -> Int
              j x = case x of
                      0 -> \y -> case y of
                             (a,c) -> case expensive (a + c + n) of
                                        t -> \z -> t + z
                      _ -> j (x-1)
          in j n)
         arg
