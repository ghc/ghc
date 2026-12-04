-- Another variant of T28257a.  When the Simplifier pushes a non-trivial
-- continuation into the RHS of a join point, the join point's call arity
-- (idCallArity) must be discarded too.
-- See Note [Zapping analysis results for join points] in GHC.Core.Opt.Simplify.Utils
--
-- Call Arity sees (j n) applied to `arg`, and so gives `j` call arity 2, for
-- `x` and `y`.  Then the Simplifier pushes `arg` into j's RHS, which now
-- returns \z.  If the stale call arity survived, findRhsArity (which uses it
-- for recursive join points) would treat \z as one-shot, give `j` arity 2,
-- and `f` would be eta-expanded to arity 3, recomputing `expensive` for every
-- call of a partial application (f n p).  `f` should have arity 2.
--
-- With plain -O, the Simplifier pushes `arg` into `j` long before Call Arity
-- runs.  Hence -O0 -fcall-arity: then the Simplifier run after Call Arity is
-- the first one to see the program.

module T28257c where

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

f :: Int -> (Int,Int) -> Int -> Int
f n arg
  = (let j :: Int -> (Int,Int) -> Int -> Int
         j x = case x of
                 0 -> \y -> case y of
                        (a,c) -> case expensive (a + c + n) of
                                   t -> \z -> t + z
                 _ -> j (x-1)
     in j n) arg
