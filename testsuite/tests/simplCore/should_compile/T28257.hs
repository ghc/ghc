-- When the Simplifier pushes a non-trivial continuation into the RHS of a
-- join point, the join point's demand signature must be discarded (#28257).
-- See Note [Demand signatures for join points with a pushed-in continuation]
-- in GHC.Core.Opt.Simplify.Iteration
--
-- `hide`'s signature puts a call demand on its first argument, so the first
-- demand analysis (run early, by -fstrictness-before=1) gives the join point
-- `j` a signature <ML><1P(ML,ML)>, where the <1P(ML,ML)> is for `y`, the argument
-- supplied by the context.  Then `hide` inlines in phase 1, and the Simplifier
-- pushes (ApplyTo arg) into `j`'s RHS.  The old signature would now apply to `z`.
--
-- The NOINLINE stops `j` being inlined, `expensive` stops `j` being eta-expanded,
-- and -fno-full-laziness stops `j` floating out of the argument of `hide`.

module T28257 where

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

hide :: ((Int,Int) -> Int -> Int) -> (Int,Int) -> Int -> Int
hide g p = g p
{-# INLINE [1] hide #-}

f :: Int -> Bool -> (Int,Int) -> Int -> Int
f n b arg
  = hide (let { j :: Int -> (Int,Int) -> Int -> Int
              ; j x = \y -> case y of
                              (a,c) -> case expensive (x*a + c + n) of
                                         t -> \z -> t + z
              ; {-# NOINLINE j #-} }
          in if b then j n else j (n+1))
         arg
