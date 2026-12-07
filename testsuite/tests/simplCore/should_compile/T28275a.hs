module T28275a (f) where

-- #28275: the thunk `t` is used only on an exit path of the loop `go`.
-- After exitification it is used once, in the exit join point, outside
-- the loop, so we should inline it there and not allocate a thunk.
-- But the occurrence analyser used to mark `t` as inside-lambda; see
-- (W5) in Note [Occurrence analysis for join points] in GHC.Core.Opt.OccurAnal.
--
-- The second exit (x > 1000000) does not use `t`, so `t` is lazy: otherwise
-- demand analysis would make it strict and it would never be a thunk.

expensive :: Int -> Int
expensive a = a * a + 7
{-# NOINLINE expensive #-}

f :: Int -> Int -> Int -> Int -> Int
f bar n0 x0 y0 = go n0 x0 y0
  where
    t = expensive bar
    go 0 x _ = t + x*x
    go n x y | x > 1000000 = x
             | otherwise   = go (n-1) (x+y) y
