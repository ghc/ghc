{-# LANGUAGE BangPatterns #-}
module T28275b (f) where

import T28275bA

-- #28275: the join point `j` is shared by the branches of the loop `loop`;
-- it is not an exit join point.  But one call to `j` is in the exit of
-- the inner loop (from inlining linkAll), and the occurrence analyser used
-- to mark `j` as inside-lambda via that path.  Then `j` looked like an exit
-- join point (see `isExitJoinId`), and was never inlined.  So SpecConstr
-- could not see the constructor arguments of the recursive calls to `loop`,
-- and we allocated a BA box on every iteration.
-- See (W5) in Note [Occurrence analysis for join points] in GHC.Core.Opt.OccurAnal.

data B = BA !Stk | BS !Int

f :: Int -> Int
f n = finish (loop 1 (BA Nada))
  where
    loop :: Int -> B -> B
    loop !y v = case v of
        BA stk -> case stk of
          Push x _ | y < x     -> case linkAll y stk of !r -> j (BS (ins y r))
                   | otherwise -> j (BA (Push y stk))
          Nada                 -> j (BA (Push y Nada))
        BS m                   -> j (BS (ins y m))
      where
        j karg | y == n    = karg
               | otherwise = loop (y+1) karg

finish :: B -> Int
finish (BA s) = sumStk s
finish (BS m) = m

sumStk :: Stk -> Int
sumStk Nada       = 0
sumStk (Push x s) = x + sumStk s
{-# NOINLINE sumStk #-}
