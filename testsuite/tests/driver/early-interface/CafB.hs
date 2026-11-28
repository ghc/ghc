-- A CAF built from CafA's CAF, and functions that reach CafA's CAFs only
-- through CafA's functions (early-caf-gc).
module CafB (bTable, useB, plainB) where

import CafA

{-# NOINLINE bTable #-}
bTable :: [Int]
bTable = map lookupA [0, 7 .. 19999]

{-# NOINLINE useB #-}
useB :: Int -> Int
useB k = sumA k + plain k + lenA bTable

{-# NOINLINE plainB #-}
plainB :: Int -> Int
plainB k = plain (plain k)
