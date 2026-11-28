-- CAFs and functions, with and without CAF references, used by CafB and
-- CafMain (early-caf-gc).
module CafA (table, lookupA, sumA, plain, lenA) where

{-# NOINLINE table #-}
table :: [Int]
table = map (* 3) [1 .. 20000]

{-# NOINLINE lookupA #-}
lookupA :: Int -> Int
lookupA i = table !! i

{-# NOINLINE sumA #-}
sumA :: Int -> Int
sumA n = sum (take n table)

-- No CAF references.
{-# NOINLINE plain #-}
plain :: Int -> Int
plain x = x * 2 + 1

{-# NOINLINE lenA #-}
lenA :: [a] -> Int
lenA = length
