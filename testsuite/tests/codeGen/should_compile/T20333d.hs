{-# LANGUAGE MagicHash #-}

-- A function closure also keeps alive the CAFs that its code reaches. So it is
-- saved across a call in place of its free variables only if the code after
-- the call reaches those CAFs too (Note [Fields loaded again after
-- a call] in GHC.Cmm.LayoutStack). The test looks for the stores of locals to
-- the two words below Sp in the Cmm. The free variables of i1, i2 and i3,
-- Int#s, are stored in three pairs, those of i4 not at all, and those of d1, d2
-- and d3, Double#s, only by D's constructor function and by entries to the GC,
-- one of each pair in those words. The I64 store left over is in the update
-- frame of the CAF, big.
module T20333d (D, I, d1, d2, d3, i1, i2, i3, i4) where

import GHC.Exts

{-# OPAQUE one #-}
one :: Int -> [Int]
one x = [x]

-- a CAF, which stands for a large list
{-# NOINLINE big #-}
big :: [Int]
big = one 3

{-# OPAQUE look #-}
look :: Int -> [Int] -> Int
look y xs = case xs of { [] -> y; x : _ -> x }

{-# OPAQUE pick #-}
pick :: Int -> Int -> Int
pick x y = case y of { 0 -> y; _ -> x }

{-# OPAQUE apply #-}
apply :: (Int -> b) -> Int -> b
apply f x = f x

data D = D Int Double# Double#
data I = I Int Int# Int#

-- The function \y reaches no CAF. d2 allocates a function in it before
-- the call, and d3 a thunk. \y is saved in place of a and b.
d1, d2, d3 :: Double# -> Double# -> Int -> D
d1 a b = apply (\y -> case pick y y of n@(I# _) -> D n a b)
d2 a b = apply (\y -> case apply (\z -> pick y z) y of n@(I# _) -> D n a b)
d3 a b = apply (\y -> case pick (y * 17) y of n@(I# _) -> D n a b)

-- As above, but \y reaches big, and the code after the call doesn't. a and b
-- are saved.
i1, i2, i3 :: Int# -> Int# -> Int -> I
i1 a b = apply (\y -> case look y big of n@(I# _) -> I n a b)
i2 a b = apply (\y -> case apply (\z -> look z (y : big)) y of
                       n@(I# _) -> I n a b)
i3 a b = apply (\y -> case pick (look y big) y of n@(I# _) -> I n a b)

-- The code after the call reaches big too. \y is saved in place of a and b.
i4 :: Int# -> Int# -> Int -> (I, Int)
i4 a b = apply (\y -> case look y big of n@(I# _) -> (I n a b, look n big))
