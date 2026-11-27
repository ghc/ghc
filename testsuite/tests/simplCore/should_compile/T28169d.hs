{-# LANGUAGE MagicHash #-}
module T28169d where

import GHC.Exts

-- `f` is lazy in its arguments, but they are unlifted, so each argument
-- of the call in `h` gets the StrictArg treatment.  We must not then
-- duplicate the call to `f` exponentially: there should be four calls
-- (one for each combination of x1 and x2), not 64.
-- See (KD1) in Note [Keeping demand info in StrictArg Plan A]

f :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> [Int]
f a b c d e g = [I# a, I# b, I# c, I# d, I# e, I# g]
{-# NOINLINE f #-}

h :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> [Int]
h x1 x2 x3 x4 x5 x6
  = f (case x1 of { 0# -> 1#; _ -> 0# })
      (case x2 of { 0# -> 1#; _ -> 0# })
      (case x3 of { 0# -> 1#; _ -> 0# })
      (case x4 of { 0# -> 1#; _ -> 0# })
      (case x5 of { 0# -> 1#; _ -> 0# })
      (case x6 of { 0# -> 1#; _ -> 0# })
