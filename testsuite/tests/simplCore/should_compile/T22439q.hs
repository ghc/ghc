{-# LANGUAGE BangPatterns #-}
module T22439q where

import Data.Void

-- In both `f1` and `f2`, a case expression of type Void, whose
-- alternatives are /not/ visibly bottoming, is scrutinised in a strict
-- context with a big continuation.  We must not duplicate that
-- continuation into the alternatives; instead we should make a join point.
-- See `altsWouldDup` in GHC.Core.Opt.Simplify.Iteration, which must not
-- treat an alternative as bottoming just because its type is empty.
--
-- The test checks that each of the literals 7777 and 8888 appears just
-- once in the output.

h1 :: a -> Int
h1 !_ = 3
{-# NOINLINE h1 #-}

h2 :: a -> Int -> Int
h2 !_ n = n
{-# NOINLINE h2 #-}

-- The continuation is a StrictArg
f1 :: (Int -> Void) -> Bool -> Int -> Int
f1 g b m = case h1 (if b then g 1 else g 2) of
             n -> sum (map (* n) [m, m+1, m+2, m*n, m*7777, 2*m+n]) * product [n .. m]

-- The continuation is a StrictBind
f2 :: (Int -> Void) -> Bool -> Int -> Int
f2 g b m = let x = if b then g 1 else g 2
           in h2 x (sum (map (* m) [m, m+1, m+2, m*m, m*8888, 2*m+m]))
              * h2 x (product [m .. m+m])
