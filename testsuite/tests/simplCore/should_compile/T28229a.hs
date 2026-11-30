{-# LANGUAGE BangPatterns #-}
module T28229a where

-- #28229: we should not inline the join point (join $j a = S a) that
-- we get from floating the case out of S's strict field in `foo`.
-- If we do, `bar` makes a join point that abstracts over the boxed `r`,
-- and allocates an S box:   jump $j (S (+# bx 1#))
-- The test greps for "(S ", which appears only in that bad Core.

data T = S !Int | P Word | N Word

foo :: T -> T
foo x = S (case x of { S n -> n+1; P _ -> 1; N _ -> 0 })

bar :: T -> Int -> Int
bar x y = case foo x of
            !r -> case y of
                    0 -> 0
                    _ -> case r of
                           S n -> g n y n y
                           _   -> g y y y y

g :: Int -> Int -> Int -> Int -> Int
g a b c d = a*b + c*d
{-# NOINLINE g #-}
