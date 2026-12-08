-- A nullary join point with a non-expandable unfolding must not be treated
-- as a data structure by CprAnal, else f loses its CPR property.
-- See (D3) in Note [CPR for data structures] in GHC.Core.Opt.CprAnal

module T28276a where

data T = MkT [Int] [Int] Int

data B = B1 Int | B2 Int | B3 Int | B4 Int

isA :: B -> Bool
isA (B1 _) = True
isA (B2 _) = True
isA _      = False

val :: B -> Int
val (B1 x) = x
val (B2 x) = x
val (B3 x) = x
val (B4 x) = x

-- Shaped like GHC.Core.Opt.Simplify.Env.extendFloats: case-of-case on
-- (isA b) turns each branch into a nullary join point
--    join $j = MkT (..non-trivial..) ys n'
-- whose unfolding is a value but is not expandable.
f :: T -> B -> T
f (MkT xs ys n) b
  | isA b     = MkT (val b : reverse xs) ys n'
  | otherwise = MkT xs (val b : reverse ys) n'
  where
    n' = n + val b
