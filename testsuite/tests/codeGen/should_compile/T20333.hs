{-# LANGUAGE MagicHash #-}

-- Four Double#s that are fields of a function closure or a constructor, loaded
-- where the function's code or the case alternative starts, and all live across
-- a call that the closure or the constructor is dead after: it is saved across
-- the call in their place, and they are loaded from it again after the call
-- (#20333; Note [Fields loaded again after a call] in GHC.Cmm.LayoutStack). The
-- test looks for the stores of Double#s to the stack in the assembly: only
-- arguments, those that Q's constructor function, foo, bar, mk and h store on
-- their entries to the GC, and h's x once more, live across the evaluation of
-- q.
module T20333 (foo, bar, mk, Q (..), h) where

import GHC.Exts

-- Opaque, so that its callers pass y boxed and evaluate no argument.
{-# OPAQUE g #-}
g :: Double -> Double
g y = y * 2

-- The issue's example: f uses the fields after the evaluation of y.
foo :: Double# -> Double# -> Double# -> Double# -> [Double] -> [Double]
foo x1 x2 x3 x4 list = map f list
  where
    f (D# y) = D# (y +## x1 +## x2 +## x3 +## x4)

-- f uses them after a call to g.
bar :: Double# -> Double# -> Double# -> Double# -> [Double] -> [Double]
bar x1 x2 x3 x4 list = map f list
  where
    f y = case g y of D# z -> D# (z +## x1 +## x2 +## x3 +## x4)

{-# OPAQUE apply #-}
apply :: (Double# -> Double#) -> Double -> Double
apply f (D# x) = D# (f x)

-- f uses them in both arms of a branch before the call too, with no loop.
mk :: Double# -> Double# -> Double# -> Double# -> Double -> Double
mk a b c d n = apply f n
  where
    f x = case g (D# (if isTrue# (x >## 7.0##)
                        then (x *## a) +## (b *## c) -## d
                        else (x *## b) -## (a *## d) +## c)) of
            D# r -> r +## a +## b +## c +## d

data Q = Q Double# Double# Double# Double# | N

-- A loop before the call uses three of the constructor's fields.
{-# OPAQUE h #-}
h :: Q -> Double# -> Double#
h q x = case q of
  N -> x
  Q a b c d ->
    let loop i acc | isTrue# (i >=## a) = acc
                   | otherwise = loop (i +## 1.0##) (acc +## (i *## b) +## c)
    in case g (D# (loop 0.0## x +## d)) of
         D# r -> r +## a +## b +## c +## d
