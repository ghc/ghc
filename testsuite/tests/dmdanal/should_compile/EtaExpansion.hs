module Foo( wombat ) where

-- We expect f to keep arity 1, even though (f s) is called with two
-- more arguments: we don't bother to eta-expand a bottoming function.
-- See Note [Combining arity type with demand info] in GHC.Core.Opt.Arity
f :: String -> Int -> Int -> Int
{-# NOINLINE f #-}
f s = error s

g :: (Int -> Int -> Int) -> Maybe Int
{-# NOINLINE g #-}
g h = let h1 = h 2 in Just (h1 2 + h1 3)

wombat s = g (f s)
