-- #28300, item 2.  `f` should have arity 1, because of the shared
-- (expensive x).  It used to get arity 2, so (map (f 7) xs) recomputed
-- (expensive 7) for each element of xs.
--
-- Why?  `arityLam` used to make a bottoming lambda one-shot, and
-- `andArityType` combines the one-shot info of the two branches with
-- `bestOneShot`, so the \y in the other branch was treated as one-shot too,
-- and we eta-expanded over (expensive x).
-- See Note [Combining case branches: optimistic one-shot-ness]
-- in GHC.Core.Opt.Arity.
module T28300a where

expensive :: Int -> Int
expensive n = n * 3
{-# NOINLINE expensive #-}

f :: Int -> Int -> Int
f x = let v = expensive x
      in case x of
           0 -> \y -> error (show v)
           _ -> \y -> v + y
