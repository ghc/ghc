{-# LANGUAGE BangPatterns #-}
module T28275bA (Stk(..), linkAll, ins) where

data Stk = Push !Int !Stk | Nada

-- INLINABLE, and its body is a loop, which becomes a joinrec when inlined.
-- The free variable k stops full laziness floating the loop to top level.
linkAll :: Int -> Stk -> Int
linkAll k = go 0
  where
    go !z Nada       = z + k
    go !z (Push x s) = go (comb z x) s
{-# INLINABLE linkAll #-}

comb :: Int -> Int -> Int
comb a b = a*2 + b
{-# NOINLINE comb #-}

ins :: Int -> Int -> Int
ins y m = y + m
{-# NOINLINE ins #-}
