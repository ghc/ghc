{-# LANGUAGE TypeData, BangPatterns #-}
module T28169c where

-- A GADT-style `type data` constructor has an equality (a ~ Int), but no
-- wrapper, so the equality is not an argument of its worker.  The strictness
-- marks of the constructor (dataConRepStrictness) must agree, or we get an
-- assertion failure when demand analysis considers unboxing `x`.

type data T a where
  MkT :: Int -> T Int

f :: T a -> ()
f !x = ()
