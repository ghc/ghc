module T28387 where

f :: a
f = undefined
{-# NOINLINE f #-}

{-# RULES "f/f" forall x. f (f x) = () #-}
