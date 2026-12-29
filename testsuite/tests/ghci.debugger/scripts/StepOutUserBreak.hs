module Main where

h :: Int -> Bool
h x = x > 0
{-# NOINLINE h #-}

f :: Int -> Int
f x = case h x of
  True  -> x + 1
  False -> x + 2
{-# NOINLINE f #-}

g :: Int -> Int
g y = case f y of
  0 -> 0
  n -> n * 2

main :: IO ()
main = print (g 10)
