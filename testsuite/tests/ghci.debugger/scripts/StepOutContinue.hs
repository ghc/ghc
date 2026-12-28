module Main where

h :: Int -> Int
h z = z + 1
{-# NOINLINE h #-}

f :: Int -> Bool
f x = even (h x)
{-# NOINLINE f #-}

g :: Int -> Bool
g y = case f y of
  True  -> False
  False -> True

main :: IO ()
main = print (g 10) >> print (g 11)
