{-# LANGUAGE DataKinds #-}
module Main (main) where

import CgLib

x :: Bool
x = fieldsSam UNil UNil

-- An unknown call of its argument.
apply :: (Int -> Int -> Int) -> Int -> Int
apply f n = f n (n + 1)
{-# NOINLINE apply #-}

main :: IO ()
main = do
  print x
  print (sumS (mkS 7), case mkS 3 of S a b -> a - b)
  print (apply (plus3 1) 4, map (plus3 2 3) [4, 5], zipWith3 plus3 [1, 2] [3, 4] [5, 6])
  print (sum table, big)
