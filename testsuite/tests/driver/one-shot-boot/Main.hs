module Main where

import M

main :: IO ()
main = do
  print (onlyInM :: Int)
  print (MkT 1)
