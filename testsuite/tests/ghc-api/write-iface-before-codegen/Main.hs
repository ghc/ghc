module Main (main) where

import A

main :: IO ()
main = do
  print (uTag U2)
  print (f 1)
  print (length caf)
  putStrLn msg
  print [Circle 1, Rect 2 3]
