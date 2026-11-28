module Main (main) where

import DataLib

main :: IO ()
main = do
  print (map area [Circle 1, Rect 2 3, Tri 3 4 5])
  print (map eval [build 5, build 10], build 2)
  print [minBound .. maxBound :: Op]
