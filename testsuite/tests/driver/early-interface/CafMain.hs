-- Uses CafA and CafB with major collections while their CAFs are live and
-- after their last use (early-caf-gc).
module Main (main) where

import CafA
import CafB
import System.Mem (performMajorGC)

main :: IO ()
main = do
  print (useB 100)
  performMajorGC
  print (sum (map useB [1 .. 50]))
  performMajorGC
  print (lookupA 12345, sum bTable)
  performMajorGC
  print (plainB 20)
  -- Allocate after the CAFs' last use, so they can be collected.
  print (length (show [1 .. 50000 :: Int]))
  performMajorGC
  print (sum (map plainB [1 .. 1000]))
