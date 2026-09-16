module Main where

import Data.Typeable
import TestUtils

data Thing = Thing Char Bool

repCon :: Thing -> TypeRep
repCon t = typeOf t
--         ^

repApp :: Maybe Thing -> TypeRep
repApp m = typeOf m
--         ^

repFun :: (Thing -> Bool) -> TypeRep
repFun f = typeOf f
--         ^

repGiven :: Typeable a => a -> TypeRep
repGiven x = typeOf (Just x)
--           ^

points :: [(Int, Int)]
points =
  [ (9,12)
  , (13,12)
  , (17,12)
  , (21,14)
  ]

main :: IO ()
main = do
  (df, hf) <- readTestHie "HieTypeable.hie"
  let refmap = generateReferencesMap $ getAsts $ hie_asts hf
  mapM_ (explainEv df hf refmap) points
