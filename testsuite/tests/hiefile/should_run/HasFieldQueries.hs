{-# LANGUAGE OverloadedRecordDot #-}
module Main where

import TestUtils
import GHC.Records

data Thing = Thing {field1 :: Char, field2 :: Bool}
  deriving (Show, Eq)

foo :: Thing -> String
foo t = show t.field1
--              ^ this is the point

testing2 (x :: Thing) = x.field1
--                      ^ this is the point
--                        ^ this is the point

data NestedThing = NestedThing { nested1 :: Thing }

nestedSig :: NestedThing -> Char
nestedSig n = n.nested1.field1
--              ^ this is the point
--                      ^ this is the point

nestedNoSig n = n.nested1.field2 :: Bool
--                 ^ this is the point
--                         ^ this is the point


withConstraint :: HasField "field1" x Char => x -> Char
withConstraint x = x.field1
--                   ^ this is the point

prefix :: Thing -> Char
prefix x = (.field1) x
--           ^ this is the point

prefixNested :: NestedThing -> Char
prefixNested x = (.nested1.field1) x
--                  ^ this is the point
--                           ^ this is the point


points =
  [ (11,17)
  , (14,25)
  , (14,27)
  , (21,17)
  , (21,25)
  , (25,20)
  , (25,28)
  , (31,22)
  , (35,14)
  , (39,21)
  , (39,30)
  ]

main = do
  (df, hf) <- readTestHie "HasFieldQueries.hie"
  let refmap = generateReferencesMap $ getAsts $ hie_asts hf

  traverse (explainEv df hf refmap) points
  return ()
