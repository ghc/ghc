module T22439a where

data T = A | B

f :: Bool -> Bool
f b = let x :: T
          x = if b then error "a" else error "b"
      in case (case x of { A -> True; B -> False }) of
           True  -> case x of { A -> False; B -> True }
           False -> True
