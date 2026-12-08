module T22439d where

data T = A | B
newtype N = MkN T

f :: Bool -> Bool
f b = let x :: N
          x = if b then error "a" else error "b"
      in case (case x of { MkN A -> True; MkN B -> False }) of
           True  -> case x of { MkN A -> False; MkN B -> True }
           False -> True
