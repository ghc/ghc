module T22439h where
data T = A | B
newtype N = MkN T

f :: (Bool, Bool) -> Bool
f c = let x :: N
          x = case c of (p, _) -> MkN (if p then error "a" else error "b")
      in case (case x of { MkN A -> True; MkN B -> False }) of
           True  -> case x of { MkN A -> False; MkN B -> True }
           False -> True
