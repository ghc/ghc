module T22439u where

-- `x` is not visibly bottom: its scrutinee diverges, but only
-- in the branches of the inner case.  If arity analysis gives `x` a
-- bottoming signature, we get an empty case (case x of {}), and then
-- inlining `x` gives a Lint warning about an empty case whose
-- scrutinee is not visibly bottom.

data T = A | B

g :: Int -> T
g n = if n > 0 then A else B
{-# NOINLINE g #-}

f :: Bool -> Bool
f b = let x :: T
          x = case (if b then error "a" else error "b") of
                A -> g 1
                B -> g 2
      in case (case x of { A -> True; B -> False }) of
           True  -> case x of { A -> False; B -> True }
           False -> True
