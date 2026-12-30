module T22439u where

-- `x` is not visibly bottom: its scrutinee diverges, but only
-- in the branches of the inner case.  If the Simplifier gave `x` a
-- bottoming signature before demand analysis (i.e. if `exprIsDeadEnd_maybe`
-- looked into those branches), we'd get an empty case (case x of {}), and
-- then inlining `x` would give a Lint warning about an empty case whose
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
