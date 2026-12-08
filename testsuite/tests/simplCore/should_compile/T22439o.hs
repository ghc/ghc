module T22439o where

-- See (SB6) in Note [StrictBind] in GHC.Core.Opt.Simplify.Iteration
--
-- `x` is bottom, and is used strictly.  We must not make a join point
--      join j x = ...(case x of {})...
-- because the lambda-bound `x` has no demand signature, so
-- Lint can't see that (case x of {}) is OK.

data T = A | B

f :: Bool -> Bool -> Bool -> ((Int -> Int) -> Int) -> Int
f b c d k =
  let x :: T
      x = if b then (if c then error "a1" else error "a2")
               else (if d then error "b1" else error "b2")
  in k (\z -> case x of { A -> z; B -> z+1 })
       `seq` case x of { A -> 1; B -> 2 }
