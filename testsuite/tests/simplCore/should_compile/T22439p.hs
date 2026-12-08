module T22439p where

-- See (BF5) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels
--
-- `fail` is a bottoming function, and the first float-out pass lambda-lifts
-- it to a top-level `poly_fail`, abstracted over `x`.  The calls
--        fail "a"   and   fail "b"
-- are bottoming expressions, so we want to float them to top level too,
-- abstracting over `x`:
--        lvl = \x -> poly_fail x "a"
-- (BF5) says "don't abstract over a dead-end Id", but that must not stop
-- us: we substitute (poly_fail x) for `fail`, and we abstract over `x`,
-- not over `fail`.
--
-- The test checks that no `let` is left behind by float-out.

f :: Int -> (Int -> Int) -> [Int] -> [Int]
f x k zs = let fail :: String -> Int
               fail y = error (show x ++ y)
               {-# NOINLINE fail #-}
           in map (\z -> case z of { 0 -> fail "a"; 1 -> fail "b"; _ -> k z }) zs
