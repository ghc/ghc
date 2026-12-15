-- #28300, items 3 and 4.  f1 and f2 differ only in that `woo` is inlined in f1.
-- Both should get arity 3 and a bottoming demand signature.
--
-- arityType gives f2 three lambdas ending in a dead end, but the third is
-- marked expensive, because (h x) is not cheap.  safeArityType used to trim at
-- that point, giving arity 2 and no divergence, so f2 got a weaker signature
-- than f1.  Now we don't trim a dead-ending arity type;
-- Note [Eta expansion of bottoming functions] GHC.Core.Opt.Arity.
--
-- With full laziness, (woo (h x)) floats to top level as a bottoming
-- expression, which hid the problem; hence -fno-full-laziness.
module T28300 where

f1 :: (t -> String) -> t -> String -> a
f1 h x = let y = h x in
         \q -> error (y++q)

f2 :: (t -> String) -> t -> String -> a
f2 h x = let y = h x in
         woo y

woo :: String -> String -> a
woo y q = error (y++q)
{-# NOINLINE woo #-}
