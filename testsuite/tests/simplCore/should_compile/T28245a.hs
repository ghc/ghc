-- Core Lint used to reject this (#28245):
--    Bottoming function f has arity 2 but demand signature <..>b
--
-- `h2` calls its argument exactly once, so demand analysis sees that (f x)
-- diverges, and gives `f` a bottoming signature of depth 1.  But arity
-- analysis does not see the divergence of an argument of a strict function,
-- so with the call demand from (h f) the Simplifier used to eta-expand `f`
-- to arity 2.  Now `tryEtaExpandRhs` never gives `f` an arity greater than the
-- depth of its bottoming signature, so `f` keeps arity 1.  See (IDA1) in
-- Note [idArity varies independently of dmdTypeDepth] in GHC.Core.Opt.Arity.

module T28245a where

h :: (Int -> Int -> Int) -> Int
h k = k 1 2
{-# NOINLINE h #-}

h2 :: (Int -> r) -> r
h2 k = k 3
{-# NOINLINE h2 #-}

g :: Int -> Int
g n = h f + h f
  where
    {-# NOINLINE f #-}
    f :: Int -> Int -> Int
    f x = h2 (\y -> error (show (x + y + n)))
