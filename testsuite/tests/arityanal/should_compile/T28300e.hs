module T28300e where

-- With -fhpc, the body of f is wrapped in an HPC tick.  Demand analysis
-- looked through the tick and gave f a bottoming signature <B>b, but
-- arity analysis did not, so the call demand from h made it eta-expand
-- f to arity 2, and Core Lint complained that the bottoming signature
-- was shallower than the arity (#28300).
--
-- Nowadays `tryEtaExpandRhs` would not give f an arity greater than the depth
-- of its bottoming signature (see `cap_arity`), so Lint would not complain
-- even if arity analysis missed the divergence.  We check that `f` keeps
-- arity 1 and signature <B>b.  See (EBF2) in
-- Note [Eta expansion of bottoming functions] in GHC.Core.Opt.Arity.

h :: (Int -> Int -> Int) -> Int
h k = k 1 2
{-# NOINLINE h #-}

g :: Int -> Int
g n = h f + h f
  where
    {-# NOINLINE f #-}
    f :: Int -> Int -> Int
    f x = error "boom"

g2 :: Int -> Int
g2 n = h f + h f
  where
    {-# NOINLINE f #-}
    f :: Int -> Int -> Int
    f x = error (show (x + n))
