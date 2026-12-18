module BottomFromInnerLambda where

expensive :: Int -> Int
expensive 0 = 0
expensive n = expensive n
{-# NOINLINE expensive #-}

-- f gets arity 2 and a bottoming signature, even though eta-expanding
-- over (expensive x) may duplicate work: every call that does the
-- work is certain to diverge.
-- See Note [Eta expansion of bottoming functions] in GHC.Core.Opt.Arity.
f :: Int -> Int -> Int
f x = expensive x `seq` (\y -> error (show y))
