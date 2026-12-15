{-# LANGUAGE TypeFamilies, BangPatterns #-}

-- `f` should have arity 1, not 2.
--
-- The RHS of `f` is  \x. case expensive x of v -> (woo v |> co)
-- and `woo` diverges when applied to three arguments, so `arityType` gives
-- \(C?)(X?)(C?).⊥.  But the type of `f` has only two visible arrows, because
-- the third is hidden by the type family `F`.  So (f x b) does not diverge:
-- it is a partial application of `woo`.
--
-- `safeArityType` does not trim the expensive lambdas of a dead end, because
-- every call that repeats the work diverges.  But that is true only if the
-- dead end survives trimming to the typeArity.  If we exempted the dead end
-- first, and trimmed to the typeArity afterwards, we would get \(C?)(X?).T,
-- arity 2, and (map (f 7) bs) would recompute (expensive 7) for each
-- element of `bs`.
-- See (EBF3) in Note [Eta expansion of bottoming functions] in GHC.Core.Opt.Arity

module T28300f where

type family F a
type instance F Int = Int -> Int

expensive :: Int -> Int
expensive n = n * 3
{-# NOINLINE expensive #-}

woo :: Int -> Bool -> Int -> Int
woo v b y = error (show (v, b, y))
{-# NOINLINE woo #-}

f :: Int -> Bool -> F Int
f x = case expensive x of !v -> woo v
