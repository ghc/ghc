{-# LANGUAGE TypeFamilies #-}

-- `f` should have arity 1, not 2.
--
-- The RHS of the local function `g` has ArityType \(C?)(X?).⊥: `woo` diverges
-- when applied to two arguments.  But the type of `g` has only one visible
-- arrow (the other is hidden by the type family `F`), so `g` has arity 1,
-- and (g q) evaluates (expensive q q) and returns a function, without
-- diverging.
--
-- The `Let` equation of `arityType` puts the untrimmed ArityType of `g` in
-- the environment; see (ATNR1) in Note [arityType for non-recursive
-- let-bindings] in GHC.Core.Opt.Arity.  So `arityTypeAppIsCheap` must take
-- account of the cost flags, and not just say "a dead end, so cheap".  If it
-- said that (g q) was cheap, `f` would get arity 2, and
--     let h = f 3 in h 1 + h 2
-- would compute (expensive 3 3) twice.

module T28300g where

type family F a
type instance F Int = Int -> Int

expensive :: Int -> Int -> Int
expensive m n = m * n
{-# NOINLINE expensive #-}

woo :: Int -> Int -> a
woo v y = error (show (v, y))
{-# NOINLINE woo #-}

f :: Int -> Int -> Int
f q = let {-# NOINLINE g #-}
          g :: Int -> F Int
          g x = case expensive q x of
                  0 -> woo 0
                  v -> woo v
      in g q `seq` \z -> g z `seq` z + 1
         -- The second use of `g`, under the lambda, stops `g` becoming a
         -- join point, with the `seq` pushed into its RHS
