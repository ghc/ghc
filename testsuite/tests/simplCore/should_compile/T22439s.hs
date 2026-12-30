{-# LANGUAGE TypeFamilies #-}
module T22439s where
type family F a
type instance F Int = Int -> Int
g :: F Int -> Int
g k = k 3
{-# NOINLINE g #-}
h :: Int -> String
h = show
{-# NOINLINE h #-}
-- The argument of `g` is a bottoming lambda under a let and a cast
--      let v = h x in ((\y. error ..) |> co)  :: F Int
-- When floating it to top level we must not give the new binder arity 2,
-- because its type (Int -> F Int) has only one visible arrow; that
-- led to a Lint error.  Float-out may give the new binder a bottoming
-- signature, but it never sets its arity.
-- See (BF8) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels
-- and (DE1) in Note [exprIsDeadEnd_maybe] in GHC.Core.Opt.Arity
f :: Int -> Int
f x = g (let v = h x in \y -> error (v ++ show y))
