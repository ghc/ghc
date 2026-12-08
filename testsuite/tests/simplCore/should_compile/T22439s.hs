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
-- led to a Lint error.  See Note [Arity trimming] in GHC.Core.Opt.Arity
f :: Int -> Int
f x = g (let v = h x in \y -> error (v ++ show y))
