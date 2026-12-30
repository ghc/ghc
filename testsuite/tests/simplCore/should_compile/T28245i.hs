{-# LANGUAGE TypeFamilies #-}
module T28245i where

-- Just like T22439s, but compiled with -fno-cpr-anal.
--
-- Float-out floats the argument of `g` to top level as
--      lvl = \x. let v = h x in ((\y. error ..) |> co)  :: Int -> F Int
-- and `annotateDeadEnd` gives `lvl` bottoming demand and CPR signatures of
-- depth 2.  But `lvl` has arity 1, because its type has only one visible
-- arrow.  With -fno-cpr-anal, CPR analysis does not overwrite that CPR
-- signature, so it reaches worker/wrapper, where it used to trip the
-- assertion in `splitFun` that the arity of the CPR signature is the
-- same as the `idArity`.

type family F a
type instance F Int = Int -> Int

g :: F Int -> Int
g k = k 3
{-# NOINLINE g #-}

h :: Int -> String
h = show
{-# NOINLINE h #-}

f :: Int -> Int
f x = g (let v = h x in \y -> error (v ++ show y))
