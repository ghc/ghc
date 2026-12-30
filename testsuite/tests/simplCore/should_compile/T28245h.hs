module T28245h (f) where

-- `err` has signature <L><L>b, but arity 1 because of -fpedantic-bottoms.
-- So the local binding `b = err x` has arity 0; but `exprIsDeadEnd_maybe`
-- sees that it diverges when applied to one argument, so the Simplifier
-- gives it the bottoming signature <L>b, whose depth exceeds its arity.
-- See Note [idArity varies independently of dmdTypeDepth] in GHC.Core.Opt.Arity.
--
-- Worker/wrapper must treat `b` as a thunk, not as a function: it used to
-- do the latter, because the signature has an argument, and that led to an
-- assertion failure "wrong wrapper arity" in mkWwBodies.  See `is_fun` in
-- GHC.Core.Opt.WorkWrap.tryWW.
--
-- -fno-full-laziness keeps `b` local until worker/wrapper runs.

h :: Int -> String
h = show
{-# NOINLINE h #-}

g :: (Int -> Int) -> Int
g k = k 3
{-# NOINLINE g #-}

err :: Int -> Int -> Int
err x = let v = h x in \y -> error (v ++ show y)
{-# NOINLINE err #-}

f :: Int -> Int
f x = let b = err x in g b + g b
