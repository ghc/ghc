{-# LANGUAGE UnboxedTuples #-}
module T28287c where

-- CorePrep's maybeSaturate re-applies the SCC around the saturated call
-- ((#,#) x f).  It used mkTick, which pushed the SCC into the arguments,
-- giving the non-trivial argument (scc<foo> f), and a panic in CoreToStg.
-- See Note [mkTick breaks ANF] in GHC.CoreToStg.Prep

g :: a -> (b -> c) -> (# a, b -> c #)
g x f = ({-# SCC foo #-} (#,#) x) f
