{-# OPTIONS_GHC -ddump-simpl -dsuppress-all -dsuppress-uniques #-}
module T28229b where

import T28229bA

-- We want `f` to compare the two Int# results of sgn#, without ever
-- allocating an S box.  The test greps for "(S ", "tsignum" and "teq#":
-- none appears in the good Core; see the comment in all.T.
-- See #28229, #28169, and the data constructor discussion in
-- Note [Duplicating join points] in GHC.Core.Opt.Simplify.Iteration
f :: T -> T -> Int
f c d = if tsignum c `teq` tsignum d then 1 else 2
