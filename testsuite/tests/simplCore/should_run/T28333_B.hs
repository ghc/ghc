{-# LANGUAGE MagicHash, UnboxedTuples #-}
{-# OPTIONS_GHC -fno-strictness -fno-do-lambda-eta-expansion #-}
module T28333_B where

import GHC.Exts
import T28333_A( precise )

-- Like T28333_A, but also with `-fno-do-lambda-eta-expansion`, so
-- that the two alternatives of the case in `f6` keep different
-- numbers of lambdas

-- One alternative throws a precise exception and has no lambdas;
-- the other has a lambda and then diverges.
-- See Note [Combining case branches: andWithTail] in GHC.Core.Opt.Arity
f6 :: Bool -> State# RealWorld -> Int -> (# State# RealWorld, Int #)
f6 b s = case b of
           True  -> case raiseIO# (precise "f6") s of (# _, r #) -> r
           False -> \n -> error ("f6: imprecise" ++ show n)
{-# NOINLINE f6 #-}
