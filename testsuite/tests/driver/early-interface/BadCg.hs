{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Typechecks, but its code generation fails (256-bit SIMD without -mavx, a
-- 'sorry' in StgToCmm): at -O0 the failure comes after the interface is
-- written. Same interface as BadOk1.hs at -O0.
module Bad (bad) where

import A2
import GHC.Exts

bad :: Int -> Int
bad x = case unpackFloatX8# (plusFloatX8# (broadcastFloatX8# 1.0#) (broadcastFloatX8# 2.0#)) of
  (# a, _, _, _, _, _, _, _ #) -> x + val2 + I# (float2Int# a)
