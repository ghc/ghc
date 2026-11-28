{-# LANGUAGE MagicHash, UnboxedTuples #-}
{-# OPTIONS_GHC -mavx2 #-}
-- Typechecks, but the native code generator cannot compile it (a 256-bit
-- integer vector multiplication, a 'sorry' in the x86 NCG): the failure
-- comes after the Cmm pipeline, so after the interface is written at -O too.
module Bad (bad) where

import A2
import GHC.Exts

bad :: Int -> Int
bad (I# x) = case unpackInt64X4# (timesInt64X4# (broadcastInt64X4# (intToInt64# x)) (broadcastInt64X4# (intToInt64# 2#))) of
  (# a, _, _, _ #) -> I# (int64ToInt# a) + val2
{-# NOINLINE bad #-}
