{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -fllvm #-}
module T27745LLVM where
import GHC.Exts

{-# NOINLINE mul4 #-}
mul4 :: FloatX4# -> FloatX4# -> FloatX4# -> FloatX4# -> FloatX4#
mul4 a b c d = timesFloatX4# (timesFloatX4# a b) (timesFloatX4# c d)
