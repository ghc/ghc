{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -fasm #-}
module T27745NCG where
import GHC.Exts

{-# NOINLINE add4 #-}
add4 :: FloatX4# -> FloatX4# -> FloatX4# -> FloatX4# -> FloatX4#
add4 a b c d = plusFloatX4# (plusFloatX4# a b) (plusFloatX4# c d)
