{-# LANGUAGE MagicHash #-}
{-# OPTIONS_GHC -mavx512f #-}

-- Calls to unknown functions with one 256-bit or one 512-bit vector argument
module T28330_A (app4, app8) where

import GHC.Exts

{-# NOINLINE app4 #-}
app4 :: (DoubleX4# -> Double) -> DoubleX4# -> Double
app4 f x = f x

{-# NOINLINE app8 #-}
app8 :: (DoubleX8# -> Double) -> DoubleX8# -> Double
app8 f x = f x
