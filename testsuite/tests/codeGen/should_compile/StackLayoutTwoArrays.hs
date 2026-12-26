{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StackLayoutTwoArrays (eqFrom) where

import GHC.Exts

-- The loop compares two arrays of boxed values, so it has two tag tests.  The
-- continuation of each reloads what the code after the other one reads.  Stack
-- layout splits the continuations (Note [Tagged path skips the reloads] in
-- GHC.Cmm.LayoutStack), so the tagged paths skip these reloads.  The test
-- checks the assembly for the label that the second tag test jumps to, followed
-- at once by the comparison with the second element's field.  With the
-- continuations not split, every iteration would store and reload the loop's
-- variables.
eqFrom :: [a] -> Int# -> Array# Double -> Array# Double -> Int#
eqFrom xs n a b = case xs of
  []    -> go 0#
  _ : t -> case t of
    []    -> go 1#
    _ : _ -> go 2#
  where
    go i = case i >=# n of
      1# -> 1#
      _  -> case indexArray# a i of
        (# D# x #) -> case indexArray# b i of
          (# D# y #) -> case x ==## y of
            1# -> go (i +# 1#)
            _  -> 0#
    {-# NOINLINE go #-}
