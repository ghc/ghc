{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StackLayoutEmptyRow (sumRows) where

import GHC.Exts

-- The loop over the rows can pass an empty row without entering the loop over
-- the elements, and this way round reads no element, so nor does it read arr.
-- It is no loop inside the elements' loop, so the code after an element's tag
-- test takes arr in its register (Note [Tagged path skips the reloads] in
-- GHC.Cmm.LayoutStack), and only the continuation of the element's evaluation
-- loads arr from the frame.  The test looks for that load, among the
-- continuation's others, all ahead of its jump.  Before, each element, evaluated
-- or not, loaded arr again after the jump.  The call of half gives arr its slot
-- ahead of the loops.
half :: Int# -> Int#
half i = uncheckedIShiftRL# i 1#
{-# NOINLINE half #-}

sumRows :: Array# Double -> Int# -> Int# -> Int# -> Double#
sumRows arr n step m = case half m of m2 -> rows 0.0## m2 0#
  where
    rows acc 0# _ = acc
    rows acc j o = row acc n o
      where
        row a 0# _ = rows a (j -# 1#) (o +# step)
        row a i p = case indexArray# arr p of
          (# D# x #) -> row (a +## x) (i -# 1#) (p +# 1#)
