{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- Each function has a join point with more variables than x86 has registers
-- for. One arm gives them values of their type. The other coerces vectors to
-- Double#s in f, and Double#s to vectors in g, which is ill-typed and has to
-- compile all the same. The lower half of a vector is then the Double#. Both
-- arms store the variables in stack slots, which must not be too small for
-- either (#27638).
module Main where

import Foreign.Marshal.Array (newArray)
import GHC.Exts

f :: Int# -> Addr# -> Double#
f b p = case b of
    1# -> j (d 0#) (d 1#) (d 2#) (d 3#) (d 4#) (d 5#) (d 6#) (d 7#) (d 8#)
            (d 9#) (d 10#) (d 11#) (d 12#) (d 13#) (d 14#) (d 15#) (d 16#)
            (d 17#) (d 18#) (d 19#)
    _  -> j (v 0#) (v 1#) (v 2#) (v 3#) (v 4#) (v 5#) (v 6#) (v 7#) (v 8#)
            (v 9#) (v 10#) (v 11#) (v 12#) (v 13#) (v 14#) (v 15#) (v 16#)
            (v 17#) (v 18#) (v 19#)
  where
    d i = indexDoubleOffAddr# p i
    v i = unsafeCoerce# (indexDoubleX2OffAddr# p i) :: Double#
    j x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9
      = x0 .+ x1 .+ x2 .+ x3 .+ x4 .+ x5 .+ x6 .+ x7 .+ x8 .+ x9
        .+ y0 .+ y1 .+ y2 .+ y3 .+ y4 .+ y5 .+ y6 .+ y7 .+ y8 .+ y9
        .+ d 40#
    {-# NOINLINE j #-}
    infixl 6 .+
    (.+) = (+##)
{-# NOINLINE f #-}

g :: Int# -> Addr# -> Double#
g b p = case b of
    1# -> j (d 0#) (d 1#) (d 2#) (d 3#) (d 4#) (d 5#) (d 6#) (d 7#) (d 8#)
            (d 9#) (d 10#) (d 11#) (d 12#) (d 13#) (d 14#) (d 15#) (d 16#)
            (d 17#) (d 18#) (d 19#)
    _  -> j (v 0#) (v 1#) (v 2#) (v 3#) (v 4#) (v 5#) (v 6#) (v 7#) (v 8#)
            (v 9#) (v 10#) (v 11#) (v 12#) (v 13#) (v 14#) (v 15#) (v 16#)
            (v 17#) (v 18#) (v 19#)
  where
    d i = unsafeCoerce# (indexDoubleOffAddr# p i) :: DoubleX2#
    v i = indexDoubleX2OffAddr# p i
    j x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9
      = case unpackDoubleX2#
               (x0 .+ x1 .+ x2 .+ x3 .+ x4 .+ x5 .+ x6 .+ x7 .+ x8 .+ x9
                .+ y0 .+ y1 .+ y2 .+ y3 .+ y4 .+ y5 .+ y6 .+ y7 .+ y8 .+ y9
                .+ v 20#) of
          (# x, y #) -> case b of { 1# -> x; _ -> x *## y }
    {-# NOINLINE j #-}
    infixl 6 .+
    (.+) = plusDoubleX2#
{-# NOINLINE g #-}

main :: IO ()
main = do
  Ptr p <- newArray [0 .. 100 :: Double]
  print (D# (f 0# p), D# (f 1# p))
  print (D# (g 0# p), D# (g 1# p))
