{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedFFITypes #-}

-- The Double# x of f and some Float#s of g have a stack slot on both paths to
-- a join. The register allocator took them for vectors on one of the two, where
-- they got a second, wider slot, and it panicked at the join (#27638).
module Main where

import Foreign.Marshal.Array (newArray)
import GHC.Exts

foreign import ccall unsafe "fabs" c_fabs :: Double# -> Double#

-- The broadcast wrote the vector into the register of x. The other arm uses x
-- after the call, so that at the join x is in a register and in its slot.
f :: Int# -> Double# -> Double#
f b x =
  let !y = c_fabs x
      !r = case b of
             1# -> y +## x
             _  -> case unpackDoubleX2# (broadcastDoubleX2# x) of
                     (# u, _ #) -> c_fabs u
  in r *## x
{-# NOINLINE f #-}

-- With -O the extractions of the second arm gave the Float#s the format
-- of the vector. More of them are live at the join than x86 has registers for.
g :: Int# -> Addr# -> Float#
g b p = case b of
    1# -> j (s 0#) (s 1#) (s 2#) (s 3#) (s 4#) (s 5#) (s 6#) (s 7#) (s 8#)
            (s 9#) (s 10#) (s 11#) (s 12#) (s 13#) (s 14#) (s 15#) (s 16#)
            (s 17#) (s 18#) (s 19#)
    _  -> j (v 0#) (v 1#) (v 2#) (v 3#) (v 4#) (v 5#) (v 6#) (v 7#) (v 8#)
            (v 9#) (v 10#) (v 11#) (v 12#) (v 13#) (v 14#) (v 15#) (v 16#)
            (v 17#) (v 18#) (v 19#)
  where
    s i = indexFloatOffAddr# p i
    v i = case unpackFloatX4# (indexFloatX4OffAddr# p i) of
            (# _, x, _, _ #) -> x
    {-# INLINE v #-}
    j x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9
      = x0 .+ x1 .+ x2 .+ x3 .+ x4 .+ x5 .+ x6 .+ x7 .+ x8 .+ x9
        .+ y0 .+ y1 .+ y2 .+ y3 .+ y4 .+ y5 .+ y6 .+ y7 .+ y8 .+ y9
        .+ s 100#
    {-# NOINLINE j #-}
    infixl 6 .+
    (.+) = plusFloat#
{-# NOINLINE g #-}

main :: IO ()
main = do
  Ptr p <- newArray [0 .. 100 :: Float]
  print (D# (f 0# (negateDouble# 1.5##)), D# (f 1# 2.5##))
  print (F# (g 0# p), F# (g 1# p))
