{-# LANGUAGE MagicHash #-}

-- Every broadcast here loads a double into a register of its own and then
-- writes both lanes of it. The register is not live before the load, though
-- the load has the format of one lane and both are read later: a few registers
-- do, and none is spilled.
module BroadcastLoop where

import GHC.Exts

loop :: Int# -> Addr# -> DoubleX2# -> DoubleX2#
loop 0# _ v = v
loop i p v = loop (i -# 1#) p
  (s 0# (s 1# (s 2# (s 3# (s 4# (s 5# (s 6# (s 7# (s 8#
  (s 9# (s 10# (s 11# (s 12# (s 13# (s 14# (s 15# (s 16# (s 17# v))))))))))))))))))
  where
    s :: Int# -> DoubleX2# -> DoubleX2#
    s k w = case plusDoubleX2# w (broadcastDoubleX2# (indexDoubleOffAddr# p (i +# k))) of
      x -> timesDoubleX2# x x
    {-# INLINE s #-}
{-# NOINLINE loop #-}
