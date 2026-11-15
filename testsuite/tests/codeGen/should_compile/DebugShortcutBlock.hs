{-# LANGUAGE MagicHash #-}

-- The block of the alternative 0# only jumps to the loop, so shortcutting
-- removes it. The debug information of the loop is nested in that of the
-- block and must stay.
module DebugShortcutBlock (f) where

import GHC.Exts

{-# OPAQUE g #-}
g :: Int# -> [Int]
g x = [I# x]

{-# OPAQUE f #-}
f :: Int# -> Int# -> Addr# -> [Int]
f n y p = case n of
  0# -> let go i = case indexIntOffAddr# p i of
              0# -> go (i +# 1#)
              1# -> go (i *# 3#)
              2# -> go (i -# 7#)
              3# -> I# (i +# 5#) : map (\(I# z) -> I# (z *# i)) [I# i]
              _  -> g i
        in go y
  1# -> g y
  2# -> g n
  _  -> []
