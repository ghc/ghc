{-# LANGUAGE MagicHash #-}

-- In the loop, y is reloaded after the call to g returns. Stack layout puts the
-- reload after the unwinding information that the block starts with.
module StackLayoutUnwindFirst (sumup) where

import GHC.Exts

{-# OPAQUE sumup #-}
sumup :: (Int# -> Int) -> Int -> Int# -> Int# -> Int# -> Int# -> Int#
sumup g y p q s n = go n 0#
  where
    go 0# acc = acc
    go i acc = case g i of
      I# r -> case y of
        I# y' -> go (i -# 1#) (acc +# r +# y' +# p +# q +# s)
