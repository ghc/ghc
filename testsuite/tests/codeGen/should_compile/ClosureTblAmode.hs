{-# LANGUAGE MagicHash #-}
module ClosureTblAmode (toBool, from7) where

import GHC.Exts

-- Both tables are indexed by an operand scaled by 8, and nothing is subtracted
-- from the index first.

-- An entry of a closure table, I64[(i << 3) + lbl] in the Cmm
toBool :: Int -> Bool
toBool (I# i) = tagToEnum# i

-- A jump through a table whose index is i - 7: the 7 goes into the address
from7 :: Int# -> Int#
from7 i = case i of
  7# -> 3#; 8# -> 1#; 9# -> 4#; 10# -> 1#; 11# -> 5#; 12# -> 9#; 13# -> 2#
  _  -> 6#
