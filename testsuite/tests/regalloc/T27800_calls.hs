{-# LANGUAGE MagicHash #-}
module T27800_calls where
import GHC.Exts

data T = N ByteArray# Int# T T | L

-- | The value at the least key not below the given one. Each iteration calls
-- memcmp, a C function, and evaluates a subtree, whose return continuation
-- enters the loop. Allocated before the loop, the continuation chose the
-- registers of the loop's head, and the other edges of the loop ran fixup moves
-- (#27800): AArch64, RV64 and LA64 had 13 moves between registers at joins. The
-- test allows five.
lookupGE :: ByteArray# -> Int# -> T -> Int#
lookupGE _ _ L = -1#
lookupGE k n (N b v l r) = case compareByteArrays# k 0# b 0# n of
  0# -> v
  c | isTrue# (c <# 0#) -> go k n b v l
    | True              -> lookupGE k n r
  where
    go _ _ _  v' L = v'
    go k' n' b' v' (N b2 v2 l2 r2) = case compareByteArrays# k' 0# b2 0# n' of
      0# -> v2
      c | isTrue# (c <# 0#) -> go k' n' b2 v2 l2
        | True              -> go k' n' b' v' r2
