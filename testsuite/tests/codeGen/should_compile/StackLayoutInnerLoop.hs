{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- The edge into the outer loop moves Sp as deep as the inner loop's call needs
-- it (Note [Frames of loops] in GHC.Cmm.LayoutStack), and both loops' calls
-- return to that depth: otherwise each turn of the inner loop would move Sp
-- twice. The Cmm has three moves of Sp: two ahead of the outer loop and one at
-- its exit.
module StackLayoutInnerLoop (S (..), f) where

import GHC.Exts

data S = S (Array# Int) Int# Int#

{-# OPAQUE g #-}
g :: Int -> Int
g x = x

{-# OPAQUE f #-}
f :: Int -> [S] -> Int# -> Int#
f b ss0 acc0 = outer ss0 acc0
  where
    outer [] acc = acc
    outer (S arr n i0 : ss) acc = case b of
      I# _ ->
        let inner i a | isTrue# (i >=# n) = outer ss a
                      | otherwise = case indexArray# arr i of
                          (# x #) -> case g x of I# y -> inner (i +# 1#) y
        in inner i0 acc
