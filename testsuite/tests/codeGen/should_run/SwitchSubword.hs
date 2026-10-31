{-# LANGUAGE MagicHash, ExtendedLiterals #-}

-- A Word8 and a Word16 are read after a jump by a table that starts at 0, whose
-- index must not be scaled in their registers. With fewer than six alternatives
-- there is no table. Switching on w, not on the same bits as an Int8,
-- would put literals for w into the alternatives.
module Main (main) where

import GHC.Exts

{-# OPAQUE f8 #-}
f8 :: Word8# -> Word
f8 w = case word8ToInt8# w of
  0#Int8 -> tag 1## (word8ToWord# w)
  1#Int8 -> tag 2## (word8ToWord# w)
  2#Int8 -> tag 3## (word8ToWord# w)
  4#Int8 -> tag 4## (word8ToWord# w)
  5#Int8 -> tag 5## (word8ToWord# w)
  6#Int8 -> tag 6## (word8ToWord# w)
  _      -> tag 0## (word8ToWord# w)

{-# OPAQUE f16 #-}
f16 :: Word16# -> Word
f16 w = case word16ToInt16# w of
  1#Int16 -> tag 1## (word16ToWord# w)
  2#Int16 -> tag 2## (word16ToWord# w)
  3#Int16 -> tag 3## (word16ToWord# w)
  5#Int16 -> tag 4## (word16ToWord# w)
  6#Int16 -> tag 5## (word16ToWord# w)
  7#Int16 -> tag 6## (word16ToWord# w)
  _       -> tag 0## (word16ToWord# w)

-- The table starts at -3, which is subtracted before the index is widened
-- (Note [Sub-word subtlety during jump-table indexing]).
{-# OPAQUE g8 #-}
g8 :: Int8# -> Word
g8 i = case i of
  -3#Int8 -> 1
  -2#Int8 -> 2
  -1#Int8 -> 3
  0#Int8  -> 4
  1#Int8  -> 5
  2#Int8  -> 6
  _       -> 0

tag :: Word# -> Word# -> Word
tag t w = W# ((t `timesWord#` 1000##) `plusWord#` w)

main :: IO ()
main = do
  print [f8 (wordToWord8# i) | W# i <- [0 .. 7]]
  print [f16 (wordToWord16# i) | W# i <- [0 .. 8]]
  print [g8 (intToInt8# i) | I# i <- [-4 .. 3]]
