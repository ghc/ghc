{-# LANGUAGE MagicHash #-}

-- A byte read at a negative index plus a large constant. On wasm32 the constant
-- must not become the static offset of the load, which is added without
-- wrapping to an address below zero (lower_CmmExpr_Ptr in
-- GHC.CmmToAsm.Wasm.FromCmm).
module Main (main) where

import Data.Array.Byte
import GHC.Exts
import GHC.Word

{-# OPAQUE at #-}
at :: ByteArray -> Int -> Word8
at (ByteArray a) (I# i) = W8# (indexWord8Array# a (i +# 0x3fffffff#))

main :: IO ()
main = print (at (fromList [7, 42]) (1 - 0x3fffffff))
