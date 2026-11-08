{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- Words read from an array before a call that writes there are not read again
-- after the call (Note [Fields loaded again after a call] in
-- GHC.Cmm.LayoutStack), neither at a multiple of the word size nor elsewhere.
module Main (main) where

import GHC.Exts
import GHC.IO

data Bytes = Bytes (MutableByteArray# RealWorld)

{-# OPAQUE diff #-}
diff :: Bytes -> IO (Word, Word)
diff b@(Bytes a) = IO $ \s0 -> case readWordArray# a 1# s0 of { (# s1, x #) ->
  case readWord8ArrayAsWord# a 1# s1 of { (# s2, y #) ->
  case unIO (fill b 2) s2 of { (# s3, _ #) ->
  case readWordArray# a 1# s3 of { (# s4, z #) ->
  (# s4, (W# (z `minusWord#` x), W# (z `minusWord#` y)) #) }}}}

{-# OPAQUE fill #-}
fill :: Bytes -> Int -> IO ()
fill (Bytes a) (I# n) = IO $ \s -> (# setByteArray# a 0# 16# n s, () #)

main :: IO ()
main = do
  b <- IO $ \s -> case newByteArray# 16# s of (# t, a #) -> (# t, Bytes a #)
  fill b 1
  diff b >>= print
