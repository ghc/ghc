{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

-- Test that -fcheck-prim-bounds reports a negative length as a signed number
-- (e.g. -1, not a huge unsigned word).

module Main where

import GHC.Exts
import GHC.IO

main :: IO ()
main = print =<< IO (\s0 ->
  case newByteArray# 4# s0 of
    (# s1, a_marr #) -> case newByteArray# 4# s1 of
      (# s2, b_marr #) -> case unsafeFreezeByteArray# a_marr s2 of
        (# s3, a_arr #) -> case unsafeFreezeByteArray# b_marr s3 of
          (# s4, b_arr #) -> case compareByteArrays# a_arr 2# b_arr 3# (-1#) of
            r -> (# s4, I# r #))
