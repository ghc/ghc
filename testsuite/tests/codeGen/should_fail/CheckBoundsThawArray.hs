{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

module Main where

import GHC.Exts
import GHC.IO

-- The length is too large for the thaw to be inlined.
main :: IO ()
main = do
    IO $ \s0 ->
      case newArray# 5# () s0 of
        (# s1, marr #) ->
          case unsafeFreezeArray# marr s1 of
            (# s2, arr #) ->
              case thawArray# arr 0# 1000# s2 of
                (# s3, _ #) -> (# s3, () #)
