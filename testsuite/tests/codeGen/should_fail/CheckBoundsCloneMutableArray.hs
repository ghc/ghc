{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

module Main where

import GHC.Exts
import GHC.IO

-- The length is a small literal, so the clone is inlined.
main :: IO ()
main = do
    IO $ \s0 ->
      case newArray# 5# () s0 of
        (# s1, marr #) ->
          case cloneMutableArray# marr 3# 3# s1 of
            (# s2, _ #) -> (# s2, () #)
