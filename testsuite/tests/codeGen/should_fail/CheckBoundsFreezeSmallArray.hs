{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

module Main where

import GHC.Exts
import GHC.IO

-- The length is a small literal, so the freeze is inlined.
main :: IO ()
main = do
    IO $ \s0 ->
      case newSmallArray# 5# () s0 of
        (# s1, marr #) ->
          case freezeSmallArray# marr 4# 2# s1 of
            (# s2, _ #) -> (# s2, () #)
