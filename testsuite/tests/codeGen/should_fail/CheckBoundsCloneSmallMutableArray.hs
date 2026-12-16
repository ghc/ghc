{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}

module Main where

import GHC.Exts
import GHC.IO

-- The length is too large for the clone to be inlined.
main :: IO ()
main = do
    IO $ \s0 ->
      case newSmallArray# 5# () s0 of
        (# s1, marr #) ->
          case cloneSmallMutableArray# marr 1# 1000# s1 of
            (# s2, _ #) -> (# s2, () #)
