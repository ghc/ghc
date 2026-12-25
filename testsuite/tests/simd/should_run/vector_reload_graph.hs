{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedFFITypes #-}

-- After the call v is reloaded for its lowest lane, at 8 bytes. The graph
-- allocator then left out the reload of v for the other lane.
module Main where

import GHC.Exts

foreign import ccall unsafe "fabs" c_fabs :: Double# -> Double#

f :: DoubleX2# -> Double# -> Double#
f v x =
  let !y = c_fabs x
  in case unpackDoubleX2# v of (# a, b #) -> (a +## b) *## y
{-# NOINLINE f #-}

main :: IO ()
main = print (D# (f (packDoubleX2# (# 1.0##, 2.0## #)) 3.0##))
