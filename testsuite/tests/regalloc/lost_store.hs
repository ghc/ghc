{-# LANGUAGE GHCForeignImportPrim, MagicHash, UnliftedFFITypes #-}
module Main (main) where

import GHC.Exts

foreign import prim "lost_store"
  lostStore# :: Word# -> Word# -> Word# -> Word# -> Word#

-- the last argument differs, so that a slot not written shows
main :: IO ()
main = do
  print (W# (lostStore# 11## 5## 7## 90##))
  print (W# (lostStore# 1## 5## 7## 40##))
