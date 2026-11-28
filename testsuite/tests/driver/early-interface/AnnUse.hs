-- The annotation runs code of A3 without Template Haskell: this module starts
-- on A3's early result and blocks on its linkable.
module AnnUse (annVal) where

import A3

annVal :: Int
annVal = val3

{-# ANN annVal (step3 2) #-}
