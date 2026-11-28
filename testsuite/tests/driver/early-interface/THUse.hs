{-# LANGUAGE TemplateHaskell #-}
-- A splice runs code of A4: this module must wait for A4's final result.
module THUse (thVal) where

import Language.Haskell.TH.Syntax (lift)
import A4

thVal :: Int
thVal = $(lift (step4 3))
