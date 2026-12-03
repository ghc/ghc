{-# LANGUAGE TemplateHaskell #-}
module FixedBCB where

import Language.Haskell.TH.Syntax (lift)
import FixedBCA

-- Running this splice needs a linkable for FixedBCA.
valueB :: Int
valueB = $(lift valueA)
