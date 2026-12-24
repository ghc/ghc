{-# LANGUAGE PatternSynonyms #-}

-- | Register classes for architectures which don't have separate registers
-- for scalar floating-point values separate from vector registers.
module GHC.Platform.Reg.Class.Unified
  ( RegClass ( RcInteger, RcFloatOrVector )
  , allRegClasses
  )

where

import GHC.Platform.Reg.Class ( RegClass(..) )

pattern RcInteger, RcFloatOrVector :: RegClass
pattern RcInteger       = RegClass 0
pattern RcFloatOrVector = RegClass 1
{-# COMPLETE RcInteger, RcFloatOrVector #-}

allRegClasses :: [RegClass]
allRegClasses = [RcInteger, RcFloatOrVector]
