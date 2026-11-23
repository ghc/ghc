{-# LANGUAGE CPP #-}

module GHC.Platform.HostCpuFeatures
  ( hostX86CpuFeatures
  ) where

import GHC.Prelude

import GHC.Data.EnumSet (EnumSet)
import GHC.Platform.CpuFeatures (CpuFeature(..))

-- The RTS has rts_x86CpuFeatures from GHC 10.1 on, and a stage1 compiler runs
-- on the RTS of its boot compiler. The JavaScript RTS lacks the function.
#if MIN_VERSION_GLASGOW_HASKELL(10,1,0,0) && !defined(javascript_HOST_ARCH)

import qualified GHC.Data.EnumSet as EnumSet

import Data.Word (Word64)

#include "rts/X86CpuFeatures.h"

#define GHC_X86_FEATURE_CONS(feat, cond) feat :

-- | The features of the table in @rts/X86CpuFeatures.h@, in row order.
probedX86CpuFeatures :: [CpuFeature]
probedX86CpuFeatures = RTS_X86_CPU_FEATURES(GHC_X86_FEATURE_CONS) []

-- | The host's x86 CPU features, or 'Nothing' if the RTS that GHC runs on
-- cannot report them.
hostX86CpuFeatures :: Maybe (EnumSet CpuFeature)
hostX86CpuFeatures = Just $ EnumSet.fromList
  [ feat
  | (bit, feat) <- zip [0 ..] probedX86CpuFeatures
  , testBit rtsX86CpuFeatures bit
  ]

foreign import ccall unsafe "rts_x86CpuFeatures"
  rtsX86CpuFeatures :: Word64

#else

hostX86CpuFeatures :: Maybe (EnumSet CpuFeature)
hostX86CpuFeatures = Nothing

#endif
