{-# LANGUAGE CPP #-}

module GHC.Platform.HostCpuFeatures
  ( nativeCpuFeatures
  ) where

import GHC.Prelude

import GHC.Data.EnumSet (EnumSet)
import GHC.Platform.ArchOS
import GHC.Platform.CpuFeatures
import GHC.Platform.Host (hostPlatformArch)

-- The RTS has rts_cpuFeatures from GHC 10.1 on, and a stage1 compiler runs on
-- the RTS of its boot compiler. The JavaScript RTS lacks the function.
#if MIN_VERSION_GLASGOW_HASKELL(10,1,0,0) && !defined(javascript_HOST_ARCH)
#define HAVE_RTS_CPU_FEATURES
#endif

#if defined(HAVE_RTS_CPU_FEATURES)
import qualified GHC.Data.EnumSet as EnumSet

import Foreign.C.String (CString, peekCAString)
import System.IO.Unsafe (unsafePerformIO)
#endif

-- | The CPU features that @-march=native@ enables on the given target
-- architecture, or why the flag is not supported.
nativeCpuFeatures :: Arch -> Either String (EnumSet CpuFeature)
nativeCpuFeatures target
  | target `notElem` [ArchX86, ArchX86_64]
  = Left "on targets other than x86 and x86_64"
  | target /= hostPlatformArch
  = Left "when the target architecture differs from the host's"
  | otherwise
  = maybe (Left "by a stage1 compiler") Right hostCpuFeatures

-- | The features of the CPU that GHC runs on, or 'Nothing' if the RTS that GHC
-- runs on cannot report them.
hostCpuFeatures :: Maybe (EnumSet CpuFeature)
#if defined(HAVE_RTS_CPU_FEATURES)
hostCpuFeatures = Just $ EnumSet.fromList
  [ feat | feat <- [minBound ..], fst (cpuFeatureFlag feat) `elem` names ]
  where
    names = words $ unsafePerformIO $ peekCAString rts_cpuFeatures

foreign import ccall unsafe "rts_cpuFeatures" rts_cpuFeatures :: CString
#else
hostCpuFeatures = Nothing
#endif
