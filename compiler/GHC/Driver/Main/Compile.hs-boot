module GHC.Driver.Main.Compile where

import GHC.Driver.Env.Types (HscEnv)
import GHC.Linker.Types (Linkable)
import GHC.Prelude.Basic
import GHC.Types.TypeEnv (TypeEnv)
import GHC.Unit.Home.ModInfo (HomeModLinkable)
import GHC.Unit.Module (ModuleName)
import GHC.Unit.Module.Location (ModLocation)
import GHC.Unit.Module.ModDetails (ModDetails)
import GHC.Unit.Module.ModGuts (CgGuts)
import GHC.Unit.Module.ModIface (ModIface)

loadIfaceByteCode ::
  HscEnv ->
  ModIface ->
  ModLocation ->
  TypeEnv ->
  Maybe (IO Linkable)

findHomeModLinkable ::
  HscEnv ->
  ModIface ->
  ModDetails ->
  ModLocation ->
  IO HomeModLinkable

data CgInteractiveGuts

mkCgInteractiveGuts :: CgGuts -> CgInteractiveGuts

generateFreshByteCodeLinkable :: HscEnv
  -> ModuleName
  -> CgInteractiveGuts
  -> ModLocation
  -> IO Linkable
