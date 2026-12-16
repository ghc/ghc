module GHC.Unit.Module.Status
   ( HscBackendAction(..)
   , HscRecompStatus (..)
   , RecompLinkables (..)
   , RecompBytecodeLinkable (..)
   , emptyRecompLinkables
   , justBytecode
   , justObjects
   , bytecodeAndObjects
   , safeCastHomeModLinkable
   , CompileReason(..)
   , RecompReason(..)
   )
where

import GHC.Prelude

import GHC.Unit
import GHC.Unit.Home.ModInfo
import GHC.Unit.Module.ModGuts
import GHC.Unit.Module.ModIface

import GHC.Types.Basic (ImportLevel)
import GHC.Data.FastString (FastString)

import GHC.Linker.Types ( Linkable, WholeCoreBindingsLinkable, linkableIsNativeCodeOnly, ModuleByteCode, LinkableWith )

import GHC.Utils.Fingerprint
import GHC.Utils.Outputable
import GHC.Utils.Panic

-- | Status of a module in incremental compilation
data HscRecompStatus
    -- | Nothing to do because code already exists.
    = HscUpToDate ModIface RecompLinkables
    -- | Recompilation of module, or update of interface is required for a reason.
    -- Optionally pass the old interface hash to avoid updating the existing interface when
    -- it has not changed.
    | HscRecompNeeded (Maybe Fingerprint) !CompileReason

-- | Action to perform in backend compilation
data HscBackendAction
    -- | Update the boot and signature file results.
    = HscUpdate ModIface
    -- | Recompile this module.
    | HscRecomp
        { hscs_guts           :: CgGuts
          -- ^ Information for the code generator.
        , hscs_mod_location   :: !ModLocation
          -- ^ Module info
        , hscs_partial_iface  :: !PartialModIface
          -- ^ Partial interface
        , hscs_old_iface_hash :: !(Maybe Fingerprint)
          -- ^ Old interface hash for this compilation, if an old interface file
          -- exists. Pass to `hscMaybeWriteIface` when writing the interface to
          -- avoid updating the existing interface when the interface isn't
          -- changed.
        }

-- | Linkables produced by @hscRecompStatus@. Might contain serialized core
-- which can be turned into BCOs (or object files), or used by some other
-- backend. See Note [Interface Files with Core Definitions].
data RecompLinkables = RecompLinkables { recompLinkables_bytecode :: !RecompBytecodeLinkable
                                       , recompLinkables_object   :: !(Maybe Linkable) }

data RecompBytecodeLinkable
  = NormalLinkable !(Maybe (LinkableWith ModuleByteCode))
  | WholeCoreBindingsLinkable !WholeCoreBindingsLinkable

instance Outputable HscRecompStatus where
  ppr HscUpToDate{} = text "HscUpToDate"
  ppr HscRecompNeeded{} = text "HscRecompNeeded"

instance Outputable HscBackendAction where
  ppr (HscUpdate mi) = text "Update:" <+> (ppr (mi_module mi))
  ppr (HscRecomp _ ml _mi _mf) = text "Recomp:" <+> ppr ml

instance Outputable RecompLinkables where
  ppr (RecompLinkables l1 l2) = ppr l1 $$ ppr l2

instance Outputable RecompBytecodeLinkable where
  ppr (NormalLinkable lm) = text "NormalLinkable:" <+> ppr lm
  ppr (WholeCoreBindingsLinkable lm) = text "WholeCoreBindingsLinkable:" <+> ppr lm

emptyRecompLinkables :: RecompLinkables
emptyRecompLinkables = RecompLinkables (NormalLinkable Nothing) Nothing

safeCastHomeModLinkable :: HomeModLinkable -> RecompLinkables
safeCastHomeModLinkable (HomeModLinkable bc o) = RecompLinkables (NormalLinkable bc) o

justBytecode :: Either (LinkableWith ModuleByteCode) WholeCoreBindingsLinkable -> RecompLinkables
justBytecode = \case
  Left lm -> emptyRecompLinkables { recompLinkables_bytecode = NormalLinkable (Just lm) }
  Right lm -> emptyRecompLinkables { recompLinkables_bytecode = WholeCoreBindingsLinkable lm }

justObjects :: Linkable -> RecompLinkables
justObjects lm =
  assertPpr (linkableIsNativeCodeOnly lm) (ppr lm)
    $ emptyRecompLinkables { recompLinkables_object = Just lm }

bytecodeAndObjects :: Either (LinkableWith ModuleByteCode) WholeCoreBindingsLinkable -> Linkable -> RecompLinkables
bytecodeAndObjects either_bc o = case either_bc of
  Left bc ->
    assertPpr (linkableIsNativeCodeOnly o) (ppr o)
      $ RecompLinkables (NormalLinkable (Just bc)) (Just o)
  Right bc ->
    assertPpr (linkableIsNativeCodeOnly o) (ppr o)
      $ RecompLinkables (WholeCoreBindingsLinkable bc) (Just o)

data CompileReason
  -- | The .hs file has been touched, or the .o/.hi file does not exist
  = MustCompile
  -- | The .o/.hi files are up to date, but something else has changed
  -- to force recompilation; the String says what (one-line summary)
  | RecompBecause !RecompReason
   deriving (Eq)

instance Outputable CompileReason where
  ppr MustCompile = text "MustCompile"
  ppr (RecompBecause r) = text "RecompBecause" <+> ppr r

data RecompReason
  = UnitDepRemoved (ImportLevel, UnitId)
  | ModulePackageChanged FastString
  | SourceFileChanged
  | NoSelfRecompInfo
  | ThisUnitIdChanged
  | ImpurePlugin
  | PluginsChanged
  | PluginFingerprintChanged
  | ModuleInstChanged
  | HieMissing
  | HieOutdated
  | SigsMergeChanged
  | ModuleChanged ModuleName
  | ModuleRemoved (ImportLevel, UnitId, ModuleName)
  | ModuleAdded (ImportLevel, UnitId, ModuleName)
  | ModuleChangedRaw ModuleName
  | ModuleChangedIface ModuleName
  | ModuleChangedBytecode ModuleName
  | FileChanged FilePath
  | DirChanged FilePath
  | CustomReason String
  | FlagsChanged
  | LinkFlagsChanged
  | OptimFlagsChanged
  | HpcFlagsChanged
  | MissingBytecode
  | MissingObjectFile
  | MissingDynObjectFile
  | MissingDynHiFile
  | MismatchedDynHiFile
  | ObjectsChanged
  | LibraryChanged
  deriving (Eq)


instance Outputable RecompReason where
  ppr = \case
    UnitDepRemoved (_lvl, uid) -> ppr uid <+> text "removed"
    ModulePackageChanged s   -> ftext s <+> text "package changed"
    SourceFileChanged        -> text "Source file changed"
    NoSelfRecompInfo         -> text "Old interface lacks recompilation info"
    ThisUnitIdChanged        -> text "-this-unit-id changed"
    ImpurePlugin             -> text "Impure plugin forced recompilation"
    PluginsChanged           -> text "Plugins changed"
    PluginFingerprintChanged -> text "Plugin fingerprint changed"
    ModuleInstChanged        -> text "Implementing module changed"
    HieMissing               -> text "HIE file is missing"
    HieOutdated              -> text "HIE file is out of date"
    SigsMergeChanged         -> text "Signatures to merge in changed"
    ModuleChanged m          -> ppr m <+> text "changed"
    ModuleChangedRaw m       -> ppr m <+> text "changed (raw)"
    ModuleChangedIface m     -> ppr m <+> text "changed (interface)"
    ModuleChangedBytecode m     -> ppr m <+> text "changed (bytecode)"
    ModuleRemoved (_st, _uid, m)   -> ppr m <+> text "removed"
    ModuleAdded (_st, _uid, m)     -> ppr m <+> text "added"
    FileChanged fp           -> text fp <+> text "changed"
    DirChanged dp            -> text "Contents of" <+> text dp <+> text "changed"
    CustomReason s           -> text s
    FlagsChanged             -> text "Flags changed"
    LinkFlagsChanged         -> text "Flags changed"
    OptimFlagsChanged        -> text "Optimisation flags changed"
    HpcFlagsChanged          -> text "HPC flags changed"
    MissingBytecode          -> text "Missing bytecode"
    MissingObjectFile        -> text "Missing object file"
    MissingDynObjectFile     -> text "Missing dynamic object file"
    MissingDynHiFile         -> text "Missing dynamic interface file"
    MismatchedDynHiFile     -> text "Mismatched dynamic interface file"
    ObjectsChanged          -> text "Objects changed"
    LibraryChanged          -> text "Library changed"
