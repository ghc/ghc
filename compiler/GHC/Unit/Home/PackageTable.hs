-- | The 'HomePackageTable' (HPT) contains information about all modules that are part
-- of a home package. At its core, the information for each module is a
-- 'HomeModInfo'.
--
-- During upsweep, the HPT is a monotonically increasing data structure: it
-- only ever gets extended by inserting modules which are loaded and for which
-- we discover the information required to construct a 'ModInfo'.
--
-- There should only ever exist one single HPT for any given home unit. It's
-- crucial we don't accidentally leak HPTs (e.g. by filtering it, which used to
-- happen -- #25511), so the HPT is mutable and only its reference should be shared.
-- This is alright because the modules don't change throughout compilation.
--
-- :::WARNING:::
-- If you intend to change this interface, consider carefully whether you are
-- exposing memory-leak footguns which may end up being misused in the compiler
-- eventually. For instance, if you really, really, end up needing a way to take
-- a snapshot of the IORef (think: do you really need to?), at least make
-- obvious in the name like `snapshotCopyHpt`.
--
-- Or, do you really need a function to traverse all modules in the HPT? It is
-- often better to keep the computation internal to this module, such as in
-- 'hptCollectObjects'...
{-# OPTIONS_GHC -Wall -Wincomplete-record-selectors #-}
module GHC.Unit.Home.PackageTable
  (
    HomePackageTable
  , emptyHomePackageTable
  , emptyOnDemandHomePackageTable

  , supportsOnDemandLoading
  , isHptEmpty

  -- , HomeLoaderState -- TODO: should this be opaque? Probably
  -- , emptyHomeLoaderState

    -- * Lookups in the HPT
  , lookupHpt
  , lookupHptByModule

    -- * Extending the HPT
  , addHomeModInfoToHpt
  , addHomeModInfosToHpt
  , addOnDemandHomeModInfoToHpt

    -- * Restrict the HPT
  , restrictHpt

    -- * Queries about home modules
  , listHptIfaces
  , hptCompleteSigs
  , hptAllInstances
  , hptAllFamInstances
  , hptAllAnnotations
  , hptSetBootInfo
  , hptLoadedIsBoot
  , hptLookupLoadedType
  , hptLoadedInstEnv
  , hptLoadedFamInstEnv
  , hptLoadedModFamInsts
  , hptLoadedRuleBase
  , hptLoadedAnnEnv
  , hptLoadedCompleteMatches
  , HptStats(..)
  , hptLoadedStats
  , hptBumpDeclsOut
  , pprHptStats

    -- ** More Traversal-based queries
  , hptCollectDependencies
  , hptCollectHomeModInfo

    -- ** Memory dangerous queries
  , concatHpt

    -- * Utilities
  , pprHPT

    -- * Internals
    --
    -- | These provide access to the internals of the HomePackageTable to
    -- facilitate existing workflows that used the previous API. For instance,
    -- if you were listing out all elements or merging, you can keep doing so by reading
    -- the internal IO ref and then using the moduleenv contents directly.
    --
    -- In GHC itself these should be avoided, and other uses should justify why
    -- it is not sufficient to go through the intended insert-only API.
  -- , hptInternalTableRef
  , hptInternalTableFromRef
    -- * Legacy API
    --
    -- | This API is deprecated and meant to be removed.
  , addToHpt
  , addListToHpt
  ) where

import GHC.Prelude

import Data.IORef
import Control.Monad ((<$!>))
import qualified Data.Set as Set

import GHC.Core.FamInstEnv
import GHC.Core.InstEnv
import GHC.Core.Rules (RuleBase, extendRuleBaseList, emptyRuleBase)
import qualified GHC.Data.Word64Set as W64
import GHC.Types.Annotations
import GHC.Types.CompleteMatch
import GHC.Types.TypeEnv
import GHC.Types.TyThing
import GHC.Types.Unique (getKey, getUnique)
import GHC.Types.Unique.DFM
import GHC.Unit.Home.ModInfo
import GHC.Unit.Module
import GHC.Unit.Module.Deps
import GHC.Unit.Module.ModDetails
import GHC.Unit.Module.ModIface
import GHC.Utils.Outputable
import GHC.Types.Name

-- | Helps us find information about modules in the home package
data HomePackageTable
  = HPT_Make { table :: {-# UNPACK #-} !(IORef (DModuleNameEnv HomeModInfo)) }
  | HPT_OneShot { loader :: {-# UNPACK #-} !(IORef HomeLoaderState) }

supportsOnDemandLoading :: HomePackageTable -> Bool
supportsOnDemandLoading = \ case
  HPT_OneShot{} -> True
  HPT_Make{} -> False

isHptEmpty :: HomePackageTable -> IO Bool
isHptEmpty = \ case
  HPT_OneShot{loader} -> null . hls_table <$> readIORef loader
  HPT_Make{table} -> null <$> readIORef table

-- | Create a new 'HomePackageTable'.
--
-- Be careful not to share it across e.g. different units, since it uses a
-- mutable variable under the hood to keep the monotonically increasing list of
-- loaded modules.
emptyHomePackageTable :: IO HomePackageTable
-- romes:todo: use a MutableArray directly?
emptyHomePackageTable = do
  table <- newIORef emptyUDFM
  return HPT_Make{table}

emptyOnDemandHomePackageTable :: IO HomePackageTable
emptyOnDemandHomePackageTable = do
  loader <- newIORef emptyHomeLoaderState
  return HPT_OneShot{loader}

data HomeLoaderState = HomeLoaderState
  { hls_table            :: DModuleNameEnv HomeModInfo
  , hls_indices          :: !SharedLoaderState
  , hls_is_boot          :: InstalledModuleEnv ModuleNameWithIsBoot
  , hls_stats            :: !HptStats
  }

data SharedLoaderState = SharedLoaderIndices
  { sls_inst_env         :: !InstEnv
  , sls_fam_inst_env     :: !FamInstEnv
  , sls_rule_base        :: !RuleBase
  , sls_ann_env          :: !AnnEnv
  , sls_complete_matches :: !CompleteMatches
  }

emptySharedLoaderState :: SharedLoaderState
emptySharedLoaderState = SharedLoaderIndices
  { sls_inst_env         = emptyInstEnv
  , sls_fam_inst_env     = emptyFamInstEnv
  , sls_rule_base        = emptyRuleBase
  , sls_ann_env          = emptyAnnEnv
  , sls_complete_matches = []
  }

extendSharedLoaderState :: SharedLoaderState -> HomeModInfo -> SharedLoaderState
extendSharedLoaderState li hmi = SharedLoaderIndices
  { sls_inst_env         = extendInstEnvList (sls_inst_env li) (instEnvElts (md_insts details))
  , sls_fam_inst_env     = extendFamInstEnvList (sls_fam_inst_env li) (md_fam_insts details)
  , sls_rule_base        = extendRuleBaseList (sls_rule_base li) (md_rules details)
  , sls_ann_env          = extendAnnEnvList (sls_ann_env li) (md_anns details)
  , sls_complete_matches = sls_complete_matches li ++ md_complete_matches details
  }
  where
    details = hm_details hmi

rebuildSharedLoaderState :: DModuleNameEnv HomeModInfo -> SharedLoaderState
rebuildSharedLoaderState = foldUDFM (flip extendSharedLoaderState) emptySharedLoaderState

emptyHomeLoaderState :: HomeLoaderState
emptyHomeLoaderState =
  HomeLoaderState
    { hls_table = emptyUDFM
    , hls_indices = emptySharedLoaderState
    , hls_is_boot = emptyInstalledModuleEnv
    , hls_stats = emptyHptStats
    }

insertLoadedHomeModInfo :: ModuleName -> HomeModInfo -> HomeLoaderState -> HomeLoaderState
insertLoadedHomeModInfo mn hmi hls
  | mn `elemUDFM` hls_table hls
  = hls { hls_table   = tbl
        , hls_indices = rebuildSharedLoaderState tbl
        , hls_stats   = stats'
        }
  | otherwise
  = hls { hls_table   = tbl
        , hls_indices = extendSharedLoaderState (hls_indices hls) hmi
        , hls_stats   = stats'
        }
  where
    tbl = addToUDFM (hls_table hls) mn hmi
    details = hm_details hmi
    stats' =
      addHptInStats
        (hls_stats hls)
        (length (typeEnvElts (md_types details)))
        (length (instEnvElts (md_insts details)))
        (length (md_rules details))

--------------------------------------------------------------------------------
-- * Lookups in the HPT
--------------------------------------------------------------------------------

-- | Lookup the 'HomeModInfo' of a module in the HPT, given its name.
lookupHpt :: HomePackageTable -> ModuleName -> IO (Maybe HomeModInfo)
lookupHpt HPT_Make{table=hpt} mn = (`lookupUDFM` mn) <$!> readIORef hpt
lookupHpt HPT_OneShot{loader=hpt} mn = (`lookupUDFM` mn) . hls_table <$!> readIORef hpt

-- | Lookup the 'HomeModInfo' of a 'Module' in the HPT.
lookupHptByModule :: HomePackageTable -> Module -> IO (Maybe HomeModInfo)
lookupHptByModule hpt modl
  = -- The HPT is indexed by ModuleName, not Module,
    -- we must check for a hit on the right Module
    lookupHpt hpt (moduleName modl) >>= pure . \case
      Just hm | mi_module (hm_iface hm) == modl -> Just hm
      _otherwise                               -> Nothing

queryOnDemandHpt :: a -> (HomeLoaderState -> a) -> HomePackageTable -> IO a
queryOnDemandHpt a f hpt =
  case hpt of
    HPT_Make{} ->
      pure a
    HPT_OneShot{loader} ->
      f <$> readIORef loader

hptLoadedIsBoot :: HomePackageTable -> IO (InstalledModuleEnv ModuleNameWithIsBoot)
hptLoadedIsBoot = queryOnDemandHpt emptyInstalledModuleEnv hls_is_boot

hptLookupLoadedType :: HomePackageTable -> Name -> IO (Maybe TyThing)
hptLookupLoadedType HPT_Make{} _ = pure Nothing
hptLookupLoadedType hpt@HPT_OneShot{} name = do
  mb_hmi <- case nameModule_maybe name of
    Just modl -> lookupHptByModule hpt modl
    Nothing  -> pure Nothing
  case mb_hmi of
    Just hmi -> pure $! lookupTypeEnv (md_types (hm_details hmi)) name
    Nothing  -> pure Nothing

hptLoadedModFamInsts :: HomePackageTable -> Module -> IO (Maybe FamInstEnv)
hptLoadedModFamInsts HPT_Make{} _ = pure Nothing
hptLoadedModFamInsts hpt@HPT_OneShot{} modl =
  fmap (extendFamInstEnvList emptyFamInstEnv . md_fam_insts . hm_details)
    <$> lookupHptByModule hpt modl

hptLoadedInstEnv :: HomePackageTable -> IO InstEnv
hptLoadedInstEnv = queryOnDemandHpt emptyInstEnv (sls_inst_env . hls_indices)

hptLoadedFamInstEnv :: HomePackageTable -> IO FamInstEnv
hptLoadedFamInstEnv = queryOnDemandHpt emptyFamInstEnv (sls_fam_inst_env . hls_indices)

hptLoadedRuleBase :: HomePackageTable -> IO RuleBase
hptLoadedRuleBase = queryOnDemandHpt emptyRuleBase (sls_rule_base . hls_indices)

hptLoadedAnnEnv :: HomePackageTable -> IO AnnEnv
hptLoadedAnnEnv = queryOnDemandHpt emptyAnnEnv (sls_ann_env . hls_indices)

hptLoadedCompleteMatches :: HomePackageTable -> IO CompleteMatches
hptLoadedCompleteMatches = queryOnDemandHpt [] (sls_complete_matches . hls_indices)

hptLoadedStats :: HomePackageTable -> IO (Maybe HptStats)
hptLoadedStats = queryOnDemandHpt Nothing (Just . hls_stats)

hptBumpDeclsOut :: HomePackageTable -> IO ()
hptBumpDeclsOut HPT_Make{} = pure ()
hptBumpDeclsOut HPT_OneShot{loader} =
  atomicModifyIORef' loader $ \ hls ->
    let stats = hls_stats hls
    in (hls { hls_stats = stats { hpt_n_decls_out = hpt_n_decls_out stats + 1 } }, ())

-- | Home Package Table stats about 'HomeModDetails' that have been on-demand loaded.
--
-- 'EpsStats'.
data HptStats = HptStats
  { hpt_n_ifaces_in :: !Int
  , hpt_n_decls_in  :: !Int
  , hpt_n_decls_out :: !Int
  , hpt_n_insts_in  :: !Int
  , hpt_n_rules_in  :: !Int
  }

emptyHptStats :: HptStats
emptyHptStats = HptStats
  { hpt_n_ifaces_in = 0
  , hpt_n_decls_in  = 0
  , hpt_n_decls_out = 0
  , hpt_n_insts_in  = 0
  , hpt_n_rules_in  = 0
  }

addHptInStats :: HptStats -> Int -> Int -> Int -> HptStats
addHptInStats stats n_decls n_insts n_rules
  = stats { hpt_n_ifaces_in = hpt_n_ifaces_in stats + 1
          , hpt_n_decls_in  = hpt_n_decls_in stats + n_decls
          , hpt_n_insts_in  = hpt_n_insts_in stats + n_insts
          , hpt_n_rules_in  = hpt_n_rules_in stats + n_rules }

pprHptStats :: HptStats -> SDoc
pprHptStats stats
  = hcat [text "Home interface stats: ", msg]
  where
    msg = vcat
        [int (hpt_n_ifaces_in stats) <+> text "interfaces read",
         hsep [ int (hpt_n_decls_out stats), text "type/class/variable imported, out of",
                int (hpt_n_decls_in stats), text "read"],
         hsep [ int (hpt_n_insts_in stats), text "instance decls read"],
         hsep [ int (hpt_n_rules_in stats), text "rule decls read"]
        ]

listHptIfaces :: HomePackageTable -> IO (DModuleNameEnv HomeModInfo)
listHptIfaces = \ case
  HPT_Make{table} -> readIORef table
  HPT_OneShot{loader} -> hls_table <$> readIORef loader

--------------------------------------------------------------------------------
-- * Extending the HPT
--------------------------------------------------------------------------------

-- | Add a new module to the HPT.
--
-- An HPT is a monotonically increasing data structure, holding information about loaded modules in a package.
-- This is the main function by which the HPT is extended or updated.
--
-- When the module of the inserted 'HomeModInfo' does not exist, a new entry in
-- the HPT is created for that module name.
-- When the module already has an entry, inserting a new one entry in the HPT
-- will always overwrite the existing entry for that module.
addHomeModInfoToHpt :: HomeModInfo -> HomePackageTable -> IO ()
addHomeModInfoToHpt hmi hpt = addToHpt hpt (moduleName (mi_module (hm_iface hmi))) hmi

{-# DEPRECATED addToHpt "Deprecated in favour of 'addHomeModInfoToHpt', as the module at which a 'HomeModInfo' is inserted should always be derived from the 'HomeModInfo' itself." #-}
-- After deprecation cycle, move `addToHpt` to a `where` clause inside `addHomeModInfoToHpt`.
addToHpt :: HomePackageTable -> ModuleName -> HomeModInfo -> IO ()
addToHpt HPT_Make{table=hptr} mn hmi = do
  atomicModifyIORef' hptr (\hpt -> (addToUDFM hpt mn hmi, ()))
  -- If the key already existed in the map, this insertion is overwriting
  -- the HMI of a previously loaded module (likely in rehydration).
addToHpt HPT_OneShot{loader} mn hmi =
  atomicModifyIORef' loader (\hls -> (insertLoadedHomeModInfo mn hmi hls, ()))

-- | 'addHomeModInfoToHpt' for multiple module infos.
addHomeModInfosToHpt :: HomePackageTable -> [HomeModInfo] -> IO ()
addHomeModInfosToHpt hpt = mapM_ (flip addHomeModInfoToHpt hpt)

-- | Thin each HPT variable to only contain keys from the given dependencies.
-- This is used at the end of upsweep to make sure that only completely successfully loaded
-- modules are visible for subsequent operations.
--
-- This is an exception to the invariant of the HPT -- that it grows
-- monotonically, never removing entries -- which is safe as long as it is only
-- called at barrier points, such as the end of upsweep, when all threads are
-- done and we want to clean up failed entries.
restrictHpt :: HomePackageTable -> [HomeModInfo] -> IO ()
restrictHpt HPT_Make{table=hptr} hmis =
  atomicModifyIORef' hptr (\hpt -> (restrictHomeModInfoTable hmis hpt, ()))
restrictHpt HPT_OneShot{loader} hmis =
  atomicModifyIORef' loader $ \hls ->
    let table' = restrictHomeModInfoTable hmis (hls_table hls)
    in if sizeUDFM table' == sizeUDFM (hls_table hls)
         -- Nothing was removed, the indices are still valid.
         then (hls, ())
         -- The indices may contain contributions of removed modules.
         -- Note that 'hls_stats' are cumulative counters of what has been
         -- read, so we deliberately do not adjust them here.
         else (hls { hls_table   = table'
                   , hls_indices = rebuildSharedLoaderState table'
                   }, ())

-- | Restrict a table of 'HomeModInfo's to the modules of the given 'HomeModInfo's.
restrictHomeModInfoTable :: [HomeModInfo] -> DModuleNameEnv HomeModInfo -> DModuleNameEnv HomeModInfo
restrictHomeModInfoTable hmis table =
  udfmRestrictKeysSet table (W64.fromList key_set)
  where
    key_set = map (getKey . getUnique . hmi_mod) hmis
    hmi_mod hmi = moduleName (mi_module (hm_iface hmi))

{-# DEPRECATED addListToHpt "Deprecated in favour of 'addHomeModInfosToHpt', as the module at which a 'HomeModInfo' is inserted should always be derived from the 'HomeModInfo' itself." #-}
-- After deprecation cycle, remove.
addListToHpt :: HomePackageTable -> [(ModuleName, HomeModInfo)] -> IO ()
addListToHpt hpt = mapM_ (uncurry (addToHpt hpt))

addOnDemandHomeModInfoToHpt :: HomePackageTable -> HomeModInfo -> IO ()
addOnDemandHomeModInfoToHpt hpt@HPT_Make{} hmi = addHomeModInfoToHpt hmi hpt
addOnDemandHomeModInfoToHpt HPT_OneShot{loader} hmi =
  atomicModifyIORef' loader $ \hls ->
    (insertLoadedHomeModInfo (moduleName modl) hmi hls , () )
  where
    modl = mi_module (hm_iface hmi)

hptSetBootInfo :: HomePackageTable -> InstalledModuleEnv ModuleNameWithIsBoot -> IO ()
hptSetBootInfo HPT_Make{} _ = pure ()
hptSetBootInfo HPT_OneShot{loader} is_boot_env =
  atomicModifyIORef' loader $ \ hls ->
    (hls { hls_is_boot = is_boot_env }, ())

----------------------------------------------------------------------------------
---- * Queries
----------------------------------------------------------------------------------

-- | Get all 'CompleteMatches' (arising from COMPLETE pragmas) present in all
-- modules from this unit's HPT.
hptCompleteSigs :: HomePackageTable -> IO CompleteMatches
hptCompleteSigs HPT_OneShot{loader} = sls_complete_matches . hls_indices <$> readIORef loader
hptCompleteSigs hpt@HPT_Make{} = concatHpt (md_complete_matches . hm_details) hpt

-- | Find all the instance declarations (of classes and families) from this Home Package Table
hptAllInstances :: HomePackageTable -> IO (InstEnv, [FamInst])
hptAllInstances HPT_OneShot{loader} = do
  li <- hls_indices <$> readIORef loader
  return (sls_inst_env li, famInstEnvElts (sls_fam_inst_env li))
hptAllInstances hpt@HPT_Make{} = do
  hits <- flip concatHpt hpt $ \mod_info -> do
     let details = hm_details mod_info
     return (md_insts details, md_fam_insts details)
  let (insts, famInsts) = unzip hits
  return (foldl' unionInstEnv emptyInstEnv insts, concat famInsts)

-- | Find all the family instance declarations from the HPT
hptAllFamInstances :: HomePackageTable -> IO (ModuleEnv FamInstEnv)
hptAllFamInstances = fmap mkModuleEnv . concatHpt (\hmi -> [(hmiModule hmi, hmiFamInstEnv hmi)])
  where
    hmiModule     = mi_module . hm_iface
    hmiFamInstEnv = extendFamInstEnvList emptyFamInstEnv
                      . md_fam_insts . hm_details

-- | All annotations from the HPT
hptAllAnnotations :: HomePackageTable -> IO AnnEnv
hptAllAnnotations HPT_OneShot{loader} = sls_ann_env . hls_indices <$> readIORef loader
hptAllAnnotations hpt@HPT_Make{} = mkAnnEnv <$> concatHpt (md_anns . hm_details) hpt

--------------------------------------------------------------------------------
-- * Traversal-based queries
--------------------------------------------------------------------------------

-- | Collect the immediate dependencies of all modules in the HPT into a Set.
-- The immediate dependencies are given by the iface as @'dep_direct_pkgs' . 'mi_deps'@.
--
-- Note: This should be a query on the 'ModuleGraph', since we don't really
-- ever want to collect *all* dependencies. The current caller of this function
-- currently takes all dependencies only to then filter them with an ad-hoc transitive closure check.
-- See #25639
hptCollectDependencies :: HomePackageTable -> IO (Set.Set (IfaceImportLevel, UnitId))
hptCollectDependencies HPT_OneShot{loader} = do
  hpt <- readIORef loader
  return $
    foldr (Set.union . dep_direct_pkgs . mi_deps . hm_iface) Set.empty (hls_table hpt)
hptCollectDependencies HPT_Make{table} = do
  hpt <- readIORef table
  return $
    foldr (Set.union . dep_direct_pkgs . mi_deps . hm_iface) Set.empty hpt

-- | Collect the linkable object of all modules in the HPT.
-- The linkable objects are given by @'homeModInfoObject'@.
--
-- $O(n)$ in the number of modules in the HPT.
hptCollectHomeModInfo :: HomePackageTable -> IO [HomeModInfo]
hptCollectHomeModInfo HPT_OneShot{loader} = do
  hpt <- readIORef loader
  return $
    foldr (:) [] (hls_table hpt)
hptCollectHomeModInfo HPT_Make{table} = do
  hpt <- readIORef table
  return $
    foldr (:) [] hpt

--------------------------------------------------------------------------------
-- * Utilities
--------------------------------------------------------------------------------

-- | Pretty print a 'HomePackageTable'.
--
-- Make sure you really do need to print the whole HPT before infusing too much
-- code with IO.
--
-- For instance, in the HUG, it suffices to print the unit-keys present in the
-- unit map in failed lookups.
pprHPT :: HomePackageTable -> IO SDoc
-- A bit arbitrary for now
pprHPT HPT_OneShot{loader=hptr} = do
  hpt <- readIORef hptr
  return $!
    pprUDFM (hls_table hpt) $ \hms ->
      vcat [ ppr (mi_module (hm_iface hm))
           | hm <- hms ]
pprHPT HPT_Make{table=hptr} = do
  hpt <- readIORef hptr
  return $!
    pprUDFM hpt $ \hms ->
      vcat [ ppr (mi_module (hm_iface hm))
           | hm <- hms ]

----------------------------------------------------------------------------------
-- THE TYPE OF FOOTGUNS WE DON'T WANT TO EXPOSE
----------------------------------------------------------------------------------

-- eltsHpt :: HomePackageTable -> [HomeModInfo]
-- filterHpt :: (HomeModInfo -> Bool) -> HomePackageTable -> HomePackageTable
-- mapHpt :: (HomeModInfo -> HomeModInfo) -> HomePackageTable -> HomePackageTable
-- delFromHpt :: HomePackageTable -> ModuleName -> HomePackageTable
-- listToHpt :: [(ModuleName, HomeModInfo)] -> HomePackageTable
-- listHMIToHpt :: [HomeModInfo] -> HomePackageTable

----------------------------------------------------------------------------------
-- Would be fine, but may lead to linearly traversing the HPT unnecessarily
-- (e.g. `lastLoadedKey` superseded bad usages)
----------------------------------------------------------------------------------

-- allHpt :: (HomeModInfo -> Bool) -> HomePackageTable -> Bool
-- allHpt = allUDFM

-- anyHpt :: (HomeModInfo -> Bool) -> HomePackageTable -> Bool
-- anyHpt = anyUDFM

----------------------------------------------------------------------------------
-- Would be ok to expose this function very /careful/ with the argument function
----------------------------------------------------------------------------------

-- | Like @concatMap f . 'eltsHpt'@, but filters out all 'HomeModInfo' for which
-- @f@ returns the empty list before doing the sort inherent to 'eltsUDFM'.
--
-- If this function is ever exposed from the HPT module, make sure the
-- argument function doesn't introduce leaks.
concatHpt :: (HomeModInfo -> [a]) -> HomePackageTable -> IO [a]
concatHpt f HPT_OneShot{loader} = do
  hpt <- readIORef loader
  return $ concat . eltsUDFM . mapMaybeUDFM g $ hls_table hpt
  where
    g hmi = case f hmi of { [] -> Nothing; as -> Just as }
concatHpt f HPT_Make{table} = do
  hpt <- readIORef table
  return $ concat . eltsUDFM . mapMaybeUDFM g $ hpt
  where
    g hmi = case f hmi of { [] -> Nothing; as -> Just as }

--------------------------------------------------------------------------------
-- * Internals (see haddocks!)
--------------------------------------------------------------------------------

-- | Gets the internal 'IORef' which holds the 'HomeModInfo's of this HPT.
-- Use with care.
-- hptInternalTableRef :: HomePackageTable -> IORef (DModuleNameEnv HomeModInfo)
-- hptInternalTableRef = \ case
--   HPT_Make{table} -> table
--   HPT_OneShot{} ->  -- TODO: @fendor how does this make sense?

-- | Construct a HomePackageTable from the IORef.
-- Use with care, only if you can really justify going around the intended insert-only API.
hptInternalTableFromRef :: IORef (DModuleNameEnv HomeModInfo) -> IO HomePackageTable
hptInternalTableFromRef ref = do
  return HPT_Make {
    table = ref
  }
