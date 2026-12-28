{-# LANGUAGE CPP #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}

--
--  (c) The University of Glasgow 2002-2006

-- | The loader
--
-- This module deals with the top-level issues of dynamic linking (loading),
-- calling the object-code linker and the byte-code linker where necessary.
module GHC.Linker.Loader
   ( Loader (..)
   , LoaderState (..)
   , initLoaderState
   , uninitializedLoader
   , showLoaderState
   , getLoaderState
   -- * Load & Unload
   , loadDecls
   , loadPackages
   , loadModule
   , loadCmdLineLibs
   , loadName
   , unload
   , unloadModules
   -- * LoadedEnv
   , withExtendedLoadedEnv
   , extendLoadedEnv
   , deleteFromLoadedHomeEnv
   , lookupFromLoadedEnv
   -- * Internals
   , allocateBreakArrays
   , rmDupLinkables
   , modifyLoaderState
   , initLinkDepsOpts
   , getGccSearchDirectory
   , mkDynLoadLib
   , loadMoreUnits
   , filterNeededPkgsLoaded
   )
where

import GHC.Prelude

import GHC.Settings

import GHC.Platform
import GHC.Platform.Ways

import GHC.Driver.Errors
import GHC.Driver.Phases
import GHC.Driver.Env
import GHC.Driver.Session
import GHC.Driver.Ppr
import GHC.Driver.Config.Diagnostic
import GHC.Driver.Config.Finder

import GHC.Tc.Utils.Monad hiding (reportDiagnostic)

import GHC.Runtime.Interpreter
import GHCi.BreakArray
import GHCi.RemoteTypes
import GHC.Iface.Load
import GHCi.Message

import GHC.ByteCode.Asm
import GHC.ByteCode.Breakpoints
import GHC.ByteCode.Linker
import GHC.ByteCode.Serialize
import GHC.ByteCode.Types

import GHC.Linker.Unit (getUnitDepends)

import GHC.Stack.CCS
import GHC.SysTools

import GHC.Types.Basic
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.SrcLoc
import GHC.Types.Unique.DSet
import GHC.Types.Unique.DFM

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Error
import GHC.Utils.Logger
import GHC.Utils.TmpFs

import GHC.Unit.Env
import GHC.Unit.Home.ModInfo
import GHC.Unit.External (ExternalPackageState (..))
import GHC.Unit.Module
import GHC.Unit.Module.ModNodeKey
import GHC.Unit.Module.Graph
import GHC.Unit.Module.ModIface
import GHC.Unit.State as Packages

import GHC.Data.FastString
import qualified GHC.Data.ShortText as ST
import qualified GHC.Data.Strict as Strict

import GHC.Linker.Deps
import GHC.Linker.MacOS
import GHC.Linker.Dynamic
import GHC.Linker.Types

-- Standard libraries
import Control.Monad

import Data.Array
import Data.Containers.ListUtils (nubOrd)
import Data.ByteString (ByteString)
import qualified Data.Set as Set
import Data.Char (isSpace)
import qualified Data.Foldable as Foldable
import Data.IORef
import Data.List (intercalate, isPrefixOf, nub, partition, zip4)
import Data.Maybe
import Data.Either
import Control.Concurrent.MVar
import qualified Control.Monad.Catch as MC

import System.FilePath
import System.Directory
import System.IO.Unsafe
import System.Environment (lookupEnv)

#if defined(mingw32_HOST_OS)
import System.Win32.Info (getSystemDirectory)
#endif

import GHC.Utils.Exception
import GHC.Unit.Home.Graph (lookupHug, unitEnv_foldWithKey)
import GHC.Driver.Downsweep
import qualified GHC.Runtime.Interpreter as GHCi
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import Foreign.Ptr (nullPtr)

-- Note [Linkers and loaders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- Linkers are used to produce linked objects (.so, executables); loaders are
-- used to link in memory (e.g., in GHCi) with the already loaded libraries
-- (ghc-lib, rts, etc.).
--
-- Linking can usually be done with an external linker program ("ld"), but
-- loading is more tricky:
--
--    * Fully dynamic:
--       when GHC is built as a set of dynamic libraries (ghc-lib, rts, etc.)
--       and the modules to load are also compiled for dynamic linking, a
--       solution is to fully rely on external tools:
--
--       1) link a .so with the external linker
--       2) load the .so with POSIX's "dlopen"
--
--    * When GHC is built as a static program or when libraries we want to load
--    aren't compiled for dynamic linking, GHC uses its own loader ("runtime
--    linker"). The runtime linker is part of the rts (rts/Linker.c).
--
-- Note that within GHC's codebase we often use the word "linker" to refer to
-- the static object loader in the runtime system.
--
-- Loading can be delegated to an external interpreter ("iserv") when
-- -fexternal-interpreter is used.

uninitialised :: a
uninitialised = panic "Loader not initialised"

modifyLoaderState_ :: SafeInterp -> (Interp -> LoaderState -> IO LoaderState) -> IO ()
modifyLoaderState_ interp0 f = withInterp interp0 $ \ interp ->
  modifyMVarMasked_ (loader_state (interpLoader interp))
    (fmap pure . f interp . fromMaybe uninitialised)

modifyLoaderState :: SafeInterp -> (Interp -> LoaderState -> IO (LoaderState, a)) -> IO a
modifyLoaderState interp0 f = withInterp interp0 $ \ interp ->
  modifyMVarMasked (loader_state (interpLoader interp))
    (fmapFst pure . f interp . fromMaybe uninitialised)
  where fmapFst f = fmap (\(x, y) -> (f x, y))

getLoaderState :: SafeInterp -> IO (Maybe LoaderState)
getLoaderState (SafeInterp interp) = readMVar (loader_state (interpLoader interp))


emptyLoaderState :: UnitEnv -> LoaderState
emptyLoaderState unit_env = LoaderState
   { bco_loader_state = emptyBytecodeLoaderState
   , pkgs_loaded = init_pkgs deps
   , bcos_loaded = emptyModuleEnv
   , objs_loaded = emptyModuleEnv
   , loaded_deps = emptyModuleEnv
   , loaded_spt_keys = emptyModuleEnv
   , temp_sos = []
   }
  -- Packages that don't need loading, because the compiler
  -- shares them with the interpreted program.
  --
  -- The linker's symbol table is populated with RTS symbols using an
  -- explicit list.  See rts/Linker.c for details.
  where
    deps = getUnitDepends unit_env rtsUnitId
    pkg_to_dfm unit_id = (unit_id, (LoadedPkgInfo unit_id [] [] [] emptyUniqDSet))
    init_pkgs deps = let addToUDFM' (k, v) m = addToUDFM m k v
                     in foldr addToUDFM' emptyUDFM $ [
                       pkg_to_dfm rtsUnitId
                     ] ++ fmap pkg_to_dfm deps

extendLoadedEnv :: SafeInterp -> BytecodeLoaderStateModifier -> [(Name,ForeignHValue)] -> IO ()
extendLoadedEnv interp modify_bytecode_loader_state new_bindings =
  modifyLoaderState_ interp $ \_ pls -> do
    return $! modifyBytecodeLoaderState modify_bytecode_loader_state pls $ \bco_loader_state ->
      modifyClosureEnv bco_loader_state $ \ce -> extendClosureEnv ce new_bindings
    -- strictness is important for not retaining old copies of the pls

deleteFromLoadedHomeEnv :: SafeInterp -> [Name] -> IO ()
deleteFromLoadedHomeEnv interp to_remove =
  modifyLoaderState_ interp $ \_ pls -> do
    return $ modifyBytecodeLoaderState modifyHomePackageBytecodeState pls $ \bco_state ->
      modifyClosureEnv bco_state $ \ce -> delListFromNameEnv ce to_remove

-- | Have we already loaded a name into the interpreter?
lookupFromLoadedEnv :: SafeInterp -> Name -> IO (Maybe ForeignHValue)
lookupFromLoadedEnv interp name = do
  mstate <- getLoaderState interp
  return $ do
    pls <- mstate
    res <- lookupNameBytecodeState (bco_loader_state pls) name
    return (snd res)

-- | Load the module containing the given Name and get its associated 'HValue'.
--
-- Throws a 'ProgramError' if loading fails or the name cannot be found.
loadName :: SafeInterp -> HscEnv -> Name -> IO (ForeignHValue, [LinkableUsage], PkgsLoaded)
loadName interp0 hsc_env name = do
  initLoaderState interp0 hsc_env
  (ok, m, links, pkgs) <- modifyLoaderState interp0 $ \interp pls0 -> do
    (pls, ok, links, pkgs) <- if not (isExternalName name)
       then return (pls0, Succeeded, [], emptyUDFM)
       else loadDependencies interp hsc_env pls0 noSrcSpan [nameModule name]

    m <- case lookupNameBytecodeState (bco_loader_state pls) name of
      _ | failed ok -> return Nothing
      Just (_,aa) -> return (Just aa)
      Nothing     -> assertPpr (isExternalName name) (ppr name) $
                     -- TODO: does not take loader state lock
                     interpUninterruptibleMask_ interp $
                       lookupClosure interp sym_to_find
    return (pls, (ok, m, links, pkgs))

  when (failed ok) $ throwGhcExceptionIO (ProgramError "")
  case m of
    Just fhv -> return (fhv, links, pkgs)
    Nothing -> linkFail "GHC.Linker.Loader.loadName"
                 (ppr sym_to_find)
  where
    sym_to_find = IClosureSymbol name

-- | Restrict a 'PkgsLoaded' map to the packages directly needed and their
-- full transitive closure (via 'loaded_pkg_trans_deps').
filterNeededPkgsLoaded :: UniqDSet UnitId -> PkgsLoaded -> PkgsLoaded
filterNeededPkgsLoaded directly_needed all_pkgs_loaded =
  udfmRestrictKeys all_pkgs_loaded $ getUniqDSet trans_pkgs_needed
  where
    trans_pkgs_needed =
      unionManyUniqDSets
        (directly_needed :
          [ loaded_pkg_trans_deps pkg
          | pkg_id <- uniqDSetToList directly_needed
          , Just pkg <- [lookupUDFM all_pkgs_loaded pkg_id]
          ])

loadDependencies
  :: Interp
  -> HscEnv
  -> LoaderState
  -> SrcSpan
  -> [Module]
  -> IO (LoaderState, SuccessFlag, [LinkableUsage], PkgsLoaded) -- ^ returns the set of linkables required
-- When called, the loader state must have been initialized (see `initLoaderState`)
loadDependencies interp hsc_env pls span needed_mods = do
   let opts = initLinkDepsOpts hsc_env

   -- Find what packages and linkables are required
   deps <- getLinkDeps opts interp pls span needed_mods

   let this_pkgs_needed = ldNeededUnits deps

   -- Link the packages and modules required
   pls1 <- loadPackages' interp hsc_env (ldUnits deps) pls
   (pls2, succ) <- loadModuleLinkables interp hsc_env pls1 KeepExternalDefinitions
                     (ldStaleModules deps) (ldNeededLinkables deps)
   let this_pkgs_loaded = filterNeededPkgsLoaded this_pkgs_needed (pkgs_loaded pls2)
   return (pls2, succ, ldAllLinkables deps, this_pkgs_loaded)


-- | Temporarily extend the loaded env.
withExtendedLoadedEnv
  :: (ExceptionMonad m)
  => SafeInterp
  -> [(Name,ForeignHValue)]
  -> m a
  -> m a
withExtendedLoadedEnv interp new_env action
    = MC.bracket (liftIO $ extendLoadedEnv interp modifyHomePackageBytecodeState new_env)
               (\_ -> reset_old_env)
               (\_ -> action)
    where
        -- Remember that the linker state might be side-effected
        -- during the execution of the IO action, and we don't want to
        -- lose those changes (we might have linked a new module or
        -- package), so the reset action only removes the names we
        -- added earlier.
          reset_old_env = liftIO $
            deleteFromLoadedHomeEnv interp (map fst new_env)


-- | Display the loader state.
showLoaderState :: SafeInterp -> IO SDoc
showLoaderState interp = do
  ls <- getLoaderState interp
  let docs = case ls of
        Nothing  -> [ text "Loader not initialised"]
        Just pls -> [ text "Pkgs:" <+> ppr (map loaded_pkg_uid $ eltsUDFM $ pkgs_loaded pls)
                    , text "Objs:" <+> ppr (moduleEnvElts $ objs_loaded pls)
                    , text "BCOs:" <+> ppr (moduleEnvElts $ bcos_loaded pls)
                    ]

  return $ withPprStyle defaultDumpStyle
         $ vcat (text "----- Loader state -----":docs)


{- **********************************************************************

                        Initialisation

  ********************************************************************* -}

-- | Initialise the dynamic linker.  This entails
--
--  a) Calling the C initialisation procedure,
--
--  b) Loading any packages specified on the command line,
--
--  c) Loading any packages specified on the command line, now held in the
--     @-l@ options in @v_Opt_l@,
--
--  d) Loading any @.o\/.dll@ files specified on the command line, now held
--     in @ldInputs@,
--
--  e) Loading any MacOS frameworks.
--
-- NOTE: This function is idempotent; if called more than once, it does
-- nothing.  This is useful in Template Haskell, where we call it before
-- trying to link.
--
initLoaderState :: SafeInterp -> HscEnv -> IO ()
initLoaderState interp0 hsc_env = withInterp interp0 $ \ interp -> do
  modifyMVar_ (loader_state (interpLoader interp)) $ \pls -> do
    case pls of
      Just  _ -> return pls
      Nothing -> Just <$> reallyInitLoaderState interp hsc_env

reallyInitLoaderState :: Interp -> HscEnv -> IO LoaderState
reallyInitLoaderState interp hsc_env = do
  -- Initialise the linker state
  let pls0 = emptyLoaderState (hsc_unit_env hsc_env)

  case platformArch (targetPlatform (hsc_dflags hsc_env)) of
    -- FIXME: we don't initialize anything with the JS interpreter.
    -- Perhaps we should load preload packages. We'll load them on demand
    -- anyway.
    ArchJavaScript -> return pls0

    _ -> do
      -- (a) initialise the C dynamic linker
      initObjLinker interp


      -- (b) Load packages from the command-line (Note [preload packages])
      pls <- unitEnv_foldWithKey (\k u env -> k >>= \pls' -> loadPackages' interp (hscSetActiveUnitId u hsc_env) (preloadUnits (homeUnitEnv_units env)) pls') (return pls0) (hsc_HUG hsc_env)

      -- steps (c), (d) and (e)
      loadCmdLineLibs' interp hsc_env pls


loadCmdLineLibs :: SafeInterp -> HscEnv -> IO ()
loadCmdLineLibs interp0 hsc_env = do
  initLoaderState interp0 hsc_env
  modifyLoaderState_ interp0 $ \interp pls ->
    loadCmdLineLibs' interp hsc_env pls


loadCmdLineLibs' :: Interp -> HscEnv -> LoaderState -> IO LoaderState
loadCmdLineLibs' interp hsc_env pls = snd <$>
    foldM
      (\(done', pls') cur_uid ->  load done' cur_uid pls')
      (Set.empty, pls)
      (hsc_all_home_unit_ids hsc_env)

  where
    load :: Set.Set UnitId -> UnitId -> LoaderState -> IO (Set.Set UnitId, LoaderState)
    load done uid pls | uid `Set.member` done = return (done, pls)
    load done uid pls = do
      let hsc' = hscSetActiveUnitId uid hsc_env
      -- Load potential dependencies first
      (done', pls') <- foldM (\(done', pls') uid -> load done' uid pls') (done, pls)
                          (Set.toList (homeUnitDepends (hsc_units hsc')))
      pls'' <- loadCmdLineLibs'' interp hsc' pls'
      return $ (Set.insert uid done', pls'')

loadCmdLineLibs''
  :: Interp
  -> HscEnv
  -> LoaderState
  -> IO LoaderState
loadCmdLineLibs'' interp hsc_env pls =
  do

      let dflags@(DynFlags { ldInputs = cmdline_ld_inputs
                           , libraryPaths = lib_paths_base})
            = hsc_dflags hsc_env
      let logger = hsc_logger hsc_env
      let ld_config = configureLd dflags

      -- (c) Link libraries from the command-line
      let minus_ls_1 = [ lib | Option ('-':'l':lib) <- cmdline_ld_inputs ]

      -- On Windows we want to add libpthread by default just as GCC would.
      -- However because we don't know the actual name of pthread's dll we
      -- need to defer this to the locateLib call so we can't initialize it
      -- inside of the rts. Instead we do it here to be able to find the
      -- import library for pthreads. See #13210.
      let platform = targetPlatform dflags
          os       = platformOS platform
          minus_ls = case os of
                       OSMinGW32 -> "pthread" : minus_ls_1
                       _         -> minus_ls_1
      -- See Note [Fork/Exec Windows]
      gcc_paths <- getGCCPaths logger platform ld_config

      lib_paths_env <- addEnvPaths "LIBRARY_PATH" lib_paths_base

      maybePutStrLn logger "Search directories (user):"
      maybePutStr logger (unlines $ map ("  "++) lib_paths_env)
      maybePutStrLn logger "Search directories (gcc):"
      maybePutStr logger (unlines $ map ("  "++) gcc_paths)

      libspecs
        <- mapM (locateLib interp hsc_env False [] lib_paths_env gcc_paths) minus_ls

      -- (d) Link .o files from the command-line
      classified_ld_inputs <- mapM (classifyLdInput logger platform)
                                [ f | FileOption _ f <- cmdline_ld_inputs ]

      -- (e) Link any MacOS frameworks
      let platform = targetPlatform dflags
      let (framework_paths, frameworks) =
            if platformUsesFrameworks platform
             then (frameworkPaths dflags, cmdlineFrameworks dflags)
              else ([],[])

      -- Finally do (c),(d),(e)
      let cmdline_lib_specs = catMaybes classified_ld_inputs
                           ++ libspecs
                           ++ map Framework frameworks
      if null cmdline_lib_specs
         then return pls
         else interpUninterruptibleMask_ interp $ do
           -- Add directories to library search paths, this only has an effect
           -- on Windows. On Unix OSes this function is a NOP.
           let all_paths = let paths = takeDirectory (pgm_c dflags)
                                     : framework_paths
                                    ++ lib_paths_base
                                    ++ [ takeDirectory dll | DLLPath dll <- libspecs ]
                           in nub $ map normalise paths
           let lib_paths = nub $ lib_paths_base ++ gcc_paths
           all_paths_env <- addEnvPaths "LD_LIBRARY_PATH" all_paths
           pathCache <- mapM (addLibrarySearchPath interp) all_paths_env

           let merged_specs = mergeStaticObjects cmdline_lib_specs
           pls1 <- foldM (preloadLib interp hsc_env lib_paths framework_paths) pls
                         merged_specs

           maybePutStr logger "final link ... "
           ok <- resolveObjs interp

           -- DLLs are loaded, reset the search paths
           mapM_ (removeLibrarySearchPath interp) $ reverse pathCache

           if succeeded ok then maybePutStrLn logger "done"
           else throwGhcExceptionIO (ProgramError "linking extra libraries/objects failed")

           return pls1

-- | Merge runs of consecutive of 'Objects'. This allows for resolution of
-- cyclic symbol references when dynamically linking. Specifically, we link
-- together all of the static objects into a single shared object, avoiding
-- the issue we saw in #13786.
mergeStaticObjects :: [LibrarySpec] -> [LibrarySpec]
mergeStaticObjects specs = go [] specs
  where
    go :: [FilePath] -> [LibrarySpec] -> [LibrarySpec]
    go accum (Objects objs : rest) = go (objs ++ accum) rest
    go accum@(_:_) rest = Objects (reverse accum) : go [] rest
    go [] (spec:rest) = spec : go [] rest
    go [] [] = []

{- Note [preload packages]
   ~~~~~~~~~~~~~~~~~~~~~~~
Why do we need to preload packages from the command line?  This is an
explanation copied from #2437:

I tried to implement the suggestion from #3560, thinking it would be
easy, but there are two reasons we link in packages eagerly when they
are mentioned on the command line:

  * So that you can link in extra object files or libraries that
    depend on the packages. e.g. ghc -package foo -lbar where bar is a
    C library that depends on something in foo. So we could link in
    foo eagerly if and only if there are extra C libs or objects to
    link in, but....

  * Haskell code can depend on a C function exported by a package, and
    the normal dependency tracking that TH uses can't know about these
    dependencies. The test ghcilink004 relies on this, for example.

I conclude that we need two -package flags: one that says "this is a
package I want to make available", and one that says "this is a
package I want to link in eagerly". Would that be too complicated for
users?
-}

classifyLdInput :: Logger -> Platform -> FilePath -> IO (Maybe LibrarySpec)
classifyLdInput logger platform f
  | isObjectFilename platform f = return (Just (Objects [f]))
  | isDynLibFilename platform f = return (Just (DLLPath f))
  | otherwise          = do
        logInfo logger
            $ withPprStyle defaultUserStyle
            (text ("Warning: ignoring unrecognised input `" ++ f ++ "'"))
        return Nothing

preloadLib
  :: Interp
  -> HscEnv
  -> [String]
  -> [String]
  -> LoaderState
  -> LibrarySpec
  -> IO LoaderState
preloadLib interp hsc_env lib_paths framework_paths pls lib_spec = do
  maybePutStr logger ("Loading object " ++ showLS lib_spec ++ " ... ")
  case lib_spec of
    BytecodeLibrary bco_lib -> do
      loadBytecodeLibrary hsc_env interp pls bco_lib
    Objects static_ishs -> do
      (b, pls1) <- preload_statics lib_paths static_ishs
      maybePutStrLn logger (if b  then "done" else "not found")
      return pls1

    Archive static_ish -> do
      b <- preload_static_archive lib_paths static_ish
      maybePutStrLn logger (if b  then "done" else "not found")
      return pls

    DLL dll_unadorned -> do
      maybe_errstr <- loadDLLs interp [platformSOName platform dll_unadorned]
      case maybe_errstr of
         Right _ -> maybePutStrLn logger "done"
         Left mm | platformOS platform /= OSDarwin ->
           preloadFailed mm lib_paths lib_spec
         Left mm | otherwise -> do
           -- As a backup, on Darwin, try to also load a .so file
           -- since (apparently) some things install that way - see
           -- ticket #8770.
           let libfile = ("lib" ++ dll_unadorned) <.> "so"
           err2 <- loadDLLs interp [libfile]
           case err2 of
             Right _ -> maybePutStrLn logger "done"
             Left _  -> preloadFailed mm lib_paths lib_spec
      return pls

    DLLPath dll_path -> do
      do maybe_errstr <- loadDLLs interp [dll_path]
         case maybe_errstr of
            Right _ -> maybePutStrLn logger "done"
            Left mm -> preloadFailed mm lib_paths lib_spec
         return pls

    Framework framework ->
      if platformUsesFrameworks (targetPlatform dflags)
      then do maybe_errstr <- loadFramework interp framework_paths framework
              case maybe_errstr of
                 Nothing -> maybePutStrLn logger "done"
                 Just mm -> preloadFailed mm framework_paths lib_spec
              return pls
      else throwGhcExceptionIO (ProgramError "preloadLib Framework")

  where
    dflags = hsc_dflags hsc_env
    logger = hsc_logger hsc_env

    platform = targetPlatform dflags

    preloadFailed :: String -> [String] -> LibrarySpec -> IO ()
    preloadFailed sys_errmsg paths spec
       = do maybePutStr logger "failed.\n"
            throwGhcExceptionIO $
              CmdLineError (
                    "user specified .o/.so/.DLL could not be loaded ("
                    ++ sys_errmsg ++ ")\nWhilst trying to load:  "
                    ++ showLS spec ++ "\nAdditional directories searched:"
                    ++ (if null paths then " (none)" else
                        intercalate "\n" (map ("   "++) paths)))

    -- Not interested in the paths in the static case.
    preload_statics _paths names
       = do b <- or <$> mapM doesFileExist names
            if not b then return (False, pls)
                     else if interpreterDynamic interp
                             then  do pls1 <- dynLoadObjs interp hsc_env pls names
                                      return (True, pls1)
                             else  do mapM_ (loadObj interp) names
                                      return (True, pls)

    preload_static_archive _paths name
       = do b <- doesFileExist name
            if not b then return False
                     else do if interpreterDynamic interp
                                 then throwGhcExceptionIO $
                                      CmdLineError dynamic_msg
                                 else loadArchive interp name
                             return True
      where
        dynamic_msg = unlines
          [ "User-specified static library could not be loaded ("
            ++ name ++ ")"
          , "Loading static libraries is not supported in this configuration."
          , "Try using a dynamic library instead."
          ]

initLinkDepsOpts :: HscEnv -> LinkDepsOpts
initLinkDepsOpts hsc_env = opts
  where
    opts = LinkDepsOpts
            { ldObjSuffix   = objectSuf dflags
            , ldForceDyn    = sTargetRTSLinkerOnlySupportsSharedLibs $ settings dflags
            , ldUnitEnv     = hsc_unit_env hsc_env
            , ldPprOpts     = initSDocContext dflags defaultUserStyle
            , ldFinderCache = hsc_FC hsc_env
            , ldFinderOpts  = initFinderOpts dflags
            , ldUseByteCode = gopt Opt_UseBytecodeRatherThanObjects dflags
            , ldMsgOpts     = initIfaceMessageOpts dflags
            , ldWays        = ways dflags
            , ldGetDependencies = get_reachable_nodes hsc_env
            , ldLoadByteCode
            }
    dflags = hsc_dflags hsc_env

    ldLoadByteCode mod locn = do
      bytecode_linkable <-  findBytecodeLinkableMaybe hsc_env locn
      case bytecode_linkable of
        Nothing -> findWholeCoreBindings hsc_env mod
        Just bco -> return (Just bco)

findWholeCoreBindings :: HscEnv -> Module -> IO (Maybe Linkable)
findWholeCoreBindings hsc_env mod = do
      _ <- initIfaceLoad hsc_env $
             loadInterface (text "get_reachable_nodes" <+> parens (ppr mod))
                 mod ImportBySystem
      EPS {eps_iface_bytecode} <- hscEPS hsc_env
      sequence (lookupModuleEnv eps_iface_bytecode mod)


findBytecodeLinkableMaybe :: HscEnv -> ModLocation -> IO (Maybe Linkable)
findBytecodeLinkableMaybe hsc_env locn = do
  let bytecode_fn = ml_bytecode_file locn
  exists <- doesFileExist bytecode_fn
  if not exists
    then return Nothing
    else do
      bco <- readBinByteCode hsc_env bytecode_fn
      return $ Just $ mkModuleByteCodeLinkable bco

get_reachable_nodes :: HscEnv -> [Module] -> IO ([Module], UniqDSet UnitId)
get_reachable_nodes hsc_env mods

  -- Fallback case if the ModuleGraph has not been initialised by the user.
  -- This can happen if is the user is loading plugins or doing something else very
  -- early in the compiler pipeline.
  | isEmptyMG (hsc_mod_graph hsc_env)
  = do
      mg <- downsweepInstalledModules hsc_env mods
      go mg

  | otherwise
  = go (hsc_mod_graph hsc_env)

  where
    unit_env = hsc_unit_env hsc_env
    mkModuleNk m = ModNodeKeyWithUid (GWIB (moduleName m) NotBoot) (moduleUnitId m)

    hmgModKey mg m
      | let k = NodeKey_Module (mkModuleNk m)
      , mgMember mg k = k
      | otherwise = NodeKey_ExternalUnit (moduleUnitId m)

    -- The main driver for getting dependencies, which calls the given
    -- functions to compute the reachable nodes.
    go :: ModuleGraph -> IO ([Module], UniqDSet UnitId)
    go mg = do
        let mod_keys = map (hmgModKey mg) mods
            all_reachable = mod_keys ++ map mkNodeKey (mgReachableLoop mg mod_keys)
        (mods_s, pkgs_s) <- partitionEithers <$> mapMaybeM get_mod_info all_reachable
        return (mods_s, mkUniqDSet pkgs_s)

    get_mod_info :: NodeKey -> IO (Maybe (Either Module UnitId))
    get_mod_info (NodeKey_Module m@(ModNodeKeyWithUid gwib uid)) =
      lookupHug (ue_home_unit_graph unit_env) uid (gwib_mod gwib) >>= \case
        Just hmi -> return $ Just (Left  (mi_module (hm_iface hmi)))
        Nothing -> return (Just (Left (mnkToModule m)))
    get_mod_info (NodeKey_ExternalUnit uid) = return (Just (Right uid))
    get_mod_info _ = return Nothing


{- **********************************************************************

              Loading a Decls statement

  ********************************************************************* -}

-- | Load the dependencies of a linkable, and then load the linkable itself.
loadDecls :: SafeInterp -> HscEnv -> SrcSpan -> Linkable -> IO ([LinkableUsage], PkgsLoaded)
loadDecls interp0 hsc_env span linkable = do
    -- Initialise the linker (if it's not been done already)
    initLoaderState interp0 hsc_env

    -- Take lock for the actual work.
    (ok, ok2, links_needed, units_needed) <- modifyLoaderState interp0 $ \interp pls0 -> do
      -- Link the packages and modules required
      (pls, ok, links_needed, units_needed) <- loadDependencies interp hsc_env pls0 span needed_mods
      (pls2, ok2) <- if failed ok
        then return (pls, Failed)
        else loadInternalModuleLinkables interp hsc_env pls [linkable]
      return (pls2, (ok, ok2, links_needed, units_needed))

    when (failed ok) $
      throwGhcExceptionIO (ProgramError "could not load dependencies for decls")
    when (failed ok2) $
      throwGhcExceptionIO (ProgramError "could not load linkable for decls")
    return (links_needed, units_needed)
  where
    cbcs = linkableBCOs linkable

    free_names = uniqDSetToList $
      foldl'
        (\acc cbc -> foldl' (\acc' bco -> bcoFreeNames bco `unionUniqDSets` acc') acc (bc_bcos cbc))
        emptyUniqDSet cbcs

    needed_mods :: [Module]
    needed_mods = [ nameModule n | n <- free_names,
                    isExternalName n,       -- Names from other modules
                    not (isWiredInName n)   -- Exclude wired-in names
                  ]                         -- (see note below)
    -- Exclude wired-in names because we may not have read
    -- their interface files, so getLinkDeps will fail
    -- All wired-in names are in the base package, which we link
    -- by default, so we can safely ignore them here.

{- **********************************************************************

              Loading a single module

  ********************************************************************* -}

loadModule :: SafeInterp -> HscEnv -> Module -> IO ()
loadModule interp0 hsc_env mod = do
  initLoaderState interp0 hsc_env
  ok <- modifyLoaderState interp0 $ \interp pls -> do
    (pls', ok, _, _) <- loadDependencies interp hsc_env pls noSrcSpan [mod]
    return (pls', ok)
  when (failed ok) $
    throwGhcExceptionIO (ProgramError "could not load module")

{- **********************************************************************

                Link some linkables
        The linkables may consist of a mixture of
        byte-code modules and object modules

  ********************************************************************* -}

-- | Which closures from a Linkable to add to the 'ClosureEnv' in the 'LoaderState'
data KeepModuleLinkableDefinitions = KeepAllDefinitions -- ^ Keep all definitions
                                   | KeepExternalDefinitions -- ^ Only keep external definitions

-- | Interpret a 'KeepModuleLinkableDefinitions' specification to a predictate on 'Name'
keepDefinitions :: KeepModuleLinkableDefinitions -> (Name -> Bool)
keepDefinitions KeepAllDefinitions = const True
keepDefinitions KeepExternalDefinitions = isExternalName

{- Note [Automatically reloading stale linkables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A loaded bytecode module is safe to reuse only while it and the modules it was
linked against agree with the code supplied by the caller. Linked BCOs contain
direct references to closures, so replacing only a changed module can leave
stale references in other modules.

For example:

-- A.hs
f = 1

-- B.hs
import A
g = f + 1

After loading A and B, change A so that f = 2 and recompile it. B does
not need to be recompiled, but its loaded BCO still refers to the old
closure for f. The next splice should see f = 2 and g = 3. To get the
correct result, we have to *reload* B, even though we didn't need to
recompile it.

The GHC driver calls unload before each upsweep, which unloads everything, so
this situation does not arise during an ordinary GHCi reload - the next load
would reload everything.

API clients such as HLS may instead want to keep the loader state while
recompiling individual modules. Forcing them to unload everything or carefully keep track
of the things they need to unload is not ideal. However, in GHC we can
automatically handle unloading stale linkables.

The rest of this note describes how we accomplish this.

- For each loaded bytecode module, loaded_deps records its dependencies (the
modules where the external free names of its BCOs come from).
- get_link_deps compares the hash of each loaded module with the linkable in the
current home unit graph. When the hash is different, we must reload.
- Modules with no entry in the home unit graph, as in one-shot mode, are
trusted: we have nothing to compare them against, and one-shot mode doesn't do
reloads.

Reloading the changed module is not enough: every loaded bytecode module
that transitively refers to it must be reloaded as well, or it would keep
its references to the old code.

Object code is coarser, we can't walk over object code to see exactly which
other modules it references, so we use the module dependency graph as an
overapproximation: an object can only reference symbols of modules it
transitively imports. So when a changed module was loaded as object code, we
also reload every loaded object module of this link that transitively depends
on it.

Before loading a replacement, loadModuleLinkables calls dropModules to
remove the old module and its loaded dependents. Both are done within the
lock, so the replacement is atomic.

Old bytecode is dropped from the Loader state and can be collected once no
running computation refers to it.

Object files are purged or unloaded, depending on -funload-strategy, and code
that still refers to them keeps working. When the interpreter uses dynamic
linking we don't do either, the replacement is loaded as a new library and
shadows the old one.
See Note [Unloading vs purging objects]

When a module is dropped, its entries in the static pointer table are dropped
via loaded_spt_keys, which records the keys that were inserted by that module.
Object code manages its own entries with initialisers and finalisers. A purged
object keeps its entries. This is fine because its code stays alive, and
lookups find the replacement's entries first.

No loaded_deps entry is created for an interactive module, and interactive
modules are never dropped: we don't keep their linkables around so they can't be
reloaded. This should be fine because the old code is kept alive by the old
bindings, and new statements are linked against the new code.
-}

-- | Remove the given modules and every loaded module that transitively
-- refers to them.
-- See Note [Automatically reloading stale linkables]
dropModules :: Interp -> ModuleSet -> LoaderState -> IO LoaderState
dropModules interp mods pls = do
  let victims = loadedDependentsClosure pls mods
      victim_list = moduleSetElts victims
      victim_usages = mapMaybe (lookupModuleEnv (bcos_loaded pls)) victim_list
                   ++ mapMaybe (lookupModuleEnv (objs_loaded pls)) victim_list
      keep_name :: (Name, a) -> Bool
      keep_name (n, _) = not (isExternalName n)
                      || not (nameModule n `elemModuleSet` victims)
      drop_bytecode_state bs = bs
        { bco_linker_env = (bco_linker_env bs)
            { closure_env = filterNameEnv keep_name (closure_env (bco_linker_env bs))
            , itbl_env    = filterNameEnv keep_name (itbl_env (bco_linker_env bs))
            , addr_env    = filterNameEnv keep_name (addr_env (bco_linker_env bs))
            }
        , bco_linked_breaks = (bco_linked_breaks bs)
            { breakarray_env = delModuleEnvList (breakarray_env (bco_linked_breaks bs)) victim_list
            , ccs_env        = delModuleEnvList (ccs_env (bco_linked_breaks bs)) victim_list
            }
        }

  let victim_objs = nubOrd (concatMap linkableUsageObjs victim_usages)
  dropLinkableObjs interp victim_objs
  when (not (null victim_objs)) $
    purgeLookupSymbolCache interp

  mapM_ (removeSptEntry interp)
    (concat (mapMaybe (lookupModuleEnv (loaded_spt_keys pls)) victim_list))

  return $! pls
    { bcos_loaded = delModuleEnvList (bcos_loaded pls) victim_list
    , objs_loaded = delModuleEnvList (objs_loaded pls) victim_list
    , loaded_deps = delModuleEnvList (loaded_deps pls) victim_list
    , loaded_spt_keys = delModuleEnvList (loaded_spt_keys pls) victim_list
    , bco_loader_state =
        modifyHomePackageBytecodeState (bco_loader_state pls) drop_bytecode_state
    }

-- See Note [Unloading vs purging objects] in GHC.Runtime.Interpreter
dropLinkableObjs :: Interp -> [FilePath] -> IO ()
dropLinkableObjs interp objs
  | interpreterDynamic interp = return ()
  | otherwise
  = case interpUnloadStrategy interp of
      UnloadStrategyUnload -> mapM_ (unloadObj interp) objs
      UnloadStrategyPurge  -> mapM_ (purgeObj interp) objs

-- | Load a linkable from a module, and add all the names from the linkable into the
-- closure environment.
loadInternalModuleLinkables :: Interp -> HscEnv -> LoaderState -> [Linkable] -> IO (LoaderState, SuccessFlag)
loadInternalModuleLinkables interp hsc_env pls linkables  =
  loadModuleLinkables interp hsc_env pls KeepAllDefinitions emptyModuleSet linkables

loadModuleLinkables :: Interp -> HscEnv -> LoaderState -> KeepModuleLinkableDefinitions -> ModuleSet -> [Linkable] -> IO (LoaderState, SuccessFlag)
loadModuleLinkables interp hsc_env pls keep_spec to_drop linkables
  = interpUninterruptibleMask_ interp $ do  -- don't want to be interrupted by ^C in here

        debugTraceMsg (hsc_logger hsc_env) 3 $
          hang (text "Loading module linkables") 2 $ vcat [
            hang (text "Objects:") 2 (vcat (ppr <$> objs)),
            hang (text "Bytecode:") 2 (vcat (ppr <$> bcos))
          ]

        -- Drop stale modules before loading their replacements.
        -- See Note [Automatically reloading stale linkables]
        pls0 <- if isEmptyModuleSet stale
                  then return pls
                  else dropModules interp stale pls

                -- Load objects first; they can't depend on BCOs
        (pls1, ok_flag) <- loadObjects interp hsc_env pls0 objs

        if failed ok_flag then
                return (pls1, Failed)
          else do
                pls2 <- dynLinkBCOs interp pls1 keep_spec bcos
                return (pls2, Succeeded)
  where
    (objs, bcos) = partitionLinkables linkables
    stale = unionModuleSet to_drop $ mkModuleSet
      [ m
      | l <- linkables
      , let m = linkableModule l
      , not (isInteractiveModule m)
      , elemModuleEnv m (bcos_loaded pls) || elemModuleEnv m (objs_loaded pls)
      , not (linkableInSet l (bcos_loaded pls) || linkableInSet l (objs_loaded pls))
      ]


linkableInSet :: Linkable -> LinkableSet LinkableUsage -> Bool
linkableInSet l objs_loaded =
  case lookupModuleEnv objs_loaded (linkableModule l) of
        Nothing -> False
        Just m  -> linkableHash l == linkableHash m


{- **********************************************************************

                The object-code linker

  ********************************************************************* -}

-- | Load the object files and link them
--
-- If the interpreter uses dynamic-linking, build a shared library and load it.
-- Otherwise, use the RTS linker.
loadObjects
  :: Interp
  -> HscEnv
  -> LoaderState
  -> [Linkable]
  -> IO (LoaderState, SuccessFlag)
loadObjects interp hsc_env pls objs = do
        let objs'                    = map (interpLinkable interp) objs
            (objs_loaded', new_objs) = rmDupLinkables (objs_loaded pls) objs'
            pls1                     = pls { objs_loaded = objs_loaded' }
            wanted_objs              = concatMap linkableObjs new_objs

        if interpreterDynamic interp
            then do pls2 <- dynLoadObjs interp hsc_env pls1 wanted_objs
                    return (pls2, Succeeded)
            else do loaded <- newIORef []
                    let load obj = loadObj interp obj >> modifyIORef' loaded (obj :)
                        undo     = readIORef loaded >>= mapM_ (unloadObj interp)

                    -- Link them all together
                    ok <- (mapM_ load wanted_objs >> resolveObjs interp)
                            `onException` undo

                    if succeeded ok then
                            return (pls1, Succeeded)
                      else do
                            undo
                            return (pls, Failed)


-- | Create a shared library containing the given object files
mkDynLoadLib :: HscEnv -> (Ways -> Ways) -> [(FilePath, String)] ->[UnitId] -> [FilePath] -> IO (Maybe (FilePath, FilePath, String))
mkDynLoadLib      _  _  _ _  []   = return Nothing
mkDynLoadLib hsc_env modify_ways temp_sos dep_uids objs = do
    let unit_env = hsc_unit_env hsc_env
    let dflags   = hsc_dflags hsc_env
    let logger   = hsc_logger hsc_env
    let tmpfs    = hsc_tmpfs hsc_env
    let platform = ue_platform unit_env
    let minus_ls = [ lib | Option ('-':'l':lib) <- ldInputs dflags ]
    let minus_big_ls = [ lib | Option ('-':'L':lib) <- ldInputs dflags ]
    (soFile, libPath , libName) <-
      newTempLibName logger tmpfs (tmpDir dflags) TFL_CurrentModule (platformSOExt platform)
    let
        dflags2 = dflags {
                      -- We don't want the original ldInputs in
                      -- (they're already linked in), but we do want
                      -- to link against previous dynLoadObjs
                      -- libraries if there were any, so that the linker
                      -- can resolve dependencies when it loads this
                      -- library.
                      ldInputs =
                           concatMap (\l -> [ Option ("-l" ++ l) ])
                                     (nub $ snd <$> temp_sos)
                        ++ concatMap (\lp -> Option ("-L" ++ lp)
                                          : if useXLinkerRPath dflags (platformOS platform)
                                            then [ Option "-Xlinker"
                                                 , Option "-rpath"
                                                 , Option "-Xlinker"
                                                 , Option lp ]
                                            else [])
                                     (nub $ fst <$> temp_sos)
                        ++ concatMap
                             (\lp -> Option ("-L" ++ lp)
                                  : if useXLinkerRPath dflags (platformOS platform)
                                    then [ Option "-Xlinker"
                                         , Option "-rpath"
                                         , Option "-Xlinker"
                                         , Option lp ]
                                    else [])
                             minus_big_ls
                        -- See Note [-Xlinker -rpath vs -Wl,-rpath]
                        ++ map (\l -> Option ("-l" ++ l)) minus_ls,


                      -- Add -l options and -L options from dflags.
                      --
                      -- When running TH for a non-dynamic way, we still
                      -- need to make -l flags to link against the dynamic
                      -- libraries, so we need to add WayDyn to ways.
                      --
                      -- Likewise if loading if the profiled way then need to
                      -- add WayProf.
                      targetWays_ = let ws = Set.singleton WayDyn
                                     in modify_ways ws,
                      outputFile_ = Just soFile
                  }
    -- link all "loaded packages" so symbols in those can be resolved
    -- Note: We are loading packages with local scope, so to see the
    -- symbols in this link we must link all loaded packages again.
    linkDynLib logger tmpfs dflags2 unit_env objs dep_uids

    return (Just (soFile, libPath, libName))

-- | Load a shared library containing the given object files
dynLoadObjs :: Interp -> HscEnv -> LoaderState -> [FilePath] -> IO LoaderState
dynLoadObjs interp hsc_env pls objs = do
  mdynlib <- mkDynLoadLib hsc_env modify_ways (temp_sos pls) (map loaded_pkg_uid $ eltsUDFM (pkgs_loaded pls)) objs
  case mdynlib of
     Nothing -> return pls
     Just (soFile, libPath, libName) -> do
       -- if we got this far, extend the lifetime of the library file
       changeTempFilesLifetime (hsc_tmpfs hsc_env) TFL_GhcSession [soFile]
       m <- loadDLLs interp [soFile]
       case m of
         Right _ -> return $! pls { temp_sos = (libPath, libName) : temp_sos pls }
         Left err -> linkFail msg (text err)
  where
    msg = "GHC.Linker.Loader.dynLoadObjs: Loading temp shared object failed"

    modify_ways = if interpreterProfiled interp
                        then addWay WayProf
                        else id

rmDupLinkables :: LinkableSet LinkableUsage  -- ^ Already loaded
               -> [Linkable]    -- ^ New linkables
               -> (LinkableSet LinkableUsage,  -- New loaded set (including new ones)
                   [Linkable])  -- New linkables (excluding dups)
rmDupLinkables already ls
  = go already [] ls
  where
    go !already extras [] = (already, extras)
    go !already extras (l:ls)
        | linkableInSet l already = go already     extras     ls
        | otherwise               = go (extendModuleEnv already (linkableModule l) $! mkLinkableUsage l) (l:extras) ls

{- **********************************************************************

                The byte-code linker

  ********************************************************************* -}


-- | The modules where the external free names of a linkable's BCOs come
-- from. These are the edges in loaded_deps.
linkableLinkDeps :: Linkable -> ModuleSet
linkableLinkDeps l = mkModuleSet
  [ nameModule n
  | cbc <- linkableBCOs l
  , bco <- Foldable.toList (bc_bcos cbc)
  , n <- uniqDSetToList (bcoFreeNames bco)
  , isExternalName n
  , not (isWiredInName n)
  , nameModule n /= linkableModule l
  ]

dynLinkBCOs :: Interp -> LoaderState -> KeepModuleLinkableDefinitions -> [Linkable] -> IO LoaderState
dynLinkBCOs interp pls keep_spec bcos = do

        let (bcos_loaded', new_bcos) = rmDupLinkables (bcos_loaded pls) bcos
            loaded_deps'             = extendModuleEnvList (loaded_deps pls)
                                         [ (linkableModule l, linkableLinkDeps l)
                                         | l <- new_bcos
                                         , not (isInteractiveModule (linkableModule l)) ]
            loaded_spt_keys'         = extendModuleEnvList (loaded_spt_keys pls)
                                         [ (linkableModule l, ks)
                                         | l <- new_bcos
                                         , not (isInteractiveModule (linkableModule l))
                                         , let ks = [ fpr
                                                    | cbc <- linkableBCOs l
                                                    , SptEntry _ fpr <- bc_spt_entries cbc ]
                                         , not (null ks) ]
            pls1                     = pls { bcos_loaded = bcos_loaded'
                                           , loaded_deps = loaded_deps'
                                           , loaded_spt_keys = loaded_spt_keys' }

            cbcs :: [CompiledByteCode]
            cbcs = concatMap linkableBCOs new_bcos
        bco_state <- dynLinkCompiledByteCode interp (pkgs_loaded pls) (bco_loader_state pls) traverseHomePackageBytecodeState keep_spec cbcs
        return $! pls1 { bco_loader_state = bco_state }

dynLinkCompiledByteCode :: Interp
                        -> PkgsLoaded
                        -> BytecodeLoaderState
                        -> BytecodeLoaderStateTraverser IO  -- ^ The traverser tells us to update home package bytecode state or external package bytecode state
                        -> KeepModuleLinkableDefinitions
                        -> [CompiledByteCode]
                        -> IO BytecodeLoaderState
dynLinkCompiledByteCode interp pkgs_loaded whole_bytecode_state traverse_bytecode_state keep_spec cbcs = do
        st1 <- traverse_bytecode_state whole_bytecode_state $ \bytecode_state -> do
          let
              le1 = bco_linker_env bytecode_state
              lb1 = bco_linked_breaks bytecode_state
          ie2 <- linkITbls interp (itbl_env le1) (concatMap bc_itbls cbcs)
          ae2 <- foldlM (\env cbc -> allocateTopStrings interp (bc_strs cbc) env) (addr_env le1) cbcs
          be2 <- allocateBreakArrays interp (breakarray_env lb1) (catMaybes $ map bc_breaks cbcs)
          ce2 <- allocateCCS         interp (ccs_env lb1)        (catMaybes $ map bc_breaks cbcs)
          let le2 = le1 { itbl_env = ie2, addr_env = ae2 }
          let lb2 = lb1 { breakarray_env = be2, ccs_env = ce2 }
          return $! bytecode_state { bco_linker_env = le2, bco_linked_breaks = lb2 }

        -- mask, so we are sure to free/finalize the name_and_refs.
        new_binds <- mask_ $ do
          -- NB: Important to pass the whole bytecode loader state to linkSomeBCOs so that you can find Names in local
          -- and external packages.
          names_and_refs <- linkSomeBCOs interp pkgs_loaded st1 cbcs

          -- We only want to add the external ones to the ClosureEnv
          let (to_add, to_drop) = partition (keepDefinitions keep_spec . fst) names_and_refs
          -- Wrap finalizers on the ones we want to keep.
          new_binds <- makeForeignNamedHValueRefs interp to_add

          -- Release any HValueRefs we're not going to add
          -- Done last because interruptible while waiting for response.
          freeHValueRefs interp (map snd to_drop)

          return new_binds

        traverse_bytecode_state st1 $ \bytecode_state -> do
          let ce2 = extendClosureEnv (closure_env (bco_linker_env bytecode_state)) new_binds
          -- Add SPT entries
          mapM_ (linkSptEntry interp ce2) (concatMap bc_spt_entries cbcs)
          -- Load HPC modules
          mapM_ (linkHpcEntry interp . bc_hpc_info) cbcs
          return $! bytecode_state { bco_linker_env = (bco_linker_env bytecode_state) { closure_env = ce2 } }

-- | Register SPT entries for this module in the interpreter
-- Assumes that the name from the SPT has already been loaded into the interpreter.
linkSptEntry :: Interp -> ClosureEnv -> SptEntry -> IO ()
linkSptEntry interp ce (SptEntry name fpr) = do
  case lookupNameEnv ce name of
    -- The SPT entries only point to locally defined names, which should have already been
    -- loaded into the interpreter before this function is called.
    Nothing -> pprPanic "linkSptEntry" (ppr name)
    Just (_, hval) -> addSptEntry interp fpr hval

linkHpcEntry :: Interp -> Strict.Maybe ByteCodeHpcInfo -> IO ()
linkHpcEntry _interp Strict.Nothing = pure ()
linkHpcEntry interp (Strict.Just info) = do
  addHpcModule interp
    (bchi_module_name info)
    (bchi_tick_count info)
    (bchi_hash info)
    (bchi_tickbox_name info)

-- Link a bunch of BCOs and return references to their values
linkSomeBCOs :: Interp
             -> PkgsLoaded
             -> BytecodeLoaderState
             -> [CompiledByteCode]
             -> IO [(Name,HValueRef)]
                        -- The returned HValueRefs are associated 1-1 with
                        -- the incoming unlinked BCOs.  Each gives the
                        -- value of the corresponding unlinked BCO

linkSomeBCOs interp pkgs_loaded bytecode_state mods = foldr fun do_link mods []
 where
  fun CompiledByteCode{..} inner accum =
    inner (Foldable.toList bc_bcos : accum)

  do_link [] = return []
  do_link mods = do
    let names = map mkBCOName flat
        flat = [ bco | bcos <- mods, bco <- bcos ]
        unl_objs = filter isUnliftedObj flat
        lif_objs = filter (not . isUnliftedObj) flat
        unl_objs_ix = mkNameEnv (zipWith mkBCOIx [0..] unl_objs)
        lif_objs_ix = mkNameEnv (zipWith mkBCOIx [0..] lif_objs)
        bco_ix = plusNameEnv unl_objs_ix lif_objs_ix
    resolved <- sequence [ linkBCO interp pkgs_loaded bytecode_state bco_ix bco | bco <- flat ]
    hvrefs   <- createBCOs interp resolved
    return (zip names hvrefs)

  mkBCOName UnlinkedBCO{unlinkedBCOName}
    = unlinkedBCOName
  mkBCOName UnlinkedStaticCon{unlinkedStaticConName}
    = unlinkedStaticConName

  mkBCOIx ix
    UnlinkedBCO{unlinkedBCOName}
    = (unlinkedBCOName, BCOIx ix)
  mkBCOIx ix
    UnlinkedStaticCon
      { unlinkedStaticConName
      , unlinkedStaticConIsUnlifted }
    | unlinkedStaticConIsUnlifted
    = (unlinkedStaticConName, UnliftedStaticConIx ix)
    | otherwise
    = (unlinkedStaticConName, LiftedStaticConIx ix)

  isUnliftedObj = \case
      UnlinkedStaticCon{..} -> unlinkedStaticConIsUnlifted
      _                     -> False

-- | Useful to apply to the result of 'linkSomeBCOs'
makeForeignNamedHValueRefs
  :: Interp -> [(Name,HValueRef)] -> IO [(Name,ForeignHValue)]
makeForeignNamedHValueRefs interp bindings =
  mapM (\(n, hvref) -> (n,) <$> mkFinalizedHValue interp hvref) bindings

linkITbls :: Interp -> ItblEnv -> [(Name, ConInfoTable)] -> IO ItblEnv
linkITbls interp = foldlM $ \env (nm, itbl) -> do
  r <- interpCmd interp $ MkConInfoTable itbl
  evaluate $ extendNameEnv env nm (nm, ItblPtr r)

{- **********************************************************************

                Unload some object modules

  ********************************************************************* -}

{- Note [LoaderState may lag the interpreter]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Since the external interpreter stopped dying on exceptions, a command can take
effect in the interpreter and still have its result rolled back here: every
caller runs under modifyLoaderState, which restores the pre-command state when
the action throws.

That is safe in the loading direction, because the LoaderState then describes
*less* than is actually loaded and the load commands are idempotent, so redoing
them converges:

  - loadObj_ and loadArchive_ both ignore a repeated load of a path, via
    isAlreadyLoaded.
  - loadNativeObj_POSIX returns the handle of an already-loaded object, and
    addDLL_PEi386 does the same from loaded_dll_cache, see Note [Avoiding
    repeated DLL loading]
  - the wasm dyld dedups by soname in its downsweep, and loadObj, loadArchive
    and unloadObj are unsupported there in any case
  - initLinker_ is guarded by linker_init_done, and wasm's initObjLinker and
    resolveObjs do nothing at all

What we need to avoid is having more in the 'LoaderState' than is actually
loaded. This can only happen while unloading, which is why purge the symbol cache
before the unload.

-}

-- ---------------------------------------------------------------------------
-- | Unloading old objects ready for a new compilation sweep.
--   * compilation artifacts for home modules that we might be about to recompile
--     are unloaded from the interpreter.
--   * we also implicitly unload all temporary bindings at this point.
--
unload
  :: SafeInterp
  -> HscEnv
  -> IO ()
unload interp0 hsc_env
  = mask_ $ do -- mask, so we're safe from Ctrl-C in here

        -- Initialise the linker (if it's not been done already)
        initLoaderState interp0 hsc_env

        withInterp interp0 $ \_ -> do
          err <- modifyLoaderState interp0 $ \interp ->
            interpUninterruptibleMask_ interp . unload_wkr interp
          mapM_ throwIO err

-- | Drop the given modules and every loaded module that transitively
-- refers to them. Reloading stale code does not need this, it happens
-- automatically. This is for API clients dropping modules they no
-- longer need. Interactive modules are ignored.
-- See Note [Automatically reloading stale linkables]
-- See Note [Unloading vs purging objects] in GHC.Runtime.Interpreter
unloadModules :: SafeInterp -> HscEnv -> [Module] -> IO ()
unloadModules interp0 hsc_env mods
  = mask_ $ do
        initLoaderState interp0 hsc_env
        modifyLoaderState_ interp0 $ \interp ->
          dropModules interp (mkModuleSet (filter (not . isInteractiveModule) mods))

unload_wkr
  :: Interp
  -> LoaderState
  -> IO (LoaderState, Maybe SomeException)
-- Does the core unload business
-- (the wrapper blocks exceptions and deals with the LS get and put)

unload_wkr interp pls@LoaderState{..}  = do
  -- NB. careful strictness here to avoid keeping the old LS when
  -- we're unloading some code.  -fghci-leak-check with the tests in
  -- testsuite/ghci can detect space leaks here.

  let objs_to_unload = mapModuleEnv nubOrd $
        plusModuleEnv_C (++) (mapModuleEnv linkableUsageObjs objs_loaded)
                             (mapModuleEnv linkableUsageObjs bcos_loaded)

  -- If we unloaded any object files at all, we need to purge the cache
  -- of lookupSymbol results.
  -- We do so before actually unloading, so the cache is never stale.
  --
  -- See Note [LoaderState may lag the interpreter]
  when (any (not . null) (moduleEnvElts objs_to_unload)) $
    purgeLookupSymbolCache interp

  mapM_ (removeSptEntry interp) (concat (moduleEnvElts loaded_spt_keys))

  (objs_left, err) <- foldM unloadObjs (objs_loaded, Nothing) (moduleEnvToList objs_to_unload)

  let !new_pls = pls { bco_loader_state = modifyHomePackageBytecodeState bco_loader_state $ \_ -> emptyBytecodeState,
                       -- NB: we don't unload the external package
                       bcos_loaded   = emptyModuleEnv,
                       objs_loaded   = objs_left,
                       loaded_deps   = emptyModuleEnv,
                       loaded_spt_keys = emptyModuleEnv }

  return (new_pls, err)
  where
    unloadObjs
      :: (LinkableSet LinkableUsage, Maybe SomeException)
      -> (Module, [FilePath])
      -> IO (LinkableSet LinkableUsage, Maybe SomeException)
    unloadObjs acc@(_, Just _) _ = return acc
    unloadObjs (objs_left, Nothing) (mod, objs) = do
      r <- try $ dropLinkableObjs interp objs
      return (delModuleEnv objs_left mod, either Just (const Nothing) r)

showLS :: LibrarySpec -> String
showLS (Objects nms)  = "(static) [" ++ intercalate ", " nms ++ "]"
showLS (Archive nm)   = "(static archive) " ++ nm
showLS (DLL nm)       = "(dynamic) " ++ nm
showLS (DLLPath nm)   = "(dynamic) " ++ nm
showLS (Framework nm) = "(framework) " ++ nm
showLS (BytecodeLibrary nm) = "(bytecode) " ++ nm

-- | Load exactly the specified packages, and their dependents (unless of
-- course they are already loaded).  The dependents are loaded
-- automatically, and it doesn't matter what order you specify the input
-- packages.
--
loadPackages :: SafeInterp -> HscEnv -> [UnitId] -> IO ()
-- NOTE: in fact, since each module tracks all the packages it depends on,
--       we don't really need to use the package-config dependencies.
--
-- However we do need the package-config stuff (to find aux libs etc),
-- and following them lets us load libraries in the right order, which
-- perhaps makes the error message a bit more localised if we get a link
-- failure.  So the dependency walking code is still here.

loadPackages interp0 hsc_env new_pkgs = do
  -- It's probably not safe to try to load packages concurrently, so we take
  -- a lock.
  initLoaderState interp0 hsc_env
  modifyLoaderState_ interp0 $ \interp pls ->
    loadPackages' interp hsc_env new_pkgs pls

-- | Compute 'LoadedPkgInfo' metadata (with transitive deps) for new packages,
-- without loading any native libraries. Used for recompilation-avoidance
-- tracking and as the first pass of 'loadPackages''.
--
-- The returned '[UnitInfo]' list is an accumulated *reverse* topologically
-- sorted list of new packages. The returned 'PkgsLoaded' is populated with
-- placeholder 'LoadedPkgInfo' for new packages (empty artifact fields, correct
-- 'loaded_pkg_trans_deps').
loadMoreUnits
  :: HscEnv
  -> [UnitId]     -- ^ New packages to process (not yet in PkgsLoaded)
  -> PkgsLoaded   -- ^ Existing loaded packages (used for memoization)
  -> IO ([UnitInfo], PkgsLoaded)
  -- ^ Reverse topologically-sorted new package infos + updated PkgsLoaded
loadMoreUnits hsc_env new_pks pkgs_loaded_init =
  downsweep ([], pkgs_loaded_init) new_pks
  where
    -- The downsweep process takes an initial 'PkgsLoaded' and uses it
    -- to memoize new packages to load when recursively downsweeping
    -- the dependencies. The returned 'PkgsLoaded' is populated with
    -- placeholder 'LoadedPkgInfo' for new packages yet to be loaded,
    -- which need to be modified later to fill in the missing fields.
    --
    -- The [UnitInfo] list is an accumulated *reverse* topologically
    -- sorted list of new packages to load: 'downsweep_one' appends a
    -- package to its head after that package's transitive
    -- dependencies go into that list. There are no duplicate items in
    -- this list due to memoization.
    downsweep ::
      ([UnitInfo], PkgsLoaded) -> [UnitId] -> IO ([UnitInfo], PkgsLoaded)
    downsweep = foldlM downsweep_one

    downsweep_one ::
      ([UnitInfo], PkgsLoaded) -> UnitId -> IO ([UnitInfo], PkgsLoaded)
    downsweep_one (pkgs_info_list, pkgs) new_pkg
      | new_pkg `elemUDFM` pkgs = pure (pkgs_info_list, pkgs)
      | Just new_pkg_info <- lookupUnitId (hsc_units hsc_env) new_pkg = do
          let new_pkg_deps = unitDepends new_pkg_info
          (pkgs_info_list', pkgs') <- downsweep (pkgs_info_list, pkgs) new_pkg_deps
          let new_pkg_trans_deps =
                unionManyUniqDSets
                  [ addOneToUniqDSet (loaded_pkg_trans_deps loaded_pkg_info) dep_pkg
                  | dep_pkg <- new_pkg_deps,
                    loaded_pkg_info <- maybeToList $ pkgs' `lookupUDFM` dep_pkg
                  ]
          pure
            ( new_pkg_info : pkgs_info_list',
              addToUDFM pkgs' new_pkg $
                LoadedPkgInfo
                  { loaded_pkg_uid = new_pkg,
                    loaded_pkg_hs_objs = [],
                    loaded_pkg_non_hs_objs = [],
                    loaded_pkg_hs_dlls = [],
                    loaded_pkg_trans_deps = new_pkg_trans_deps
                  }
            )
      | otherwise =
          throwGhcExceptionIO
            (CmdLineError ("unknown package: " ++ unpackFS (unitIdFS new_pkg)))

loadPackages' :: Interp -> HscEnv -> [UnitId] -> LoaderState -> IO LoaderState
loadPackages' interp hsc_env new_pks pls = do
  (reverse -> pkgs_info_list, pkgs_almost_loaded) <-
    loadMoreUnits hsc_env new_pks (pkgs_loaded pls)
  interpUninterruptibleMask_ interp $
    loadPackage interp hsc_env pkgs_info_list (pls { pkgs_loaded = pkgs_almost_loaded })


loadPackage :: Interp -> HscEnv -> [UnitInfo] -> LoaderState -> IO LoaderState
loadPackage interp hsc_env pkgs pls
   = do
        let dflags    = hsc_dflags hsc_env
        let logger    = hsc_logger hsc_env
            ld_config = configureLd dflags
            platform  = targetPlatform dflags
            is_dyn    = interpreterDynamic interp
            dirs      = [libraryDirsForWay' is_dyn pkg | pkg <- pkgs]
            -- Directory to find bytecode libraries
            bc_dirs = [map ST.unpack $ Packages.unitLibraryBytecodeDirs pkg | pkg <- pkgs]

        let hs_libs   = [map ST.unpack $ Packages.unitLibraries pkg | pkg <- pkgs]

        -- Because of slight differences between the GHC dynamic linker and
        -- the native system linker some packages have to link with a
        -- different list of libraries when using GHCi. Examples include: libs
        -- that are actually gnu ld scripts, and the possibility that the .a
        -- libs do not exactly match the .so/.dll equivalents. So if the
        -- package file provides an "extra-ghci-libraries" field then we use
        -- that instead of the "extra-libraries" field.
            extdeplibs = [map ST.unpack (if null (Packages.unitExtDepLibsGhc pkg)
                                      then Packages.unitExtDepLibsSys pkg
                                      else Packages.unitExtDepLibsGhc pkg) | pkg <- pkgs]
            linkerlibs = [[ lib | '-':'l':lib <- (map ST.unpack $ Packages.unitLinkerOptions pkg) ] | pkg <- pkgs]
            extra_libs = zipWith (++) extdeplibs linkerlibs

        -- See Note [Fork/Exec Windows]
        gcc_paths <- getGCCPaths logger platform ld_config
        dirs_env <- traverse (addEnvPaths "LIBRARY_PATH") dirs

        hs_classifieds
           <- sequenceA [mapM (locateLib interp hsc_env True bc_dir_  dirs_env_ gcc_paths) hs_libs'_ | (bc_dir_, dirs_env_, hs_libs'_) <- zip3 bc_dirs dirs_env hs_libs ]
        extra_classifieds
           <- sequenceA [mapM (locateLib interp hsc_env False [] dirs_env_ gcc_paths) extra_libs_ | (dirs_env_, extra_libs_) <- zip dirs_env extra_libs]
        let classifieds = zipWith (++) hs_classifieds extra_classifieds

        maybePutSDoc logger (text "Using these library specs: " $$ (vcat (map ppr classifieds)))

        -- Complication: all the .so's must be loaded before any of the .o's.
        let known_hs_dlls    = [[ dll | DLLPath dll <- hs_classifieds_ ] | hs_classifieds_ <- hs_classifieds]
            known_extra_dlls = [ dll | extra_classifieds_ <- extra_classifieds, DLLPath dll <- extra_classifieds_ ]
            known_dlls       = concat known_hs_dlls ++ known_extra_dlls
#if defined(CAN_LOAD_DLL)
            dlls       = [ dll  | classifieds_ <- classifieds, DLL dll      <- classifieds_ ]
#endif
            objs       = [ obj  | classifieds_ <- classifieds, Objects objs <- classifieds_
                                , obj <- objs]
            archs      = [ arch | classifieds_ <- classifieds, Archive arch <- classifieds_ ]

            bytecodes = [ bc | classifieds_ <- classifieds, BytecodeLibrary bc <- classifieds_ ]

        -- Add directories to library search paths
        let dll_paths  = map takeDirectory known_dlls
            all_paths  = nub $ map normalise $ dll_paths ++ concat dirs
        all_paths_env <- addEnvPaths "LD_LIBRARY_PATH" all_paths
        pathCache <- mapM (addLibrarySearchPath interp) all_paths_env

        maybePutSDoc logger
            (text "Loading units " <> vcat (map pprUnitInfoForUser pkgs) <> text " ... ")

#if defined(CAN_LOAD_DLL)
        forM_ pkgs $ loadFrameworks interp platform
        -- See Note [Crash early load_dyn and locateLib]
        -- Crash early if can't load any of `known_dlls`
        _ <- load_dyn interp hsc_env True known_extra_dlls

        -- We pass [[FilePath]] of dlls to load and flattens the list
        -- before doing a LoadDLLs. The returned list of RemotePtrs
        -- would need to be regrouped to the same shape of the input
        -- [[FilePath]], each group's [RemotePtr LoadedDLL]
        -- corresponds to the DLL handles of a Haskell unit.
        let regroup :: [[a]] -> [b] -> [[b]]
            regroup [] _ = []
            regroup (l:ls) xs = xs0: regroup ls xs1 where (xs0, xs1) = splitAt (length l) xs
        loaded_dlls <- regroup known_hs_dlls <$> load_dyn interp hsc_env True (concat known_hs_dlls)
        -- For remaining `dlls` crash early only when there is surely
        -- no package's DLL around ... (not is_dyn)
        _ <- load_dyn interp hsc_env (not is_dyn) $ map (platformSOName platform) dlls
#else
        let loaded_dlls = replicate (length pkgs) []
#endif
        -- After loading all the DLLs, we can load the static objects.
        -- Ordering isn't important here, because we do one final link
        -- step to resolve everything.
        mapM_ (loadObj interp) objs
        mapM_ (loadArchive interp) archs
        pls' <- foldM (loadBytecodeLibrary hsc_env interp) pls bytecodes

        maybePutStr logger "linking ... "
        ok <- resolveObjs interp

        -- DLLs are loaded, reset the search paths
        -- Import libraries will be loaded via loadArchive so only
        -- reset the DLL search path after all archives are loaded
        -- as well.
        mapM_ (removeLibrarySearchPath interp) $ reverse pathCache

        if succeeded ok
           then do
             maybePutStrLn logger "done."
             pure $ foldl' (\pls (new_pkg, hs_cls, extra_cls, loaded_dlls) ->
                               pls { pkgs_loaded = adjustUDFM (\old_pkg_info -> old_pkg_info { loaded_pkg_hs_objs = hs_cls, loaded_pkg_non_hs_objs = extra_cls, loaded_pkg_hs_dlls = loaded_dlls }) (pkgs_loaded pls) (unitId new_pkg) }
                           ) pls' (zip4 pkgs hs_classifieds extra_classifieds loaded_dlls)
           else let errmsg = text "unable to load units `"
                             <> vcat (map pprUnitInfoForUser pkgs) <> text "'"
                 in throwGhcExceptionIO (InstallationError (showSDoc dflags errmsg))


loadBytecodeLibrary :: HscEnv -> Interp -> LoaderState -> FilePath -> IO LoaderState
loadBytecodeLibrary hsc_env interp pls path = do
  path' <- canonicalizePath path -- Note [loadObj and relative paths]
  -- 1. Read the bytecode library
  (BytecodeLib uid _hash cbcs stubs_so) <- decodeOnDiskBytecodeLib hsc_env =<< readBytecodeLib hsc_env path'
  debugTraceMsg (hsc_logger hsc_env) 3 $ text "loadBytecodeLibrary: " $$ vcat [ text "uid: " <+> ppr uid
                                                                             , text "cbcs: " <+> ppr (length cbcs)
                                                                             , text "stubs_so: " <+> ppr stubs_so ]
  pls' <- case stubs_so of
    Nothing -> return pls
    Just (InterpreterSharedObject so_file libdir libname) -> do
      m <- loadDLLs interp [so_file]
      case m of
        Right _ -> return $! pls { temp_sos = (libdir, libname) : temp_sos pls }
        Left err -> linkFail err (text err)
    Just (InterpreterStaticObjects paths) -> do
      mapM_ (loadObj interp) paths
      return pls
  bco_state <- dynLinkCompiledByteCode interp (pkgs_loaded pls') (bco_loader_state pls') traverseExternalPackageBytecodeState KeepExternalDefinitions cbcs
  return $! pls' { bco_loader_state = bco_state }


{-
Note [Crash early load_dyn and locateLib]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If a package is "normal" (exposes it's code from more than zero Haskell
modules, unlike e.g. that in ghcilink004) and is built "dyn" way, then
it has it's code compiled and linked into the DLL, which GHCi linker picks
when loading the package's code (see the big comment in the beginning of
`locateLib`).

When loading DLLs, GHCi linker simply calls the system's `dlopen` or
`LoadLibrary` APIs. This is quite different from the case when GHCi linker
loads an object file or static library. When loading an object file or static
library GHCi linker parses them and resolves all symbols "manually".
These object file or static library may reference some external symbols
defined in some external DLLs. And GHCi should know which these
external DLLs are.

But when GHCi loads a DLL, it's the *system* linker who manages all
the necessary dependencies, and it is able to load this DLL not having
any extra info. Thus we don't *have to* crash in this case even if we
are unable to load any supposed dependencies explicitly.

Suppose during GHCi session a client of the package wants to
`foreign import` a symbol which isn't exposed by the package DLL, but
is exposed by such an external (dependency) DLL.
If the DLL isn't *explicitly* loaded because `load_dyn` failed to do
this, then the client code eventually crashes because the GHCi linker
isn't able to locate this symbol (GHCi linker maintains a list of
explicitly loaded DLLs it looks into when trying to find a symbol).

This is why we still should try to load all the dependency DLLs
even though we know that the system linker loads them implicitly when
loading the package DLL.

Why we still keep the `crash_early` opportunity then not allowing such
a permissive behaviour for any DLLs? Well, we, perhaps, improve a user
experience in some cases slightly.

But if it happens there exist other corner cases where our current
usage of `crash_early` flag is overly restrictive, we may lift the
restriction very easily.
-}

#if defined(CAN_LOAD_DLL)
-- we have already searched the filesystem; the strings passed to load_dyn
-- can be passed directly to loadDLL.  They are either fully-qualified
-- ("/usr/lib/libfoo.so"), or unqualified ("libfoo.so").  In the latter case,
-- loadDLLs is going to search the system paths to find the library.
load_dyn :: Interp -> HscEnv -> Bool -> [FilePath] -> IO [RemotePtr LoadedDLL]
load_dyn interp hsc_env crash_early dlls = do
  r <- loadDLLs interp dlls
  case r of
    Right loaded_dlls -> pure loaded_dlls
    Left err ->
      if crash_early
        then cmdLineErrorIO err
        else do
          when (diag_wopt Opt_WarnMissedExtraSharedLib diag_opts)
            $ reportDiagnostic logger
                neverQualify diag_opts
                  noSrcSpan (WarningWithFlag Opt_WarnMissedExtraSharedLib) $ withPprStyle defaultUserStyle (note err)
          pure []
  where
    diag_opts = initDiagOpts (hsc_dflags hsc_env)
    logger = hsc_logger hsc_env
    note err = vcat $ map text
      [ err
      , "It's OK if you don't want to use symbols from it directly."
      , "(the package DLL is loaded by the system linker"
      , " which manages dependencies by itself)." ]

loadFrameworks :: Interp -> Platform -> UnitInfo -> IO ()
loadFrameworks interp platform pkg
    = when (platformUsesFrameworks platform) $ mapM_ load frameworks
  where
    fw_dirs    = map ST.unpack $ Packages.unitExtDepFrameworkDirs pkg
    frameworks = map ST.unpack $ Packages.unitExtDepFrameworks pkg

    load fw = do  r <- loadFramework interp fw_dirs fw
                  case r of
                    Nothing  -> return ()
                    Just err -> cmdLineErrorIO ("can't load framework: "
                                                ++ fw ++ " (" ++ err ++ ")" )
#endif

-- Try to find an object file for a given library in the given paths.
-- If it isn't present, we assume that addDLL in the RTS can find it,
-- which generally means that it should be a dynamic library in the
-- standard system search path.
-- For GHCi we tend to prefer dynamic libraries over static ones as
-- they are easier to load and manage, have less overhead.
locateLib
  :: Interp
  -> HscEnv
  -> Bool
  -> [FilePath]
  -> [FilePath]
  -> [FilePath]
  -> String
  -> IO LibrarySpec
locateLib interp hsc_env is_hs bc_dirs lib_dirs gcc_dirs lib0
  | not is_hs
    -- For non-Haskell libraries (e.g. gmp, iconv):
    --   first look in library-dirs for a dynamic library (on User paths only)
    --   (libfoo.so)
    --   then  try looking for import libraries on Windows (on User paths only)
    --   (.dll.a, .lib)
    --   first look in library-dirs for a dynamic library (on GCC paths only)
    --   (libfoo.so)
    --   then  check for system dynamic libraries (e.g. kernel32.dll on windows)
    --   then  try looking for import libraries on Windows (on GCC paths only)
    --   (.dll.a, .lib)
    --   then  look in library-dirs for a static library (libfoo.a)
    --   then look in library-dirs and inplace GCC for a dynamic library (libfoo.so)
    --   then  try looking for import libraries on Windows (.dll.a, .lib)
    --   then  look in library-dirs and inplace GCC for a static library (libfoo.a)
    --   then  try "gcc --print-file-name" to search gcc's search path
    --       for a dynamic library (#5289)
    --   otherwise, assume loadDLLs can find it
    --
    --   The logic is a bit complicated, but the rationale behind it is that
    --   loading a shared library for us is O(1) while loading an archive is
    --   O(n). Loading an import library is also O(n) so in general we prefer
    --   shared libraries because they are simpler and faster.
    --
  =
#if defined(CAN_LOAD_DLL)
    findDll   user `orElse`
#endif
    tryImpLib user `orElse`
#if defined(CAN_LOAD_DLL)
    findDll   gcc  `orElse`
    findSysDll     `orElse`
#endif
    tryImpLib gcc  `orElse`
    findArchive    `orElse`
    tryGcc         `orElse`
    assumeDll

  | loading_dynamic_hs_libs -- search for .so libraries first.
  , prefer_bytecode
  = findBytecodeLib `orElse`
    findHSDll     `orElse`
    findDynObject `orElse`
    assumeDll

  -- Don't prefer bytecode libraries
  | loading_dynamic_hs_libs -- search for .so libraries first.
  , not prefer_bytecode
  =
    findHSDll     `orElse`
    findDynObject `orElse`
    findBytecodeLib `orElse`
    assumeDll
  | prefer_bytecode
    -- use HSfoo.{o,p_o} if it exists, otherwise fallback to libHSfoo{,_p}.a
  = findBytecodeLib `orElse`
    findObject  `orElse`
    findArchive `orElse`
    assumeDll

  | otherwise
    -- use HSfoo.{o,p_o} if it exists, otherwise fallback to libHSfoo{,_p}.a
  = findObject  `orElse`
    findArchive `orElse`
    findBytecodeLib `orElse`
    assumeDll

   where
     dflags = hsc_dflags hsc_env
     prefer_bytecode = gopt Opt_UseBytecodeRatherThanObjects dflags
     logger = hsc_logger hsc_env
     diag_opts = initDiagOpts dflags
     ld_config = configureLd dflags
     dirs   = lib_dirs ++ gcc_dirs
     gcc    = False
     user   = True

     -- Emulate ld's behavior of treating $LIB in `-l:$LIB` as a literal file
     -- name
     (lib, verbatim) = case lib0 of
       ':' : rest -> (rest, True)
       other      -> (other, False)

     obj_file
       | is_hs && loading_profiled_hs_libs = lib <.> "p_o"
       | otherwise = lib <.> "o"
     dyn_obj_file = lib <.> "dyn_o"
     arch_files
       | verbatim = [lib]
       | otherwise = [ "lib" ++ lib ++ lib_tag <.> "a"
                     , lib <.> "a" -- native code has no lib_tag
                     , "lib" ++ lib
                     , lib
                     ]
     lib_tag = if is_hs && loading_profiled_hs_libs then "_p" else ""

     loading_profiled_hs_libs = interpreterProfiled interp
     loading_dynamic_hs_libs  = interpreterDynamic  interp

     import_libs
       | verbatim = [lib]
       | otherwise = [ lib <.> "lib"
                     , "lib" ++ lib <.> "lib"
                     , "lib" ++ lib <.> "dll.a"
                     , lib <.> "dll.a"
                     ]

     hs_dyn_lib_name = lib ++ lib_tag ++ dynLibSuffix (ghcNameVersion dflags)
     hs_dyn_lib_file = platformHsSOName platform hs_dyn_lib_name
     hs_bytecode_lib_file = lib <.> bytecodeLibSuffix

#if defined(CAN_LOAD_DLL)
     so_name     = platformSOName platform lib
     lib_so_name = "lib" ++ so_name
     dyn_lib_file
       | verbatim && any (`isExtensionOf` lib) [".so", ".dylib", ".dll"]
       = lib

       | ArchX86_64 <- arch
       , OSSolaris2 <- os
       = "64" </> so_name

       | otherwise
        = so_name
#endif

     findObject    = liftM (fmap $ Objects . (:[]))  $ findFile dirs obj_file
     findDynObject = liftM (fmap $ Objects . (:[]))  $ findFile dirs dyn_obj_file
     findArchive   = let local name = liftM (fmap Archive) $ findFile dirs name
                     in  apply (map local arch_files)
     findHSDll     = liftM (fmap DLLPath) $ findFile dirs hs_dyn_lib_file
     findBytecodeLib = liftM (fmap BytecodeLibrary) $ findFile bc_dirs hs_bytecode_lib_file
#if defined(CAN_LOAD_DLL)
     findDll    re = let dirs' = if re == user then lib_dirs else gcc_dirs
                     in liftM (fmap DLLPath) $ findFile dirs' dyn_lib_file
     findSysDll    = fmap (fmap $ DLL . dropExtension . takeFileName) $
                        findSystemLibrary interp so_name
#endif
     tryGcc        = let search   = searchForLibUsingGcc logger ld_config
#if defined(CAN_LOAD_DLL)
                         dllpath  = liftM (fmap DLLPath)
                         short    = dllpath $ search so_name lib_dirs
                         full     = dllpath $ search lib_so_name lib_dirs
                         dlls     = [short, full]
#endif
                         gcc name = liftM (fmap Archive) $ search name lib_dirs
                         files    = import_libs ++ arch_files
                         archives = map gcc files
                     in apply $
#if defined(CAN_LOAD_DLL)
                          dlls ++
#endif
                          archives
     tryImpLib re = case os of
                       OSMinGW32 ->
                        let dirs' = if re == user then lib_dirs else gcc_dirs
                            implib name = liftM (fmap Archive) $
                                            findFile dirs' name
                        in apply (map implib import_libs)
                       _         -> return Nothing

     -- TH Makes use of the interpreter so this failure is not obvious.
     -- So we are nice and warn/inform users why we fail before we do.
     -- But only for haskell libraries, as C libraries don't have a
     -- profiling/non-profiling distinction to begin with.
     assumeDll
      | is_hs
      , not loading_dynamic_hs_libs
      , interpreterProfiled interp
      = do
          reportDiagnostic logger neverQualify diag_opts noSrcSpan WarningWithoutFlag $ withPprStyle defaultErrStyle $
            text "Interpreter failed to load profiled static library" <+> text lib <> char '.' $$
              text " \tTrying dynamic library instead. If this fails try to rebuild" <+>
              text "libraries with profiling support."
          return (DLL lib)
      | otherwise = return (DLL lib)
     infixr `orElse`
     f `orElse` g = f >>= maybe g return

     apply :: [IO (Maybe a)] -> IO (Maybe a)
     apply []     = return Nothing
     apply (x:xs) = do x' <- x
                       if isJust x'
                          then return x'
                          else apply xs

     platform = targetPlatform dflags
#if defined(CAN_LOAD_DLL)
     arch = platformArch platform
#endif
     os = platformOS platform

searchForLibUsingGcc :: Logger -> LdConfig -> String -> [FilePath] -> IO (Maybe FilePath)
searchForLibUsingGcc logger ld_config so dirs = do
   -- GCC does not seem to extend the library search path (using -L) when using
   -- --print-file-name. So instead pass it a new base location.
   str <- askLd logger ld_config (map (FileOption "-B") dirs
                          ++ [Option "--print-file-name", Option so])
   let file = case lines str of
                []  -> ""
                l:_ -> l
   if (file == so)
      then return Nothing
      else do b <- doesFileExist file -- file could be a folder (see #16063)
              return (if b then Just file else Nothing)

-- | Retrieve the list of search directory GCC and the System use to find
--   libraries and components. See Note [Fork/Exec Windows].
getGCCPaths :: Logger -> Platform -> LdConfig -> IO [FilePath]
getGCCPaths logger platform ld_config
  | platformOS platform == OSMinGW32 || platformArch platform == ArchWasm32 =
        do gcc_dirs <- getGccSearchDirectory logger ld_config "libraries"
           sys_dirs <- getSystemDirectories
           return $ nub $ gcc_dirs ++ sys_dirs
  | otherwise = return []

-- | Cache for the GCC search directories as this can't easily change
--   during an invocation of GHC. (Maybe with some env. variable but we'll)
--   deal with that highly unlikely scenario then.
{-# NOINLINE gccSearchDirCache #-}
gccSearchDirCache :: IORef [(String, [String])]
gccSearchDirCache = unsafePerformIO $ newIORef []

-- Note [Fork/Exec Windows]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- fork/exec is expensive on Windows, for each time we ask GCC for a library we
-- have to eat the cost of af least 3 of these: gcc -> real_gcc -> cc1.
-- So instead get a list of location that GCC would search and use findDirs
-- which hopefully is written in an optimized manner to take advantage of
-- caching. At the very least we remove the overhead of the fork/exec and waits
-- which dominate a large percentage of startup time on Windows.
getGccSearchDirectory :: Logger -> LdConfig -> String -> IO [FilePath]
getGccSearchDirectory logger ld_config key = do
#if defined(wasm32_HOST_ARCH)
    pure []
#else
    cache <- readIORef gccSearchDirCache
    case lookup key cache of
      Just x  -> return x
      Nothing -> do
        str <- askLd logger ld_config [Option "--print-search-dirs"]
        let line = dropWhile isSpace str
            name = key ++ ": ="
        if null line
          then return []
          else do let val = split $ find name line
                  dirs <- filterM doesDirectoryExist val
                  modifyIORef' gccSearchDirCache ((key, dirs):)
                  return val
      where split :: FilePath -> [FilePath]
            split r = case break (`elem` [';', ':']) r of
                        (s, []    ) -> [s]
                        (s, (_:xs)) -> s : split xs

            find :: String -> String -> String
            find r x = let lst = lines x
                           val = filter (r `isPrefixOf`) lst
                       in case val of
                              [] -> []
                              x:_ -> case break (=='=') x of
                                     (_ , [])    -> []
                                     (_, (_:xs)) -> xs
#endif

-- | Get a list of system search directories, this to alleviate pressure on
-- the findSysDll function.
getSystemDirectories :: IO [FilePath]
#if defined(mingw32_HOST_OS)
getSystemDirectories = fmap (:[]) getSystemDirectory
#else
getSystemDirectories = return []
#endif

-- | Merge the given list of paths with those in the environment variable
--   given. If the variable does not exist then just return the identity.
addEnvPaths :: String -> [String] -> IO [String]
addEnvPaths name list
  = do -- According to POSIX (chapter 8.3) a zero-length prefix means current
       -- working directory. Replace empty strings in the env variable with
       -- `working_dir` (see also #14695).
       working_dir <- getCurrentDirectory
       values <- lookupEnv name
       case values of
         Nothing  -> return list
         Just arr -> return $ list ++ splitEnv working_dir arr
    where
      splitEnv :: FilePath -> String -> [String]
      splitEnv working_dir value =
        case break (== envListSep) value of
          (x, []    ) ->
            [if null x then working_dir else x]
          (x, (_:xs)) ->
            (if null x then working_dir else x) : splitEnv working_dir xs
#if defined(mingw32_HOST_OS)
      envListSep = ';'
#else
      envListSep = ':'
#endif

-- ----------------------------------------------------------------------------
-- Loading a dynamic library (dlopen()-ish on Unix, LoadLibrary-ish on Win32)


{- **********************************************************************

                Helper functions

  ********************************************************************* -}

maybePutSDoc :: Logger -> SDoc -> IO ()
maybePutSDoc logger s
    = when (logVerbAtLeast logger 2) $
          logMsg logger
              MCInteractive
              noSrcSpan
              $ withPprStyle defaultUserStyle s

maybePutStr :: Logger -> String -> IO ()
maybePutStr logger s = maybePutSDoc logger (text s)

maybePutStrLn :: Logger -> String -> IO ()
maybePutStrLn logger s = maybePutSDoc logger (text s <> text "\n")

-- | see Note [Generating code for top-level string literal bindings]
allocateTopStrings ::
  Interp -> [(Name, ByteString)] -> AddrEnv -> IO AddrEnv
allocateTopStrings interp topStrings prev_env = do
  let (bndrs, strings) = unzip topStrings
  ptrs <- interpCmd interp $ MallocStrings strings
  evaluate $ extendNameEnvList prev_env (zipWith mk_entry bndrs ptrs)
  where
    mk_entry nm ptr = (nm, (nm, AddrPtr ptr))

-- | Given a list of 'InternalModBreaks' collected from a list of
-- 'CompiledByteCode', allocate the 'BreakArray' used to trigger breakpoints.
allocateBreakArrays ::
  Interp ->
  ModuleEnv (ForeignRef BreakArray) ->
  [InternalModBreaks] ->
  IO (ModuleEnv (ForeignRef BreakArray))
allocateBreakArrays interp =
  foldlM
    ( \be0 InternalModBreaks{imodBreaks_breakInfo, imodBreaks_modBreaks=ModBreaks {..}} -> do
        -- If no BreakArray is assigned to this module yet, create one
        if not $ elemModuleEnv modBreaks_module be0 then do
          let count = maybe 0 ((+1) . fst) $ IM.lookupMax imodBreaks_breakInfo
          breakArray <- GHCi.newBreakArray interp count
          evaluate $ extendModuleEnv be0 modBreaks_module breakArray
        else
          return be0
    )

-- | Given a list of 'InternalModBreaks' collected from a list
-- of 'CompiledByteCode', allocate the 'CostCentre' arrays when profiling is
-- enabled.
--
-- Note that the resulting arrays are indexed by 'BreakInfoIndex' (internal
-- breakpoint index), not by tick index
allocateCCS ::
  Interp ->
  ModuleEnv (Array BreakInfoIndex (RemotePtr CostCentre)) ->
  [InternalModBreaks] ->
  IO (ModuleEnv (Array BreakInfoIndex (RemotePtr CostCentre)))
allocateCCS interp ce mbss
  | interpreterProfiled interp = do
      -- 1. Create a mapping from source BreakpointId to CostCentre ptr
      ccss <- M.unions <$> mapM
        ( \InternalModBreaks{imodBreaks_modBreaks=ModBreaks{..}} -> do
            ccs <- {- one ccs ptr per tick index -}
              mkCostCentres
                interp
                (moduleNameFS $ moduleName modBreaks_module)
                (elems modBreaks_ccs)
            return $ M.fromList $
              zipWith (\el ix -> (BreakpointId modBreaks_module ix, el)) ccs [0..]
        )
        mbss
      -- 2. Create an array with one element for every InternalBreakpointId,
      --    where every element has the CCS for the corresponding BreakpointId
      foldlM
        (\ce0 InternalModBreaks{imodBreaks_breakInfo, imodBreaks_modBreaks=ModBreaks{..}} -> do
            if not $ elemModuleEnv modBreaks_module ce then do
              let count = maybe 0 ((+1) . fst) $ IM.lookupMax imodBreaks_breakInfo
              let ccs = IM.map
                    (\info ->
                        fromMaybe (toRemotePtr nullPtr)
                          (M.lookup (case cgb_tick_id info of
                                       CgSourceBreakId b -> b
                                       CgCaseContBreakId b -> internalBreakLoc b
                                    ) ccss)
                    )
                    imodBreaks_breakInfo
              assertPpr (count == length ccs)
                (text "expected CgBreakInfo map to have one entry per valid ix") $
                evaluate $
                  extendModuleEnv ce0 modBreaks_module $
                    listArray
                      (0, count)
                      (IM.elems ccs)
            else
              return ce0
        )
        ce
        mbss

  | otherwise = pure ce
