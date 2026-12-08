{-# LANGUAGE OverloadedStrings #-}


-- | This is the driver for the 'ghc --backpack' mode, which compiles all the
-- units of a Backpack file at once, as home units of a single session.
--
-- Each unit of the file becomes the home unit (or units) that a package
-- manager like Cabal would have asked GHC to build: an indefinite unit is
-- type-checked, and each instantiation of it that a definite unit depends on
-- is compiled. From then on, it is all ordinary @--make@.
--
-- The compilation products of this mode aren't really suitable
-- for Cabal, because GHC makes up component IDs for the things
-- it builds. But it's still handy for constructing tests.

module GHC.Driver.Backpack (doBackpack) where

import GHC.Prelude

import GHC.Driver.Backend
-- In a separate module because it hooks into the parser.
import GHC.Driver.Backpack.Syntax
import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Driver.Config.Parser
import GHC.Driver.Config.Diagnostic
import GHC.Driver.Monad
import GHC.Driver.Session
import GHC.Driver.Session.Units (setHomeUnits)
import GHC.Driver.Ppr
import GHC.Driver.Messager ( batchMultiMsg )
import GHC.Driver.Make
import GHC.Driver.Downsweep
import GHC.Driver.Env
import GHC.Driver.Errors
import GHC.Driver.Errors.Types

import GHC.Parser
import GHC.Parser.Header
import GHC.Parser.Lexer
import GHC.Parser.Annotation

import GHC.Rename.Names

import GHC hiding (Failed, Succeeded)
import GHC.Tc.Utils.Monad

import GHC.Types.SrcLoc
import GHC.Types.SourceError
import GHC.Types.SourceFile
import GHC.Types.Unique.FM
import GHC.Types.Unique.DSet

import GHC.Utils.Outputable
import GHC.Utils.Fingerprint
import GHC.Utils.Misc
import GHC.Utils.Panic

import GHC.Unit
import GHC.Unit.Finder
import GHC.Unit.External.Index ( UnitIndex )
import GHC.Unit.Module.Graph
import GHC.Unit.Module.ModSummary
import GHC.Types.UnresolvedImport

import GHC.Data.OsPath (unsafeEncodeUtf, os)
import GHC.Data.StringBuffer
import GHC.Data.FastString
import qualified GHC.Data.EnumSet as EnumSet

import Data.Containers.ListUtils (nubOrd)
import qualified Data.List.NonEmpty as NE
import System.Exit
import Control.Monad
import System.FilePath

import qualified Data.Map as Map
import qualified Data.Set as Set
import GHC.Types.Error (mkUnknownDiagnostic, unionManyMessages)

-- | Entry point to compile a Backpack file.
doBackpack :: [FilePath] -> Ghc ()
doBackpack [src_filename] = do
    -- Apply options from file to dflags
    dflags0 <- getDynFlags
    let dflags1 = dflags0
    let parser_opts1 = initParserOpts dflags1
    logger0 <- getLogger
    let sec0 = initSourceErrorContext dflags0

    (p_warns, src_opts) <- liftIO $ getOptionsFromFile parser_opts1 sec0 (supportedLanguagePragmas dflags1) src_filename
    (dflags, unhandled_flags, warns) <- liftIO $ parseDynamicFilePragma logger0 dflags1 src_opts
    modifySession (hscSetFlags dflags)
    logger <- getLogger -- Get the logger after having set the session flags,
                        -- so that logger options are correctly set.
                        -- Not doing so caused #20396.
    -- Cribbed from: preprocessFile / GHC.Driver.Pipeline
    liftIO $ checkProcessArgsResult dflags unhandled_flags
    let print_config = initPrintConfig dflags
    liftIO $ printOrThrowDiagnostics logger print_config (initDiagOpts dflags) (GhcPsMessage <$> p_warns)
    liftIO $ printOrThrowDiagnostics logger print_config (initDiagOpts dflags) (GhcDriverMessage <$> warns)
    -- TODO: Preprocessing not implemented

    buf <- liftIO $ hGetStringBuffer src_filename
    let loc = mkRealSrcLoc (mkFastString src_filename) 1 1 -- TODO: not great
        sec = initSourceErrorContext dflags
    case unP parseBackpack (initParserState (initParserOpts dflags) buf loc) of
        PFailed pst -> throwErrors sec (GhcPsMessage <$> getPsErrorMessages pst)
        POk _ pkgname_bkp -> do
            -- OK, so we have an LHsUnit PackageName, but we want an
            -- LHsUnit HsComponentId.  So let's rename it.
            hsc_env <- getSession
            let bkp = renameHsUnits (hsc_units hsc_env) (bkpPackageNameMap pkgname_bkp) pkgname_bkp
                units = bkpHomeUnits (hsc_units hsc_env) bkp
            unit_index <- liftIO $ hscUnitIndex hsc_env
            case NE.nonEmpty units of
              Nothing -> return ()
              Just ne_units -> do
                setHomeUnits $ fmap (\u -> (src_filename, bkpUnitDynFlags unit_index (hsc_units hsc_env) dflags u)) ne_units
                hsc_env' <- getSession
                mod_graph <- liftIO $ bkpModuleGraph hsc_env' src_filename units
                ok <- load' noIfaceCache LoadAllTargets mkUnknownDiagnostic (Just batchMultiMsg) mod_graph
                when (failed ok) (liftIO $ exitWith (ExitFailure 1))
doBackpack _ =
    throwGhcException (CmdLineError "--backpack can only process a single file")

computeUnitId :: LHsUnit HsComponentId -> (UnitId, [(ModuleName, Module)])
computeUnitId (L _ unit) = (cid, [ (r, mkHoleModule r) | r <- reqs ])
  where
    cid = hsComponentId (unLoc (hsunitName unit))
    reqs = uniqDSetToList (unionManyUniqDSets (map (get_reqs . unLoc) (hsunitBody unit)))
    get_reqs (DeclD HsSrcFile _ _) = emptyUniqDSet
    get_reqs (DeclD HsBootFile _ _) = emptyUniqDSet
    get_reqs (DeclD HsigFile (L _ modname) _) = unitUniqDSet modname
    get_reqs (IncludeD (IncludeDecl (L _ hsuid) _ _)) =
        unitFreeModuleHoles (convertHsComponentId hsuid)

-- | The kinds of home units made from a Backpack file.
data BkpUnitKind
    -- | An executable.
    = BkpExe
    -- | An indefinite unit, which is only type-checked: this produces
    -- interface files, but no object files.
    | BkpIndefinite
    -- | A definite unit (possibly an instantiation of an indefinite one),
    -- which is compiled.
    | BkpDefinite
    deriving (Eq)

-- | A home unit made from a unit of a Backpack file.
data BkpHomeUnit = BkpHomeUnit
    { bhu_kind   :: BkpUnitKind
    , bhu_cid    :: UnitId
    , bhu_insts  :: [(ModuleName, Module)]
    , bhu_source :: LHsUnit HsComponentId
    }

-- | The unit id of the home unit.
bhuUnitId :: BkpHomeUnit -> UnitId
bhuUnitId u
  | BkpDefinite <- bhu_kind u
  , not (null (bhu_insts u))
  = newUnitId (bhu_cid u) (Just (mkInstantiatedUnitHash (bhu_cid u) (bhu_insts u)))
  | otherwise
  = bhu_cid u

-- | The home units to build from a Backpack file: one for each of its units,
-- plus one for each instantiation that a definite unit needs compiled.
bkpHomeUnits :: UnitState -> [LHsUnit HsComponentId] -> [BkpHomeUnit]
bkpHomeUnits unit_state bkp = go Set.empty (map top bkp)
  where
    table = Map.fromList [ (hsComponentId (unLoc (hsunitName (unLoc u))), u) | u <- bkp ]

    top lunit =
      let (cid, insts) = computeUnitId lunit
          kind | not (null insts)            = BkpIndefinite
               | cid == UnitId (fsLit "main") = BkpExe
               | otherwise                    = BkpDefinite
      in BkpHomeUnit kind cid insts lunit

    go _ [] = []
    go seen (u : us)
      | bhuUnitId u `Set.member` seen = go seen us
      | otherwise = u : go (Set.insert (bhuUnitId u) seen) (instantiated u ++ us)

    -- The instantiations a definite unit depends on are compiled too.
    instantiated u
      | BkpIndefinite <- bhu_kind u = []
      | otherwise =
          [ BkpHomeUnit BkpDefinite (instUnitInstanceOf i) (instUnitInsts i) (source (instUnitInstanceOf i))
          | (VirtUnit i, _) <- bhuDeps unit_state u ]

    source cid = case Map.lookup cid table of
        Nothing -> pprPanic "missing needed dependency" (ppr cid)
        Just lunit -> lunit

-- | The units the home unit depends on, with their instantiations filled in.
bhuDeps :: UnitState -> BkpHomeUnit -> [(Unit, ModRenaming)]
bhuDeps unit_state u =
    [ (renameHoleUnit unit_state (listToUFM (bhu_insts u)) dep, rn)
      -- NB: include signature dependencies ONLY when typechecking.
      -- If we're compiling, it's not necessary to recursively
      -- compile a signature since it isn't going to produce
      -- any object files.
    | (dep, rn) <- hsunitDeps (bhu_kind u == BkpIndefinite) (unLoc (bhu_source u)) ]

-- | Compute the dependencies with instantiations of a syntactic
-- HsUnit; e.g., wherever you see @dependency p[A=<A>]@ in a
-- unit file, return the 'Unit' corresponding to @p[A=<A>]@.
-- The @include_sigs@ parameter controls whether or not we also
-- include @dependency signature@ declarations in this calculation.
--
-- Invariant: this NEVER returns UnitId.
hsunitDeps :: Bool {- include sigs -} -> HsUnit HsComponentId -> [(Unit, ModRenaming)]
hsunitDeps include_sigs unit = concatMap get_dep (hsunitBody unit)
  where
    get_dep (L _ (IncludeD (IncludeDecl (L _ hsuid) mb_lrn is_sig)))
        | include_sigs || not is_sig = [(convertHsComponentId hsuid, go mb_lrn)]
        | otherwise = []
      where
        go Nothing = ModRenaming True []
        go (Just lrns) = ModRenaming False (map convRn lrns)
          where
            convRn (L _ (Renaming (L _ from) Nothing))         = (from, from)
            convRn (L _ (Renaming (L _ from) (Just (L _ to)))) = (from, to)
    get_dep _ = []

-- | The flags of a home unit, as a package manager would have passed them.
bkpUnitDynFlags :: UnitIndex -> UnitState -> DynFlags -> BkpHomeUnit -> DynFlags
bkpUnitDynFlags unit_index unit_state dflags u = dflags
    { backend = case kind of
                    BkpIndefinite -> noBackend
                    _             -> backend dflags
    , ghcLink = case kind of
                    BkpIndefinite -> NoLink
                    _             -> ghcLink dflags
    , homeUnitInstantiations_ = insts
                             -- if we don't have any instantiation, don't
                             -- fill `homeUnitInstanceOfId` as it makes no
                             -- sense (we're not instantiating anything)
    , homeUnitInstanceOf_   = if null insts then Nothing else Just cid
    , homeUnitId_ = bhuUnitId u

    -- If we're type-checking an indefinite package, we want to
    -- turn on interface writing.  However, if the user also
    -- explicitly passed in `-fno-code`, we DON'T want to write
    -- interfaces unless the user also asked for `-fwrite-interface`.
    -- See Note [-fno-code mode]
    , generalFlags = case kind of
        -- Make sure to write interfaces when we are type-checking
        -- indefinite packages.
        BkpIndefinite
          | backendSupportsInterfaceWriting $ backend dflags
          -> EnumSet.insert Opt_WriteInterface (generalFlags dflags)
        _ -> generalFlags dflags

    -- Setup all of the output directories according to our hierarchy
    , objectDir   = Just (outdir objectDir)
    , hiDir       = Just (outdir hiDir)
    , stubDir     = Just (outdir stubDir)
    -- Unset output-file for non exe builds
    , outputFile_ = case kind of
        BkpExe -> outputFile_ dflags
        _      -> Nothing
    , dynOutputFile_ = case kind of
        BkpExe -> dynOutputFile_ dflags
        _      -> Nothing
    -- Clear the import path so we don't accidentally grab anything
    , importPaths = []
    -- Synthesize the flags
    , packageFlags = packageFlags dflags ++ map dep_flag (bhuDeps unit_state u)
    }
  where
    kind  = bhu_kind u
    cid   = bhu_cid u
    insts = bhu_insts u

    -- There are multiple units in a single Backpack file, so we
    -- need to separate out the results in those cases.  Right now,
    -- we follow this hierarchy:
    --      $outputdir/$compid          --> typecheck results
    --      $outputdir/$compid/$unitid  --> compile results
    key_base p | Just f <- p dflags = f
               | otherwise          = "."
    outdir p | BkpDefinite <- kind
             -- Special case when package is definite
             , not (null insts) = key_base p </> unpackFS (unitIdFS cid) </> unpackFS (mkInstantiatedUnitHash cid insts)
             | otherwise = key_base p </> unpackFS (unitIdFS cid)

    -- A definite instantiation is compiled as a home unit of its own (see
    -- 'bkpHomeUnits'), which we depend on by its unit id.
    dep_flag (dep, rn) =
      let dep' = case dep of
            VirtUnit i | kind /= BkpIndefinite
              -> RealUnit (Definite (bhuUnitId (BkpHomeUnit BkpDefinite (instUnitInstanceOf i) (instUnitInsts i) (bhu_source u))))
            _ -> unwireUnit unit_index dep
      in ExposePackage
           (showSDoc dflags (text "-unit-id" <+> ppr dep' <+> ppr rn))
           (UnitIdArg dep') rn

-- ----------------------------------------------------------------------------
-- Conversion from PackageName to HsComponentId

type PackageNameMap a = UniqFM PackageName a

-- For now, something really simple, since we're not actually going
-- to use this for anything
unitDefines :: LHsUnit PackageName -> (PackageName, HsComponentId)
unitDefines (L _ HsUnit{ hsunitName = L _ pn@(PackageName fs) })
    = (pn, HsComponentId pn (UnitId fs))

bkpPackageNameMap :: [LHsUnit PackageName] -> PackageNameMap HsComponentId
bkpPackageNameMap units = listToUFM (map unitDefines units)

renameHsUnits :: UnitState -> PackageNameMap HsComponentId -> [LHsUnit PackageName] -> [LHsUnit HsComponentId]
renameHsUnits pkgstate m units = map (fmap renameHsUnit) units
  where

    renamePackageName :: PackageName -> HsComponentId
    renamePackageName pn =
        case lookupUFM m pn of
            Nothing ->
                case lookupPackageName pkgstate pn of
                    Nothing -> error "no package name"
                    Just cid -> HsComponentId pn cid
            Just hscid -> hscid

    renameHsUnit :: HsUnit PackageName -> HsUnit HsComponentId
    renameHsUnit u =
        HsUnit {
            hsunitName = fmap renamePackageName (hsunitName u),
            hsunitBody = map (fmap renameHsUnitDecl) (hsunitBody u)
        }

    renameHsUnitDecl :: HsUnitDecl PackageName -> HsUnitDecl HsComponentId
    renameHsUnitDecl (DeclD a b c) = DeclD a b c
    renameHsUnitDecl (IncludeD idecl) =
        IncludeD IncludeDecl {
            idUnitId = fmap renameHsUnitId (idUnitId idecl),
            idModRenaming = idModRenaming idecl,
            idSignatureInclude = idSignatureInclude idecl
        }

    renameHsUnitId :: HsUnitId PackageName -> HsUnitId HsComponentId
    renameHsUnitId (HsUnitId ln subst)
        = HsUnitId (fmap renamePackageName ln) (map (fmap renameHsModuleSubst) subst)

    renameHsModuleSubst :: HsModuleSubst PackageName -> HsModuleSubst HsComponentId
    renameHsModuleSubst (lk, lm)
        = (lk, fmap renameHsModuleId lm)

    renameHsModuleId :: HsModuleId PackageName -> HsModuleId HsComponentId
    renameHsModuleId (HsModuleVar lm) = HsModuleVar lm
    renameHsModuleId (HsModuleId luid lm) = HsModuleId (fmap renameHsUnitId luid) lm

convertHsComponentId :: HsUnitId HsComponentId -> Unit
convertHsComponentId (HsUnitId (L _ hscid) subst)
    = mkVirtUnit (hsComponentId hscid) (map (convertHsModuleSubst . unLoc) subst)

convertHsModuleSubst :: HsModuleSubst HsComponentId -> (ModuleName, Module)
convertHsModuleSubst (L _ modname, L _ m) = (modname, convertHsModuleId m)

convertHsModuleId :: HsModuleId HsComponentId -> Module
convertHsModuleId (HsModuleVar (L _ modname)) = mkHoleModule modname
convertHsModuleId (HsModuleId (L _ hsuid) (L _ modname)) = mkModule (convertHsComponentId hsuid) modname

{-
************************************************************************
*                                                                      *
                        Module graph construction
*                                                                      *
************************************************************************
-}

-- | Build the module graph of all the home units.
--
-- Inline modules have no file of their own, so we summarise them (and
-- synthesise a summary for each requirement without a signature) ourselves.
-- The general downsweep is then seeded with these summaries, and works out the
-- rest of the graph: the edges between modules, and the instantiation and
-- unit nodes.
--
-- Every module is required to be mentioned in its unit, so the summaries
-- double as the known home modules, and nothing is looked for on disk.
bkpModuleGraph :: HscEnv -> FilePath -> [BkpHomeUnit] -> IO ModuleGraph
bkpModuleGraph hsc_env bkp_filename units = do
    summaries <- concatMapM unitSummaries units

    -- This error message is not very good but .bkp mode is just for testing so
    -- better to be direct rather than pretty.
    let keys = map msKey summaries
    when
      (length keys /= length (nubOrd keys))
      (pprPanic "Duplicate nodes keys in backpack file" (ppr keys))

    let prior = Map.fromList
          [ ((ms_unitid ms, path), (ms, SummFresh))
          | ms <- summaries
          , Just path <- [ml_hs_file_ospath (ms_location ms)] ]
        env = DownsweepEnv
          { ds_hsc_env   = hsc_env
          , ds_mode      = DownsweepUseCompile (knownHomeModulesOfSummaries summaries)
          , ds_prior     = prior
          , ds_excl_mods = []
          }
    (errs, nodes, _) <-
      downsweepFromRootNodes env emptyDownsweepCache
        (mempty { dr_summarise = Map.keys prior })
    let sec = initSourceErrorContext (hsc_dflags hsc_env)
    unless (null errs) $
      throwErrors sec (GhcDriverMessage <$> unionManyMessages errs)

    let link_nodes =
          [ LinkNode [ mkNodeKey n | n <- nodes, mgNodeUnitId n == uid ] uid
          | u <- units
          , BkpExe <- [bhu_kind u]
          , let uid = bhuUnitId u ]

    return $ mkModuleGraph $ nodes ++ link_nodes
  where
    unitSummaries :: BkpHomeUnit -> IO [ModSummary]
    unitSummaries u = do
      let unit_hsc_env = hscSetActiveUnitId (bhuUnitId u) hsc_env
          unit = unLoc (bhu_source u)
          pn = hsPackageName (unLoc (hsunitName unit))

      --  1. Create a HsSrcFile/HsigFile summary for every
      --  explicitly mentioned module/signature.
      decl_summaries <- sequence
        [ hsModuleToModSummary unit_hsc_env pn hsc_src modname hsmod
        | L _ (DeclD hsc_src (L _ modname) hsmod) <- hsunitBody unit ]

      --  2. For each hole which does not already have an hsig file,
      --  create an "empty" hsig file to induce compilation for the
      --  requirement.
      let hsig_set = Set.fromList
            [ ms_mod_name ms
            | ms <- decl_summaries
            , ms_hsc_src ms == HsigFile
            ]
      req_summaries <- sequence
        [ summariseRequirement unit_hsc_env bkp_filename pn mod_name
        | (mod_name, _) <- bhu_insts u
        , not (Set.member mod_name hsig_set) ]

      return (decl_summaries ++ req_summaries)

summariseRequirement :: HscEnv -> FilePath -> PackageName -> ModuleName -> IO ModSummary
summariseRequirement hsc_env bkp_filename pn mod_name = do
    let dflags = hsc_dflags hsc_env
    let home_unit = hsc_home_unit hsc_env
    let fopts = initFinderOpts dflags

    let PackageName pn_fs = pn
    let location = mkHomeModLocation2 fopts mod_name
                    (unsafeEncodeUtf $ unpackFS pn_fs </> moduleNameSlashes mod_name) (os "hsig")

    src_hash <- getFileHash (bkp_filename)
    hi_timestamp <- modificationTimeIfExists (ml_hi_file_ospath location)
    hie_timestamp <- modificationTimeIfExists (ml_hie_file_ospath location)
    let loc = srcLocSpan (mkSrcLoc (mkFastString (bkp_filename)) 1 1)

    let mod = mkHomeModule home_unit mod_name

    extra_sig_imports <- findExtraSigImports hsc_env HsigFile mod_name

    let ms = ModSummary {
        ms_mod = mod,
        ms_mod_name_loc = loc,
        ms_hsc_src = HsigFile,
        ms_location = location,
        ms_hs_hash = src_hash,
        ms_obj_date = Nothing,
        ms_dyn_obj_date = Nothing,
        ms_iface_date = hi_timestamp,
        ms_hie_date = hie_timestamp,
        ms_bytecode_date = Nothing,
        ms_textual_imps = noLoc . generatedImport LookupUser <$> extra_sig_imports,
        ms_parsed_mod = Just (HsParsedModule {
                hpm_module = L loc (HsModule {
                        hsmodExt = XModulePs {
                            hsmodAnn = noAnn,
                            hsmodLayout = EpNoLayout,
                            hsmodDeprecMessage = Nothing,
                            hsmodHaddockModHeader = Nothing
                                             },
                        hsmodName = Just (L (noAnnSrcSpan loc) (toHsModuleName mod_name)),
                        hsmodExports = Nothing,
                        hsmodImports = [],
                        hsmodDecls = []
                    }),
                hpm_src_files = []
            }),
        ms_hspp_file = "", -- none, it came inline
        ms_hspp_opts = dflags,
        ms_hspp_buf = Nothing
        }
    return ms

-- | Up until now, GHC has assumed a single compilation target per source file.
-- Backpack files with inline modules break this model, since a single file
-- may generate multiple output files.  How do we decide to name these files?
-- Should there only be one output file? This function our current heuristic,
-- which is we make a "fake" module and use that.
hsModuleToModSummary :: HscEnv
                     -> PackageName
                     -> HscSource
                     -> ModuleName
                     -> Located (HsModule GhcPs)
                     -> IO ModSummary
hsModuleToModSummary hsc_env pn hsc_src modname
                     hsmod = do
    let imps = hsmodImports (unLoc hsmod)
    -- Sort of the same deal as in GHC.Driver.Pipeline's getLocation
    -- Use the PACKAGE NAME to find the location
    let PackageName unit_fs = pn
        dflags = hsc_dflags hsc_env
        fopts = initFinderOpts dflags
    -- Unfortunately, we have to define a "fake" location in
    -- order to appease the various code which uses the file
    -- name to figure out where to put, e.g. object files.
    -- To add insult to injury, we don't even actually use
    -- these filenames to figure out where the hi files go.
    -- A travesty!
    let location = mkHomeModLocation fopts modname
                             (unsafeEncodeUtf $ unpackFS unit_fs </>
                              moduleNameSlashes modname)
                             (case hsc_src of
                                HsigFile   -> os "hsig"
                                HsBootFile -> os "hs-boot"
                                HsSrcFile  -> os "hs")
                             hsc_src
    -- This duplicates a pile of logic in GHC.Driver.Make
    hi_timestamp <- modificationTimeIfExists (ml_hi_file_ospath location)
    hie_timestamp <- modificationTimeIfExists (ml_hie_file_ospath location)

    let textual_imports =
          map (fmap (rnUnresolvedImportPkgQual (renameRawPkgQual (hsc_unit_env hsc_env))))
              (mkUnresolvedImports dflags modname imps)

    extra_sig_imports <- findExtraSigImports hsc_env hsc_src modname

    let this_mod = mkHomeModule (hsc_home_unit hsc_env) modname
    let ms = ModSummary {
            ms_mod = this_mod,
            ms_mod_name_loc = maybe (getLoc hsmod) getLocA (hsmodName (unLoc hsmod)),
            ms_hsc_src = hsc_src,
            ms_location = location,
            ms_hspp_file = (case hiDir dflags of
                            Nothing -> ""
                            Just d -> d) </> ".." </> moduleNameSlashes modname <.> "hi",
            ms_hspp_opts = dflags,
            ms_hspp_buf = Nothing,
            ms_textual_imps = textual_imports
                           -- We have to do something special here:
                           -- due to merging, requirements may end up with
                           -- extra imports
                           ++ (noLoc . generatedImport LookupUser <$> extra_sig_imports),
            -- This is our hack to get the parse tree to the right spot
            ms_parsed_mod = Just (HsParsedModule {
                    hpm_module = hsmod,
                    hpm_src_files = [] -- TODO if we preprocessed it
                }),
            -- Source hash = fingerprint0, so the recompilation tests do not recompile
            -- too much. In future, if necessary then could get the hash by just hashing the
            -- relevant part of the .bkp file.
            ms_hs_hash = fingerprint0,
            ms_obj_date = Nothing, -- TODO do this, but problem: hi_timestamp is BOGUS
            ms_dyn_obj_date = Nothing, -- TODO do this, but problem: hi_timestamp is BOGUS
            ms_bytecode_date = Nothing,
            ms_iface_date = hi_timestamp,
            ms_hie_date = hie_timestamp
          }

    return ms

-- | Create a new, externally provided hashed unit id from
-- a hash.
newUnitId :: UnitId -> Maybe FastString -> UnitId
newUnitId uid mhash = case mhash of
   Nothing   -> uid
   Just hash -> UnitId (concatFS [unitIdFS uid, fsLit "+", hash])
