{-
(c) The GRASP/AQUA Project, Glasgow University, 1993-1998

\section{Code output phase}
-}

module GHC.Driver.CodeOutput
   ( codeOutput
   , outputForeignStubs
   , profilingInitCode
   , ipInitCode
   )
where

import GHC.Prelude
import GHC.Platform
import GHC.ForeignSrcLang
import GHC.Data.FastString
import GHC.Core.Lint ( lintMessage )

import GHC.CmmToAsm     ( nativeCodeGen )
import GHC.CmmToLlvm    ( llvmCodeGen )

import GHC.CmmToC           ( cmmToC )
import GHC.Cmm.Lint         ( cmmLint )
import GHC.Cmm
import GHC.Cmm.CLabel

import GHC.StgToCmm.CgUtils (CgStream)

import GHC.Driver.DynFlags
import GHC.Driver.Config.Finder    ( initFinderOpts   )
import GHC.Driver.Config.CmmToAsm  ( initNCGConfig    )
import GHC.Driver.Config.CmmToLlvm ( initLlvmCgConfig )
import GHC.Driver.LlvmConfigCache  (LlvmConfigCache)
import GHC.Driver.Ppr
import GHC.Driver.Backend

import GHC.Data.OsPath qualified as OsPath
import qualified GHC.Data.ShortText as ST
import GHC.Data.Stream           ( liftIO )
import qualified GHC.Data.Stream as Stream

import GHC.Utils.TmpFs


import GHC.Utils.Error
import GHC.Utils.Outputable
import GHC.Utils.Logger
import GHC.Utils.Exception ( bracket )
import GHC.Utils.Ppr (Mode(..))
import GHC.Utils.Panic.Plain ( panic, pgmError )

import GHC.Unit
import GHC.Unit.Finder      ( mkStubPaths )

import GHC.Types.CostCentre
import GHC.Types.ForeignStubs
import GHC.Types.Unique.DSM
import GHC.Types.Unique.Supply ( UniqueTag(..) )
import GHC.Types.Unique ( uniqueTag )

import System.IO
import Data.Set (Set)
import qualified Data.Set as Set

{-
************************************************************************
*                                                                      *
\subsection{Steering}
*                                                                      *
************************************************************************
-}

codeOutput
    :: forall a.
       Logger
    -> TmpFs
    -> LlvmConfigCache
    -> DynFlags
    -> UnitState
    -> Module
    -> FilePath
    -> ModLocation
    -> (a -> ForeignStubs)
    -> [(ForeignSrcLang, FilePath)]
    -- ^ additional files to be compiled with the C compiler
    -> Set UnitId -- ^ Dependencies
    -> DUniqSupply -- ^ The deterministic unique supply to run the CgStream.
                   -- See Note [Deterministic Uniques in the CG]
    -> CgStream RawCmmGroup a -- ^ Compiled C--
    -> IO (FilePath,
           (Bool{-stub_h_exists-}, Maybe FilePath{-stub_c_exists-}),
           [(ForeignSrcLang, FilePath)]{-foreign_fps-},
           a)
codeOutput logger tmpfs llvm_config dflags unit_state this_mod filenm location genForeignStubs foreign_fps pkg_deps dus0
  cmm_stream
  =
    do  {
        -- Lint each CmmGroup as it goes past
        ; let linted_cmm_stream =
                 if gopt Opt_DoCmmLinting dflags
                    then Stream.mapM (liftIO . do_lint) cmm_stream
                    else cmm_stream

              do_lint cmm = withTimingSilent logger
                  (text "CmmLint"<+>brackets (ppr this_mod))
                  (const ()) $ do
                { case cmmLint (targetPlatform dflags) cmm of
                        Just err -> do { lintMessage logger err
                                       ; ghcExit logger 1
                                       }
                        Nothing  -> return ()
                ; return cmm
                }

        ; let stream_w_ctors_dtors :: CgStream RawCmmGroup (ForeignStubs, a)
              stream_w_ctors_dtors = do
                  { a <- linted_cmm_stream
                  ; let stubs = genForeignStubs a
                  ; emitInitializerDecls this_mod stubs
                  ; emitFinalizerDecls this_mod stubs
                  ; return (stubs, a) }

        ; let (dus1, out_stream) = splitOutputUniques dflags dus0 stream_w_ctors_dtors
        ; (stubs, a) <- case backendCodeOutput (backend dflags) of
             Just NcgCodeOutput  -> outputAsm logger dflags this_mod location filenm dus1
                                              out_stream
             Just ViaCCodeOutput -> outputC logger dflags filenm dus1 out_stream pkg_deps
             Just LlvmCodeOutput -> outputLlvm logger llvm_config dflags filenm dus1 out_stream
             Just JSCodeOutput   -> outputJS logger llvm_config dflags filenm stream_w_ctors_dtors
             Nothing             -> panic $ "backendCodeOutput: " ++ show (backend dflags) ++ " doesn't support code output"
        ; stubs_exist <- outputForeignStubs logger tmpfs dflags unit_state this_mod location stubs
        ; return (filenm, stubs_exist, foreign_fps, a)
        }

-- | The supply the backend runs on, and the stream it consumes. Without
--   object determinism both share the given supply. With it, the stream's
--   own effects run on the given supply and the backend on a supply of its
--   own.
--
-- See Note [The unique supplies of code output].
splitOutputUniques :: DynFlags -> DUniqSupply -> CgStream RawCmmGroup a
                   -> (DUniqSupply, CgStream RawCmmGroup a)
splitOutputUniques dflags dus0 cmm_stream
  | gopt Opt_ObjectDeterminism dflags = (backend_us, withOwnSupply cmm_us cmm_stream)
  | otherwise                         = (cmm_us, cmm_stream)
  where
    cmm_us = newTagDUniqSupply CodeGenTag dus0
    -- Starts where the stream's own uniques never get to.
    backend_us = initDUniqSupply (uniqueTag CodeGenTag) (2 ^ (32 :: Int))

-- | Run the stream's own effects on the given supply, and leave the
--   consumer's supply to the consumer.
withOwnSupply :: DUniqSupply -> CgStream a b -> CgStream a b
withOwnSupply us0 str = Stream.Stream $ \f g ->
  let go !_ (Stream.Done b)    = g b
      go us (Stream.Yield a k) = Stream.Effect $ UDSMT $ \backend_us -> do
        (a', backend_us') <- runUDSMT backend_us (f a)
        return (Stream.Yield a' (go us k), backend_us')
      go us (Stream.Effect m)  = Stream.Effect $ UDSMT $ \backend_us -> do
        (k, us') <- runUDSMT us m
        let !k' = go us' k
        return (k', backend_us)
  in go us0 (Stream.runStream str)

{- Note [The unique supplies of code output]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Two parts of code output draw uniques: the stream of raw Cmm, which names
local symbols of the object, and the backend, which consumes the stream group
by group. With one supply shared between them, the stream's uniques depend on
how many the backend drew before. 'hscWriteIfaceAfterCafAnalysis' runs the
whole stream before the backend (Note [Writing the interface after CAF
analysis] in GHC.Driver.Main.Compile), so its objects would differ from those
of the normal, interleaved path.

Under -fobject-determinism the two therefore draw from separate supplies
('withOwnSupply'). The stream then draws the same uniques on both paths, and
the objects are the same. The backend's supply starts at 2^32, which the
stream never reaches; a separate tag would not keep them apart, because the
backends retag what they draw with 'CodeGenTag'. Without the flag one supply
is shared, as before.

Running the whole stream before the backend on every path would also work,
but keeps the module's Cmm live and is measurably slower.
-}

-- | See Note [Initializers and finalizers in Cmm] in GHC.Cmm.InitFini for details.
emitInitializerDecls, emitFinalizerDecls :: Module -> ForeignStubs -> CgStream RawCmmGroup ()
emitInitializerDecls = emitInitFiniArrayDecls InitArray mkInitializerArrayLabel getInitializers
emitFinalizerDecls   = emitInitFiniArrayDecls FiniArray mkFinalizerArrayLabel   getFinalizers

emitInitFiniArrayDecls :: SectionType -> (Module -> CLabel) -> (CStub -> [CLabel])
                       -> Module -> ForeignStubs -> CgStream RawCmmGroup ()
emitInitFiniArrayDecls sect_type mk_lbl get_labels this_mod (ForeignStubs _ cstub)
  | labels <- get_labels cstub
  , not $ null labels =
      let lbl     = mk_lbl this_mod
          sect    = Section sect_type lbl
          statics = CmmStaticsRaw lbl
            [ CmmStaticLit $ CmmLabel fn_name
            | fn_name <- labels
            ]
    in Stream.yield [CmmData sect statics]
emitInitFiniArrayDecls _ _ _ _ _ = return ()

doOutput :: String -> (Handle -> IO a) -> IO a
doOutput filenm io_action = bracket (openFile filenm WriteMode) hClose io_action

{-
************************************************************************
*                                                                      *
\subsection{C}
*                                                                      *
************************************************************************
-}

outputC :: Logger
        -> DynFlags
        -> FilePath
        -> DUniqSupply -- ^ The deterministic uniq supply to run the CgStream
                       -- See Note [Deterministic Uniques in the CG]
        -> CgStream RawCmmGroup a
        -> Set UnitId
        -> IO a
outputC logger dflags filenm dus cmm_stream unit_deps =
  withTiming logger (text "C codegen") (\a -> seq a () {- FIXME -}) $ do
    let pkg_names = map unitIdString (Set.toAscList unit_deps)
    doOutput filenm $ \ h -> fmap fst $ runUDSMT dus $ do
      liftIO $ do
        hPutStr h ("/* GHC_PACKAGES " ++ unwords pkg_names ++ "\n*/\n")
        hPutStr h "#include \"Stg.h\"\n"
      let platform = targetPlatform dflags
          writeC cmm = do
            let doc = cmmToC platform cmm
            putDumpFileMaybe logger Opt_D_dump_c_backend
                          "C backend output"
                          FormatC
                          doc
            let ctx = initSDocContext dflags PprCode
            printSDocLn ctx LeftMode h doc
      Stream.consume cmm_stream id (liftIO . writeC)

{-
************************************************************************
*                                                                      *
\subsection{Assembler}
*                                                                      *
************************************************************************
-}

outputAsm :: Logger
          -> DynFlags
          -> Module
          -> ModLocation
          -> FilePath
          -> DUniqSupply -- ^ The deterministic uniq supply to run the CgStream
                         -- See Note [Deterministic Uniques in the CG]
          -> CgStream RawCmmGroup a
          -> IO a
outputAsm logger dflags this_mod location filenm dus cmm_stream = do
  -- Update tag of uniques in Stream
  debugTraceMsg logger 4 (text "Outputing asm to" <+> text filenm)
  let ncg_config = initNCGConfig dflags this_mod
  {-# SCC "OutputAsm" #-} doOutput filenm $
    \h -> {-# SCC "NativeCodeGen" #-}
      fmap fst $
      runUDSMT dus $ setTagUDSMT CodeGenTag $
      nativeCodeGen logger (toolSettings dflags) ncg_config location h cmm_stream

{-
************************************************************************
*                                                                      *
\subsection{LLVM}
*                                                                      *
************************************************************************
-}

outputLlvm :: Logger -> LlvmConfigCache -> DynFlags -> FilePath
           -> DUniqSupply -- ^ The deterministic uniq supply to run the CgStream
                          -- See Note [Deterministic Uniques in the CG]
           -> CgStream RawCmmGroup a -> IO a
outputLlvm logger llvm_config dflags filenm dus cmm_stream = do
  lcg_config <- initLlvmCgConfig logger llvm_config dflags
  {-# SCC "llvm_output" #-} doOutput filenm $
    \f -> {-# SCC "llvm_CodeGen" #-}
      llvmCodeGen logger lcg_config f dus cmm_stream

{-
************************************************************************
*                                                                      *
\subsection{JavaScript}
*                                                                      *
************************************************************************
-}
outputJS :: Logger -> LlvmConfigCache -> DynFlags -> FilePath -> CgStream RawCmmGroup a -> IO a
outputJS _ _ _ _ _ = pgmError $ "codeOutput: Hit JavaScript case. We should never reach here!"
                              ++ "\nThe JS backend should shortcircuit to StgToJS after Stg."
                              ++ "\nIf you reached this point then you've somehow made it to Cmm!"

{-
************************************************************************
*                                                                      *
\subsection{Foreign import/export}
*                                                                      *
************************************************************************
-}

{-
Note [Packaging libffi headers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The C code emitted by GHC for libffi adjustors must depend upon the ffi_arg type,
defined in <ffi.h>. For this reason, we must ensure that <ffi.h> is available
in binary distributions. To do so, we install these headers as part of the
`rts` package.
-}

outputForeignStubs
    :: Logger
    -> TmpFs
    -> DynFlags
    -> UnitState
    -> Module
    -> ModLocation
    -> ForeignStubs
    -> IO (Bool,         -- Header file created
           Maybe FilePath) -- C file created
outputForeignStubs logger tmpfs dflags unit_state mod location stubs
 = do
   stub_c <- newTempName logger tmpfs (tmpDir dflags) TFL_CurrentModule "c"

   case stubs of
     NoStubs ->
        return (False, Nothing)

     ForeignStubs (CHeader h_code) (CStub c_code _ _) -> do
        let
            stub_c_output_d = pprCode c_code
            stub_c_output_w = showSDoc dflags stub_c_output_d

            -- Header file protos for "foreign export"ed functions.
            stub_h_output_d = pprCode h_code
            stub_h_output_w = showSDoc dflags stub_h_output_d

        putDumpFileMaybe logger Opt_D_dump_foreign
                      "Foreign export header file"
                      FormatC
                      stub_h_output_d

        -- we need the #includes from the rts package for the stub files
        let rts_includes =
               let mrts_pkg = lookupUnitId unit_state rtsUnitId
                   mk_include i = "#include \"" ++ ST.unpack i ++ "\"\n"
               in case mrts_pkg of
                    Just rts_pkg -> concatMap mk_include (unitIncludes rts_pkg)
                    -- The Nothing case only happens when compiling
                    -- foreign stubs for the rts library itself (e.g.
                    -- building with +ipe), and the rts unit is not
                    -- registered yet.
                    --
                    -- The generated stubs may still use RTS API, so
                    -- we must ensure that Rts.h is included,
                    -- otherwise we may run into regressions (#26779).
                    Nothing -> "#include \"Rts.h\"\n"

            -- wrapper code mentions the ffi_arg type, which comes from ffi.h
            ffi_includes
              | platformMisc_libFFI $ platformMisc dflags = "#include \"rts/ghc_ffi.h\"\n"
              | otherwise = ""

        -- The header path is computed from the module source path, which
        -- does not exist when loading interface core bindings for Template
        -- Haskell for non-home modules (e.g. when compiling in separate
        -- invocations of oneshot mode).
        -- Stub headers are only generated for foreign exports.
        -- Since those aren't supported for TH with bytecode at the moment,
        -- it doesn't make much of a difference.
        -- In any case, if a stub dir was specified explicitly by the user, it
        -- would be used nonetheless.
        stub_h_file_exists <-
          case mkStubPaths (initFinderOpts dflags) (moduleName mod) location of
            Nothing -> pure False
            Just stub_h -> do
              OsPath.createDirectoryIfMissing True (OsPath.takeDirectory stub_h)
              outputForeignStubs_help (OsPath.unsafeDecodeUtf stub_h) stub_h_output_w
                    ("#include <HsFFI.h>\n" ++ cplusplus_hdr) cplusplus_ftr

        putDumpFileMaybe logger Opt_D_dump_foreign
                      "Foreign export stubs" FormatC stub_c_output_d

        stub_c_file_exists
           <- outputForeignStubs_help stub_c stub_c_output_w
                (rts_includes ++
                 ffi_includes) ""

        return (stub_h_file_exists, if stub_c_file_exists
                                       then Just stub_c
                                       else Nothing )
 where
   cplusplus_hdr = "#if defined(__cplusplus)\nextern \"C\" {\n#endif\n"
   cplusplus_ftr = "#if defined(__cplusplus)\n}\n#endif\n"

-- It is more than likely that the stubs file will
-- turn out to be empty, in which case no file should be created.
outputForeignStubs_help :: FilePath -> String -> String -> String -> IO Bool
outputForeignStubs_help _fname ""      _header _footer = return False
outputForeignStubs_help fname doc_str header footer
   = do writeFile fname (header ++ doc_str ++ '\n':footer ++ "\n")
        return True

-- -----------------------------------------------------------------------------
-- Initialising cost centres

-- We must produce declarations for the cost-centres defined in this
-- module;

-- | Generate code to initialise cost centres
profilingInitCode :: Platform -> Module -> CollectedCCs -> CStub
profilingInitCode platform this_mod (local_CCs, singleton_CCSs)
 = {-# SCC profilingInitCode #-}
   initializerCStub platform fn_name decls body
 where
   pdocC = pprCLabel platform
   fn_name = mkInitializerStubLabel this_mod (fsLit "prof_init")
   decls = vcat
        $  map emit_cc_decl local_CCs
        ++ map emit_ccs_decl singleton_CCSs
        ++ [emit_cc_list local_CCs]
        ++ [emit_ccs_list singleton_CCSs]
   body = vcat
        [ text "registerCcList" <> parens local_cc_list_label <> semi
        , text "registerCcsList" <> parens singleton_cc_list_label <> semi
        ]
   emit_cc_decl cc =
       text "extern CostCentre" <+> cc_lbl <> text "[];"
     where cc_lbl = pdocC (mkCCLabel cc)
   local_cc_list_label = text "local_cc_" <> ppr this_mod
   emit_cc_list ccs =
      text "static CostCentre *" <> local_cc_list_label <> text "[] ="
      <+> braces (vcat $ [ pdocC (mkCCLabel cc) <> comma
                         | cc <- ccs
                         ] ++ [text "NULL"])
      <> semi

   emit_ccs_decl ccs =
       text "extern CostCentreStack" <+> ccs_lbl <> text "[];"
     where ccs_lbl = pdocC (mkCCSLabel ccs)
   singleton_cc_list_label = text "singleton_cc_" <> ppr this_mod
   emit_ccs_list ccs =
      text "static CostCentreStack *" <> singleton_cc_list_label <> text "[] ="
      <+> braces (vcat $ [ pdocC (mkCCSLabel cc) <> comma
                         | cc <- ccs
                         ] ++ [text "NULL"])
      <> semi

-- | Generate code to initialise info pointer origin
-- See Note [Mapping Info Tables to Source Positions]
ipInitCode
  :: Bool            -- is Opt_InfoTableMap enabled or not
  -> Platform
  -> Module
  -> CStub
ipInitCode do_info_table platform this_mod
  | not do_info_table = mempty
  | otherwise = initializerCStub platform fn_nm ipe_buffer_decl body
 where
   fn_nm = mkInitializerStubLabel this_mod (fsLit "ip_init")

   body = text "registerInfoProvList" <> parens (text "&" <> ipe_buffer_label) <> semi

   ipe_buffer_label = pprCLabel platform (mkIPELabel this_mod)

   ipe_buffer_decl =
       text "extern IpeBufferListNode" <+> ipe_buffer_label <> text ";"
