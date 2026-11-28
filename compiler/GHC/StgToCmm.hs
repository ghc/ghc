-----------------------------------------------------------------------------
--
-- Stg to C-- code generation
--
-- (c) The University of Glasgow 2004-2006
--
-----------------------------------------------------------------------------

module GHC.StgToCmm ( codeGen, topRhsLFInfo, stgTopBindingsLFInfos ) where

import GHC.Prelude as Prelude

import GHC.Cmm.UniqueRenamer
import GHC.StgToCmm.Prof (initCostCentres, ldvEnter)
import GHC.StgToCmm.Monad
import GHC.StgToCmm.Env
import GHC.StgToCmm.Bind
import GHC.StgToCmm.DataCon
import GHC.StgToCmm.Layout
import GHC.StgToCmm.Utils
import GHC.StgToCmm.Closure
import GHC.StgToCmm.Config
import GHC.StgToCmm.Ticky
import GHC.StgToCmm.Types (ModuleLFInfos, LambdaFormInfo (..))
import GHC.StgToCmm.CgUtils (CgStream)

import GHC.Cmm
import GHC.Cmm.Utils
import GHC.Cmm.CLabel
import GHC.Cmm.Graph

import GHC.Stg.Syntax

import GHC.Types.CostCentre
import GHC.Types.IPE
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.RepType
import GHC.Types.Basic
import GHC.Types.Var.Set ( isEmptyDVarSet )
import GHC.Types.Var.Env ( IdEnv )
import GHC.Types.Unique.DFM
import GHC.Types.Unique.FM
import GHC.Types.Name.Env
import GHC.Types.Name ( isExternalName )

import GHC.Core.DataCon
import GHC.Core.TyCon
import GHC.Core.Multiplicity


import GHC.Utils.Error
import GHC.Utils.Outputable
import GHC.Utils.Logger

import GHC.Utils.TmpFs

import GHC.Data.Stream
import GHC.Data.OrdList

import Control.Monad (when,void, forM_)
import GHC.Utils.Misc
import System.IO.Unsafe
import qualified Data.ByteString as BS
import Data.IORef
import GHC.Utils.Panic
import GHC.Utils.Constants ( debugIsOn )
import GHC.Platform ( Platform )

codeGen :: Logger
        -> TmpFs
        -> StgToCmmConfig
        -> InfoTableProvMap
        -> [TyCon]
        -> CollectedCCs                -- (Local/global) cost-centres needing declaring/registering.
        -> [CgStgTopBinding]           -- Bindings to convert
        -> CgStream CmmGroup (ModuleLFInfos, DetUniqFM) -- See Note [Deterministic Uniques in the CG] on CgStream
                                       -- Output as a stream, so codegen can
                                       -- be interleaved with output

codeGen logger tmpfs cfg (InfoTableProvMap denv _ _) tycons
        cost_centre_info stg_binds
  = do  {     -- cg: run the code generator, and yield the resulting CmmGroup
              -- Using an IORef to store the state is a bit crude, but otherwise
              -- we would need to add a state monad layer which regresses
              -- allocations by 0.5-2%.
        ; cgref <- liftIO $ initC >>= \s -> newIORef s
        ; uniqRnRef <- liftIO $ newIORef emptyDetUFM
        ; let fstate = initFCodeState $ stgToCmmPlatform cfg
        ; let cg :: FCode a -> CgStream CmmGroup a
              cg fcode = do
                (a, cmm) <- liftIO . withTimingSilent logger (text "STG -> Cmm") (`seq` ()) $ do
                         st <- readIORef cgref

                         rnm0 <- readIORef uniqRnRef

                         let
                           ((a, cmm), st') = runC cfg fstate st (getCmm fcode)
                           (rnm1, cmm_renamed) =
                             -- Enable deterministic object code generation by
                             -- renaming uniques deterministically.
                             -- See Note [Object determinism]
                             if stgToCmmObjectDeterminism cfg
                                then detRenameCmmGroup rnm0 cmm -- The yielded cmm will already be renamed.
                                else (rnm0, removeDeterm cmm)

                         -- NB. stub-out cgs_tops and cgs_stmts.  This fixes
                         -- a big space leak.  DO NOT REMOVE!
                         -- This is observed by the #3294 test
                         writeIORef cgref $! (st'{ cgs_tops = nilOL, cgs_stmts = mkNop })
                         writeIORef uniqRnRef $! rnm1

                         return (a, cmm_renamed)
                yield cmm
                return a

        ; cg (mkModuleInit cost_centre_info)

          -- Only for the check below. Forced here, so that it does not keep
          -- the STG alive during code generation.
        ; let !stg_lf_infos
                | debugIsOn = stgTopBindingsLFInfos cfg stg_binds
                | otherwise = emptyNameEnv

        ; mapM_ (cg . cgTopBinding logger tmpfs cfg) stg_binds
                -- Put datatype_stuff (cgTyCon) after code_stuff (cgTopBinding), because the
                -- datatype closure table (for enumeration types) to
                -- (say) PrelBase_True_closure, which is defined in
                -- code_stuff

        ; mapM_ (cg . cgTyCon) tycons

        -- Emit special info tables for everything used in this module
        -- This will only do something if  `-fdistinct-info-tables` is turned on.
        ; mapM_ (\(dc, ns) -> forM_ ns $ \(k, _ss) -> cg (cgDataCon (UsageSite (stgToCmmThisModule cfg) k) dc)) (eltsUDFM denv)

        ; final_state <- liftIO (readIORef cgref)
        ; let cg_id_infos = cgs_binds final_state

          -- See Note [Conveying CAF-info and LFInfo between modules] in
          -- GHC.StgToCmm.Types
        ; let extractInfo info = (name, lf)
                where
                  !name = idName (cg_id info)
                  !lf = cg_lf info

              !generatedInfo
                | stgToCmmOmitIfPragmas cfg
                = emptyNameEnv
                | otherwise
                = mkNameEnv (Prelude.map extractInfo (nonDetEltsUFM cg_id_infos))

          -- See Note [LambdaFormInfos from the final STG]
        ; when debugIsOn $
            forM_ (checkTopLFInfos cfg stg_lf_infos cg_id_infos generatedInfo) $
              pprPanic "codeGen: LambdaFormInfos from the STG differ"

        ; rn_mapping <- liftIO (readIORef uniqRnRef)
        ; liftIO $ debugTraceMsg logger 3 (text "DetRnM mapping:" <+> ppr rn_mapping)

        ; return (generatedInfo, rn_mapping)
        }

{-
Note [Object determinism]
~~~~~~~~~~~~~~~~~~~~~~~~~
Object determinism means that GHC, for the same exact input, produces,
deterministically, byte-for-byte identical objects (.o files, executables,
libraries...) on separate multi-threaded runs.

Deterministic objects are critical, for instance, for reproducible software
packaging and distribution, or build systems with content-sensitive
recompilation avoidance.

The main cause of non-determinism in objects comes from the non-deterministic
uniques leaking into the generated code. Apart from uniques previously affecting
determinism both directly by showing up in symbol labels and indirectly, e.g. in
the CLabel Ord instance, GHC already did a lot deterministically (modulo bugs)
by the time we set out to achieve full object determinism:

* The Simplifier is deterministic in the optimisations it applies (c.f. #25170)

* Interface files are deterministic (which depends on the previous bullet)

* The Cmm/NCG pipeline processes sections in a deterministic order, so the final
  object sections, closures, data, etc., are already always outputted in the
  same order for the same module.

Beyond fixing small bugs in the above bullets and other smaller non-determinism
leaks like the Ord instance of CLabels, we must ensure that/do the following to
make GHC produce fully deterministic objects:

* In STG -> Cmm, deterministically /rename/ all non-external uniques in the Cmm
  chunk, deterministically, before yielding. See Note [Renaming uniques deterministically]
  in GHC.Cmm.UniqueRenamer. This pass is necessary for object determinism but
  is currently guarded by -fobject-determinism.

* Multiple Cmm passes work with non-deterministic @LabelMap@s -- that doesn't
  change since they are both important for performance and do not affect the
  determinism of the end result. As after the renaming pass the uniques are all
  produced deterministically, the orderings observable by the map are also going
  to be deterministic. In the brief period before a CmmGroup has been renamed,
  a list instead of LabelMap is used to preserve the ordering.
  See Note [DCmmGroup vs CmmGroup or: Deterministic Info Tables] in GHC.Cmm.

* In the code generation pipeline from Cmm onwards, when new uniques need to be
  created for a given pass, use @UniqDSM@ instead of the previously used @UniqSM@.
  @UniqDSM@ supplies uniques iteratively, guaranteeing uniques produced by the
  backend are deterministic accross runs.
  See Note [Deterministic Uniques in the CG] in GHC.Types.Unique.DSM.

Also, c.f. Note [Unique Determinism]
-}


---------------------------------------------------------------
--      Top-level bindings
---------------------------------------------------------------

{- 'cgTopBinding' is only used for top-level bindings, since they need
to be allocated statically (not in the heap) and need to be labelled.
No unboxed bindings can happen at top level.

In the code below, the static bindings are accumulated in the
@MkCgState@, and transferred into the ``statics'' slot by @forkStatics@.
This is so that we can write the top level processing in a compositional
style, with the increasing static environment being plumbed as a state
variable. -}

cgTopBinding :: Logger -> TmpFs -> StgToCmmConfig -> CgStgTopBinding -> FCode ()
cgTopBinding logger tmpfs cfg = \case
    StgTopLifted (StgNonRec id rhs) -> do
        let (info, fcode) = cgTopRhs cfg NonRecursive id rhs
        fcode
        addBindC info

    StgTopLifted (StgRec pairs) -> do
        let (bndrs, rhss) = unzip pairs
        let pairs' = zip bndrs rhss
            r = unzipWith (cgTopRhs cfg Recursive) pairs'
            (infos, fcodes) = unzip r
        addBindsC infos
        sequence_ fcodes

    StgTopStringLit id str -> do
        let label = mkBytesLabel (idName id)
        -- emit either a CmmString literal or dump the string in a file and emit a
        -- CmmFileEmbed literal.  If binary blobs aren't supported,
        -- the threshold in `cfg` will be 0.
        -- See Note [Embedding large binary blobs] in GHC.CmmToAsm.Ppr
        let asString = case stgToCmmBinBlobThresh cfg of
              Just bin_blob_threshold -> fromIntegral (BS.length str) <= bin_blob_threshold
              Nothing                -> True

            (lit,decl) = if asString
              then mkByteStringCLit label str
              else unsafePerformIO $ do
                     bFile <- newTempName logger tmpfs (stgToCmmTmpDir cfg) TFL_CurrentModule ".dat"
                     BS.writeFile bFile str
                     return $ mkFileEmbedLit label bFile (BS.length str)
        emitDecl decl
        addBindC (litIdInfo (stgToCmmPlatform cfg) id mkLFStringLit lit)


cgTopRhs :: StgToCmmConfig -> RecFlag -> Id -> CgStgRhs -> (CgIdInfo, FCode ())
        -- The Id is passed along for setting up a binding...

cgTopRhs cfg _rec bndr rhs@(StgRhsCon _cc con mn _ts args _typ)
  = cgTopRhsCon cfg bndr (topRhsLFInfo (stgToCmmPlatform cfg) bndr rhs)
                con mn (assertNonVoidStgArgs args)
      -- con args are always non-void,
      -- see Note [Post-unarisation invariants] in GHC.Stg.Unarise

cgTopRhs cfg rec bndr rhs@(StgRhsClosure fvs cc _upd_flag args body _typ)
  = assertPpr (isEmptyDVarSet fvs) (text "fvs:" <> ppr fvs) $   -- There should be no free variables
    cgTopRhsClosure platform rec bndr (topRhsLFInfo platform bndr rhs) cc args body
  where
    platform = stgToCmmPlatform cfg

---------------------------------------------------------------
--      LambdaFormInfos of the top-level bindings
---------------------------------------------------------------

{-
Note [LambdaFormInfos from the final STG]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The 'LambdaFormInfo' of a top-level binder depends on its STG right-hand side
only, not on the code generated for it:

* a constructor application: 'mkConLFInfo', also when 'cgTopRhsCon' uses a
  precomputed static closure;
* a closure: 'mkClosureLFInfo' at top level with no free variables, also for
  the special forms of 'cgTopRhsClosure' (IND_STATIC, unpack-cstring);
* a string literal: 'mkLFStringLit'.

'topRhsLFInfo' computes the first two, and 'cgTopRhs' uses it, so the code
generator and 'stgTopBindingsLFInfos' cannot drift apart.
'stgTopBindingsLFInfos' gives, without running the code generator, the
entries 'codeGen' puts into its 'ModuleLFInfos' for the top-level binders.
The driver can thus complete an interface from the final STG (T910).

'codeGen' may record more binders than the top-level ones: the case binders
of an unpack-cstring thunk at -O0 ('isUnpackCStringClosure'). They have
Internal names, so 'GHC.Iface.Make' never looks them up.

In a DEBUG compiler 'codeGen' checks, at its end, that:

* every top-level binder has the same 'LambdaFormInfo' in both maps;
* every other binder it recorded has an Internal name.

The check is skipped under 'stgToCmmHook', which does not call 'codeGen'.
-}

-- | The 'LambdaFormInfo' of a top-level binder, from its right-hand side.
-- See Note [LambdaFormInfos from the final STG].
topRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
topRhsLFInfo _ _ (StgRhsCon _cc con _mn _ts _args _typ)
  = mkConLFInfo con
topRhsLFInfo platform bndr (StgRhsClosure _fvs _cc upd_flag args _body _typ)
  = mkClosureLFInfo platform bndr TopLevel [] upd_flag args

-- | The 'LambdaFormInfo's 'codeGen' returns for the top-level binders of these
-- bindings, computed from the STG alone. The values are evaluated.
-- See Note [LambdaFormInfos from the final STG].
stgTopBindingsLFInfos :: StgToCmmConfig -> [CgStgTopBinding] -> ModuleLFInfos
stgTopBindingsLFInfos cfg binds
  -- As in 'codeGen'
  | stgToCmmOmitIfPragmas cfg = emptyNameEnv
  | otherwise                 = mkNameEnv (concatMap top_binding binds)
  where
    platform = stgToCmmPlatform cfg

    top_binding (StgTopLifted (StgNonRec bndr rhs)) = [top_rhs bndr rhs]
    top_binding (StgTopLifted (StgRec pairs))       = Prelude.map (uncurry top_rhs) pairs
    top_binding (StgTopStringLit bndr _)            = [entry bndr mkLFStringLit]

    top_rhs bndr rhs = entry bndr (topRhsLFInfo platform bndr rhs)

    -- Evaluate the value with the pair, so the map does not keep the STG alive
    entry bndr !lf = (idName bndr, lf)

-- | Compare the result of 'stgTopBindingsLFInfos' with the bindings and
-- the 'ModuleLFInfos' of 'codeGen'. Just the differences, if any.
-- See Note [LambdaFormInfos from the final STG].
checkTopLFInfos :: StgToCmmConfig -> ModuleLFInfos -> IdEnv CgIdInfo -> ModuleLFInfos
                -> Maybe SDoc
checkTopLFInfos cfg from_stg cg_id_infos generated
  | null missing, null differ, null extra = Nothing
  | otherwise
  = Just $ vcat
      [ text "Missing in codeGen:" <+> ppr missing
      , text "Different:" <+> vcat (Prelude.map ppr_differ differ)
      , text "External, not top-level:" <+> ppr extra
      ]
  where
    omit = stgToCmmOmitIfPragmas cfg

    -- Top-level binders that codeGen did not record
    missing = [ u | (u, _) <- nonDetUFMToList from_stg
                  , not (elemUFM_Directly u generated) ]

    infos = nonDetEltsUFM cg_id_infos

    differ = [ (cg_id info, cg_lf info, lf)
             | not omit
             , info <- infos
             , Just lf <- [lookupNameEnv from_stg (idName (cg_id info))]
             , not (eqLFInfo lf (cg_lf info)) ]

    extra = [ cg_id info
            | not omit
            , info <- infos
            , let name = idName (cg_id info)
            , not (elemNameEnv name from_stg)
            , isExternalName name ]

    ppr_differ (bndr, lf_cg, lf_stg)
      = ppr bndr <+> text "codeGen:" <+> ppr lf_cg <+> text "STG:" <+> ppr lf_stg

-- | Equality of 'LambdaFormInfo's, for 'checkTopLFInfos'.
eqLFInfo :: LambdaFormInfo -> LambdaFormInfo -> Bool
eqLFInfo (LFReEntrant t1 a1 f1 d1) (LFReEntrant t2 a2 f2 d2)
  = isTopLevel t1 == isTopLevel t2 && a1 == a2 && f1 == f2 && d1 == d2
eqLFInfo (LFThunk t1 f1 u1 s1 m1) (LFThunk t2 f2 u2 s2 m2)
  = isTopLevel t1 == isTopLevel t2 && f1 == f2 && u1 == u2 && s1 == s2 && m1 == m2
eqLFInfo (LFCon c1)    (LFCon c2)    = c1 == c2
eqLFInfo (LFUnknown m1) (LFUnknown m2) = m1 == m2
eqLFInfo LFUnlifted    LFUnlifted    = True
eqLFInfo LFLetNoEscape LFLetNoEscape = True
eqLFInfo _             _             = False


---------------------------------------------------------------
--      Module initialisation code
---------------------------------------------------------------

mkModuleInit
        :: CollectedCCs         -- cost centre info
        -> FCode ()

mkModuleInit cost_centre_info
  = do  { initCostCentres cost_centre_info
        }


---------------------------------------------------------------
--   Generating static stuff for algebraic data types, including
--     * entry code for each data con
--     * info table for each data con
--     * for enumerations, a table of all the closures
---------------------------------------------------------------

---------------------------------------------------------------
--      Data type constructors
---------------------------------------------------------------
cgTyCon :: TyCon -> FCode ()
-- Generate static data for each algebraic data type
cgTyCon tycon
  | not (isBoxedDataTyCon tycon)  -- Type families, newtypes, and `type data` constructors
  = return ()

  | otherwise   -- An honest-to-goodness algebraic data type
  = do { -- Emit normal info_tables, for data constructors defined in this module.
         mapM_ (cgDataCon DefinitionSite) (tyConDataCons tycon)

       ; when (isEnumerationTyCon tycon) $
         cgEnumerationTyCon tycon }

cgEnumerationTyCon :: TyCon -> FCode ()
-- Generate a table of static closures for an enumeration type.
-- Note that the closure pointers in the table are tagged.
cgEnumerationTyCon tycon
  = do platform <- getPlatform
       emitRODataLits (mkClosureTableLabel (tyConName tycon) NoCafRefs)
             [ CmmLabelOff (mkClosureLabel (dataConName con) NoCafRefs)
                           (fromDynTag (tagForCon platform con))
             | con <- tyConDataCons tycon]

cgDataCon :: ConInfoTableLocation -> DataCon -> FCode ()
-- Generate the entry code, info tables, and (for niladic constructor)
-- the static closure, for a constructor.
cgDataCon mn data_con
  = do  { massert (not (isUnboxedTupleDataCon data_con || isUnboxedSumDataCon data_con))
        ; profile <- getProfile
        ; platform <- getPlatform
        ; let
            (tot_wds, --  #ptr_wds + #nonptr_wds
             ptr_wds) --  #ptr_wds
              = mkVirtConstrSizes profile arg_reps

            nonptr_wds   = tot_wds - ptr_wds

            dyn_info_tbl =
              mkDataConInfoTable profile data_con mn False ptr_wds nonptr_wds

            -- We're generating info tables, so we don't know and care about
            -- what the actual arguments are. Using () here as the place holder.
            arg_reps :: [PrimRep]
            arg_reps = [ rep_ty
                       | ty <- dataConRepArgTys data_con
                       , rep_ty <- typePrimRep (scaledThing ty)
                       ]

        ; emitClosureAndInfoTable platform dyn_info_tbl NativeDirectCall [] $
            -- NB: the closure pointer is assumed *untagged* on
            -- entry to a constructor.  If the pointer is tagged,
            -- then we should not be entering it.  This assumption
            -- is used in ldvEnter and when tagging the pointer to
            -- return it.
            -- NB 2: We don't set CC when entering data (WDP 94/06)
            do { tickyEnterDynCon
               ; let node = CmmReg $ nodeReg platform
               ; ldvEnter node
               ; tickyReturnOldCon (length arg_reps)
               ; void $ emitReturn [cmmOffsetB platform node (fromDynTag (tagForCon platform data_con))]
               }
                    -- The case continuation code expects a tagged pointer
        }
