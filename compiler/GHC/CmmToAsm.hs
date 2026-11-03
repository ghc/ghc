-- -----------------------------------------------------------------------------
--
-- (c) The University of Glasgow 1993-2004
--
--
-- -----------------------------------------------------------------------------

-- | Note [Native code generator]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- The native-code generator has machine-independent and
-- machine-dependent modules.
--
-- This module ("GHC.CmmToAsm") is the top-level machine-independent
-- module.  Before entering machine-dependent land, we do some
-- machine-independent optimisations (defined below) on the
-- 'CmmStmts's. (Which ideally would be folded into CmmOpt ...)
--
-- We convert to the machine-specific 'Instr' datatype with
-- 'cmmCodeGen', assuming an infinite supply of registers.  We then use
-- a (mostly) machine-independent register allocator to rejoin
-- reality.  Obviously, 'regAlloc' has machine-specific helper
-- functions (see the used register allocator for details).
--
-- Finally, we order the basic blocks of the function so as to minimise
-- the number of jumps between blocks, by utilising fallthrough wherever
-- possible. On x86-64, short blocks, loop heads above all, are then copied over
-- jumps to them (Note [Copying small blocks] in GHC.CmmToAsm.BlockLayout).
--
-- The machine-dependent bits are generally contained under
--  GHC/CmmToAsm/<Arch>/* and generally breaks down as follows:
--
--   * "Regs": Everything about the target platform's machine
--     registers (and immediate operands, and addresses, which tend to
--     intermingle/interact with registers).
--
--   * "Instr":  Includes the 'Instr' datatype plus a miscellany of other things
--     (e.g., 'targetDoubleSize', 'smStablePtrTable', ...)
--
--   * "CodeGen":  is where 'Cmm' stuff turns into
--     machine instructions.
--
--   * "Ppr": 'pprInstr' turns an 'Instr' into text (well, really
--     a 'SDoc').
--
-- The register allocators lives under GHC.CmmToAsm.Reg.*, there is both a Linear and a Graph
-- based register allocator. Both of which have their own notes describing them. They
-- are mostly platform independent.
--
-- -}
--
module GHC.CmmToAsm
   ( nativeCodeGen

   -- * Test-only exports: see #12744
   -- used by testGraphNoSpills, which needs to access
   -- the register allocator intermediate data structures
   -- cmmNativeGen emits
   , cmmNativeGen
   , NcgImpl(..)
   )
where

import GHC.Prelude

import qualified GHC.CmmToAsm.X86   as X86
import qualified GHC.CmmToAsm.PPC   as PPC
import qualified GHC.CmmToAsm.AArch64 as AArch64
import qualified GHC.CmmToAsm.Wasm as Wasm32
import qualified GHC.CmmToAsm.RV64  as RV64
import qualified GHC.CmmToAsm.LA64 as LA64

import GHC.CmmToAsm.Reg.Liveness
import qualified GHC.CmmToAsm.Reg.Linear                as Linear

import qualified GHC.Data.Graph.Color                   as Color
import qualified GHC.CmmToAsm.Reg.Graph                 as Color
import qualified GHC.CmmToAsm.Reg.Graph.Stats           as Color
import qualified GHC.CmmToAsm.Reg.Graph.TrivColorable   as Color

import GHC.Utils.Asm
import GHC.CmmToAsm.Reg.Target
import GHC.Platform
import GHC.CmmToAsm.BlockLayout as BlockLayout
import GHC.Settings.Config
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.PIC
import GHC.Platform.Reg
import GHC.Platform.Reg.Class (RegClass)
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.CFG
import GHC.CmmToAsm.Dwarf
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Types
import GHC.Cmm.DebugBlock

import GHC.Cmm.BlockId
import GHC.StgToCmm.CgUtils ( fixStgRegisters )
import GHC.Cmm
import GHC.Cmm.Dataflow.Label
import GHC.Cmm.GenericOpt
import GHC.Cmm.CLabel

import GHC.Types.Unique.FM
import GHC.Types.Unique.DSM
import GHC.Driver.DynFlags
import GHC.Utils.Misc
import GHC.Utils.Logger

import GHC.Utils.BufHandle
import GHC.Utils.Outputable as Outputable
import GHC.Utils.Panic
import GHC.Utils.Error

import GHC.Data.FastString
import GHC.Types.Unique.Set
import GHC.Unit
import GHC.StgToCmm.CgUtils (CgStream)
import GHC.Data.Stream (liftIO)
import qualified GHC.Data.Stream as Stream
import GHC.Settings

import Data.List (sortBy)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Maybe
import Data.Ord         ( comparing )
import Control.Monad
import System.IO
import System.Directory ( getCurrentDirectory )

--------------------
nativeCodeGen :: forall a . Logger -> ToolSettings -> NCGConfig -> ModLocation -> Handle
              -> CgStream RawCmmGroup a
              -> UniqDSMT IO a
nativeCodeGen logger ts config modLoc h cmms
 = let platform = ncgPlatform config
       nCG' :: ( OutputableP Platform statics, Instruction instr)
            => NcgImpl statics instr -> UniqDSMT IO a
       nCG' ncgImpl = nativeCodeGen' logger config modLoc ncgImpl h cmms
   in case platformArch platform of
      ArchX86       -> nCG' (X86.ncgX86     config)
      ArchX86_64    -> nCG' (X86.ncgX86     config)
      ArchPPC       -> nCG' (PPC.ncgPPC     config)
      ArchPPC_64 _  -> nCG' (PPC.ncgPPC     config)
      ArchS390X     -> panic "nativeCodeGen: No NCG for S390X"
      ArchARM {}    -> panic "nativeCodeGen: No NCG for ARM"
      ArchAArch64   -> nCG' (AArch64.ncgAArch64 config)
      ArchAlpha     -> panic "nativeCodeGen: No NCG for Alpha"
      ArchMipseb    -> panic "nativeCodeGen: No NCG for mipseb"
      ArchMipsel    -> panic "nativeCodeGen: No NCG for mipsel"
      ArchRISCV64   -> nCG' (RV64.ncgRV64 config)
      ArchLoongArch64 -> nCG' (LA64.ncgLA64 config)
      ArchUnknown   -> panic "nativeCodeGen: No NCG for unknown arch"
      ArchJavaScript-> panic "nativeCodeGen: No NCG for JavaScript"
      ArchWasm32    -> Wasm32.ncgWasm config logger platform ts modLoc h cmms

-- | Data accumulated during code generation. Mostly about statistics,
-- but also collects debug data for DWARF generation.
data NativeGenAcc statics instr
  = NGS { ngs_imports     :: ![CLabel]
        , ngs_natives     :: ![NatCmmDecl statics instr]
             -- ^ Native code generated, kept only for -ddump-asm-stats, as it
             -- might be a lot of data. So are the allocators' statistics.
        , ngs_colorStats  :: ![Color.RegAllocStats statics instr]
        , ngs_linearStats :: ![Linear.RegAllocStats]
        , ngs_debug       :: ![DebugBlock]
        , ngs_dwarfFiles  :: !DwarfFiles
        , ngs_unwinds     :: ![(Label, [UnwindPoint])]
             -- ^ see Note [Unwinding information in the NCG]
             -- and Note [What is this unwinding business?] in "GHC.Cmm.DebugBlock".
        }

{-
Note [Unwinding information in the NCG]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unwind information is a type of metadata which allows a debugging tool
to reconstruct the values of machine registers at the time a procedure was
entered. For the most part, the production of unwind information is handled by
the Cmm stage, where it is represented by CmmUnwind nodes.

Unfortunately, the Cmm stage doesn't know everything necessary to produce
accurate unwinding information. For instance, the x86-64 calling convention
requires that the stack pointer be aligned to 16 bytes, which in turn means that
GHC must sometimes add padding to $sp prior to performing a foreign call. When
this happens unwind information must be updated accordingly.
For this reason, we make the NCG backends responsible for producing
unwinding tables (with the extractUnwindPoints function in NcgImpl).

We accumulate the produced unwind tables over the procedures of a CmmGroup in
the ngs_unwinds field of NativeGenAcc. This is a list which contains an entry for
each block of the Cmm that is emitted, in the order of the code, containing
a list of unwinding points (e.g. a label and an associated unwinding table).

See also Note [What is this unwinding business?] in "GHC.Cmm.DebugBlock".
-}

nativeCodeGen' :: (OutputableP Platform statics, Instruction instr)
               => Logger
               -> NCGConfig
               -> ModLocation
               -> NcgImpl statics instr
               -> Handle
               -> CgStream RawCmmGroup a
               -> UniqDSMT IO a
nativeCodeGen' logger config modLoc ncgImpl h cmms
 = do
        -- BufHandle is a performance hack.  We could hide it inside
        -- Pretty if it weren't for the fact that we do lots of little
        -- printDocs here (in order to do codegen in constant space).
        bufh <- liftIO $ newBufHandle h
        let ngs0 = NGS [] [] [] [] [] emptyUFM []
        (ngs, a) <- cmmNativeGenStream logger config modLoc ncgImpl bufh cmms ngs0
        _ <- finishNativeGen logger config modLoc bufh ngs
        return a

finishNativeGen :: Instruction instr
                => Logger
                -> NCGConfig
                -> ModLocation
                -> BufHandle
                -> NativeGenAcc statics instr
                -> UniqDSMT IO ()
finishNativeGen logger config modLoc bufh ngs
 = withTimingSilent logger (text "NCG") (`seq` ()) $ do
      -- Write debug data and finish
      if not (ncgDwarfEnabled config)
        then return ()
        else withDUS $ \us -> do
           compPath <- getCurrentDirectory
           let (dwarf_h, us') = dwarfGen compPath config modLoc us (ngs_debug ngs)
               (dwarf_s, _)   = dwarfGen compPath config modLoc us (ngs_debug ngs)
           emitNativeCode logger config bufh dwarf_h dwarf_s
           return ((), us')
      liftIO $ do

        -- dump global NCG stats for graph coloring allocator
        let stats = ngs_colorStats ngs
            platform = ncgPlatform config
        unless (null stats) $ do

          -- build the global register conflict graph
          let graphGlobal
                  = foldl' Color.union Color.initGraph
                  $ [ Color.raGraph stat
                          | stat@Color.RegAllocStatsStart{} <- stats]

          dump_stats (Color.pprStats stats graphGlobal)


          putDumpFileMaybe logger
                  Opt_D_dump_asm_conflicts "Register conflict graph"
                  FormatText
                  $ Color.dotGraph (Color.trivColorable platform) graphGlobal


        -- dump global NCG stats for linear allocator
        let linearStats = ngs_linearStats ngs
        unless (null linearStats) $
          dump_stats (Linear.pprStats (ngs_natives ngs) linearStats)

        -- write out the imports
        let ctx = ncgAsmContext config
        bPutHDoc bufh ctx $ makeImportsDoc config (ngs_imports ngs)
        bFlush bufh

        return ()
  where
    dump_stats = logDumpFile logger (mkDumpStyle alwaysQualify)
                   Opt_D_dump_asm_stats "NCG stats"
                   FormatText

cmmNativeGenStream :: forall statics instr a . (OutputableP Platform statics, Instruction instr)
              => Logger
              -> NCGConfig
              -> ModLocation
              -> NcgImpl statics instr
              -> BufHandle
              -> CgStream RawCmmGroup a
              -> NativeGenAcc statics instr
              -> UniqDSMT IO (NativeGenAcc statics instr, a)

cmmNativeGenStream logger config modLoc ncgImpl h cmm_stream ngs
 = loop (Stream.runStream cmm_stream) ngs
  where
    ncglabel = text "NCG"
    loop :: Stream.StreamS (UniqDSMT IO) RawCmmGroup a
         -> NativeGenAcc statics instr
         -> UniqDSMT IO (NativeGenAcc statics instr, a)
    loop s ngs =
      case s of
        Stream.Done a -> return (ngs, a)
        Stream.Effect m -> m >>= \cmm_stream' -> loop cmm_stream' ngs
        Stream.Yield cmms cmm_stream' -> do
          ngs'' <-
            withTimingSilent logger ncglabel (`seq` ()) $ do
              -- Generate debug information
              let !ndbgs | ncgDwarfEnabled config = cmmDebugGen modLoc cmms
                         | otherwise              = []
                  dbgMap = debugToMap ndbgs

              -- Generate native code
              ngs' <- withDUS $ cmmNativeGens logger config ncgImpl h
                                  dbgMap cmms ngs 0

              -- Link native code information into debug blocks
              -- See Note [What is this unwinding business?] in "GHC.Cmm.DebugBlock".
              let !ldbgs = cmmDebugLink (ngs_unwinds ngs') ndbgs
                  platform = ncgPlatform config
              unless (null ldbgs) $ liftIO $
                putDumpFileMaybe logger Opt_D_dump_debug "Debug Infos" FormatText
                  (vcat $ map (pdoc platform) ldbgs)

              -- Accumulate debug information for emission in finishNativeGen.
              let ngs'' = ngs' { ngs_debug = ngs_debug ngs' ++ ldbgs, ngs_unwinds = [] }
              return ngs''

          loop cmm_stream' ngs''


-- | Do native code generation on all these cmms.
--
cmmNativeGens :: forall statics instr.
                 (OutputableP Platform statics, Instruction instr)
              => Logger
              -> NCGConfig
              -> NcgImpl statics instr
              -> BufHandle
              -> LabelMap DebugBlock
              -> [RawCmmDecl]
              -> NativeGenAcc statics instr
              -> Int
              -> DUniqSupply
              -> IO (NativeGenAcc statics instr, DUniqSupply)

cmmNativeGens logger config ncgImpl h dbgMap = go
  where
    go :: [RawCmmDecl]
       -> NativeGenAcc statics instr -> Int -> DUniqSupply
       -> IO (NativeGenAcc statics instr, DUniqSupply)

    go [] !ngs !_ !us =
        return (ngs, us)

    go (cmm : cmms) !ngs count us = do
        let fileIds = ngs_dwarfFiles ngs
        (us', fileIds', native, colorStats, linearStats, unwinds)
          <- {-# SCC "cmmNativeGen" #-}
             cmmNativeGen logger ncgImpl us fileIds dbgMap
                          cmm count

        -- The flag is tested before the code is printed: without it nothing
        -- here keeps the statistics alive meanwhile
        let !ngsStats
              | ncgDumpAsmStats config
              = ngs{ ngs_natives     = ngs_natives ngs ++ native
                   , ngs_colorStats  = ngs_colorStats ngs ++ colorStats
                   , ngs_linearStats = ngs_linearStats ngs ++ linearStats }
              | otherwise = ngs

        -- Generate .file directives for every new file that has been
        -- used. Note that it is important that we generate these in
        -- ascending order, as Clang's 3.6 assembler complains.
        let newFileIds = sortBy (comparing snd) $
                         nonDetEltsUFM $ fileIds' `minusUFM` fileIds
            -- See Note [Unique Determinism and code generation]
            pprDecl (f,n) = line $ text "\t.file " <> int n <+>
                                   pprFilePathString (unpackFS f)

        -- see Note [pprNatCmmDeclS and pprNatCmmDeclH] in GHC.CmmToAsm.Monad
        emitNativeCode logger config h
          (vcat $
           map pprDecl newFileIds ++
           map (pprNatCmmDeclH ncgImpl) native)
          (vcat $
           map pprDecl newFileIds ++
           map (pprNatCmmDeclS ncgImpl) native)

        let ngs' = ngsStats
                      { ngs_imports     = foldl' (flip (:)) (ngs_imports ngs)
                                            (concatMap symbolPtrsOf native)
                      , ngs_dwarfFiles  = fileIds'
                      , ngs_unwinds     = ngs_unwinds ngs ++ unwinds
                      }
        go cmms ngs' (count + 1) us'


-- see Note [pprNatCmmDeclS and pprNatCmmDeclH] in GHC.CmmToAsm.Monad
emitNativeCode :: Logger -> NCGConfig -> BufHandle -> HDoc -> SDoc -> IO ()
emitNativeCode logger config h hdoc sdoc = do
        let ctx = ncgAsmContext config
        {-# SCC "pprNativeCode" #-} bPutHDoc h ctx hdoc

        -- dump native code
        putDumpFileMaybe logger
                Opt_D_dump_asm "Asm code" FormatASM
                sdoc

-- | Complete native code generation phase for a single top-level chunk of Cmm.
--      Dumping the output of each stage along the way.
--      Global conflict graph and NGC stats
cmmNativeGen
    :: forall statics instr. (Instruction instr, OutputableP Platform statics)
    => Logger
    -> NcgImpl statics instr
        -> DUniqSupply
        -> DwarfFiles
        -> LabelMap DebugBlock
        -> RawCmmDecl                                   -- ^ the cmm to generate code for
        -> Int                                          -- ^ sequence number of this top thing
        -> IO   ( DUniqSupply
                , DwarfFiles
                , [NatCmmDecl statics instr]                -- native code
                , [Color.RegAllocStats statics instr]       -- stats for the coloring register allocator
                , [Linear.RegAllocStats]                    -- stats for the linear register allocators
                , [(Label, [UnwindPoint])]                  -- unwinding information for blocks
                )

cmmNativeGen logger ncgImpl us fileIds dbgMap cmm count
 = do
        -- bound strictly, as the code generator's state holds it and every read
        -- of it would enter the thunk
        let !config  = ncgConfig ncgImpl
        let platform = ncgPlatform config

        let proc_name = case cmm of
                (CmmProc _ entry_label _ _) -> pprAsmLabel platform entry_label
                _                           -> text "DataChunk"

        -- rewrite assignments to global regs
        let fixed_cmm =
                {-# SCC "fixStgRegisters" #-}
                fixStgRegisters platform cmm

        -- cmm to cmm optimisations
        let opt_cmm =
                {-# SCC "cmmToCmm" #-}
                cmmToCmm config fixed_cmm

        putDumpFileMaybe logger
                Opt_D_dump_opt_cmm "Optimised Cmm" FormatCMM
                (pprCmmGroup platform [opt_cmm])

        -- how often blocks and edges run, for the linear allocator and for
        -- layout, where static prediction is on (-fcmm-static-pred, at -O and
        -- -O2)
        let !estimate = case opt_cmm of
              CmmProc _ _ _ graph | ncgCmmStaticPred config
                -> Just (staticPredCfg graph)
              _ -> Nothing

        forM_ estimate $
          putDumpFileMaybe logger
                Opt_D_dump_cfg_weights "CFG Weights" FormatText
                . (proc_name <> char ':' $$) . pprEdgeWeights

        -- generate native code from cmm
        let ((native, fileIds'), usGen) =
                {-# SCC "genMachCode" #-}
                runUniqueDSM us $ genMachCode config
                                        (cmmTopCodeGen ncgImpl)
                                        fileIds dbgMap opt_cmm

        putDumpFileMaybe logger
                Opt_D_dump_asm_native "Native code" FormatASM
                (vcat $ map (pprNatCmmDeclS ncgImpl) native)

        let split = maybe [] (`splitBlocks` native) estimate
            !nodes = mapFromList [ (piece, node) | (node, _, piece) <- split ]
            nodeOf b = mapFindWithDefault b b nodes
            allocFreqs = (. nodeOf) . blockFreq <$> estimate
            weights = maybe (const (1, 1)) (`jumpWeights` split) estimate

        -- tag instructions with register liveness information
        -- strictMap, not map: with map the compiler ran 0.022% more
        -- instructions and allocated 0.055% more compiling T9961 at -O0, on
        -- GHC 10.1.20261111
        let withLiveness =
                {-# SCC "regLiveness" #-}
                strictMap (cmmTopLiveness platform) native

        putDumpFileMaybe logger
                Opt_D_dump_asm_liveness "Liveness annotations added"
                FormatCMM
                (vcat $ map (pprLiveCmmDecl platform) withLiveness)

        -- allocate registers
        (alloced, usAlloc, colorStats, linearStats) <-
         if ( ncgRegsGraph config || ncgRegsIterative config )
          then do
                -- the regs usable for allocation
                let alloc_regs :: UniqFM RegClass (UniqSet RealReg)
                        = foldr (\r -> plusUFM_C unionUniqSets
                                        $ unitUFM (targetClassOfReg platform (RegReal r)) (unitUniqSet r))
                                emptyUFM
                        $ allocatableRegs ncgImpl

                -- do the graph coloring register allocation
                let ((alloced, maybe_more_stack, regAllocStats), usAlloc)
                        = {-# SCC "RegAlloc-color" #-}
                          runUniqueDSM usGen
                          $ Color.regAlloc
                                config
                                alloc_regs
                                (mkUniqSet [0 .. maxSpillSlots ncgImpl])
                                (maxSpillSlots ncgImpl)
                                withLiveness

                let (alloced', usAlloc')
                        = runUniqueDSM usAlloc $
                            case maybe_more_stack of
                            Nothing     -> return alloced
                            Just amount -> mapM (ncgAllocMoreStack ncgImpl amount) alloced

                -- dump out what happened during register allocation
                putDumpFileMaybe logger
                        Opt_D_dump_asm_regalloc "Registers allocated"
                        FormatCMM
                        (vcat $ map (pprNatCmmDeclS ncgImpl) alloced)

                putDumpFileMaybe logger
                        Opt_D_dump_asm_regalloc_stages "Build/spill stages"
                        FormatText
                        (vcat   $ map (\(stage, stats)
                                        -> text "# --------------------------"
                                        $$ text "#  cmm " <> int count <> text " Stage " <> int stage
                                        $$ ppr (fmap (pprInstr platform) stats))
                                $ zip [0..] regAllocStats)

                return  ( alloced', usAlloc'
                        , regAllocStats, [] )

          else do
                -- do linear register allocation
                let ((alloced, regAllocStats), usAlloc)
                        = {-# SCC "RegAlloc-linear" #-}
                          runUniqueDSM usGen
                          $ liftM unzip
                          $ mapM (Linear.regAlloc ncgImpl allocFreqs)
                                 withLiveness

                putDumpFileMaybe logger
                        Opt_D_dump_asm_regalloc "Registers allocated"
                        FormatCMM
                        (vcat $ map (pprNatCmmDeclS ncgImpl) alloced)

                return  ( alloced, usAlloc
                        , [], catMaybes regAllocStats )

        -- a fixup block jumps as often as the edge that it is on is taken: one
        -- between pieces of a block as often as the piece's last jump, or seldom
        -- where the piece retries
        let fixups = mapFromList
              [ (fixup, (0, w))
              | Just est <- [estimate]
              , (from, fixup, to) <- concatMap Linear.ra_fixupList linearStats
              , let !w = case edgeFreq est (nodeOf from) to of
                      Just often -> often
                      Nothing | from == to -> 0
                              | otherwise  -> snd (weights from) ]
            taken b = mapFindWithDefault (weights b) b fixups

        ---- shortcut branches
        let redirected =
                {-# SCC "shortcutBranches" #-}
                shortcutBranches config alloced

        ---- generate jump tables, of the destinations that shortcutting left
        let shorted     =
                {-# SCC "generateJumpTables" #-}
                generateJumpTables ncgImpl redirected

        ---- sequence blocks
        -- sequenced :: [NatCmmDecl statics instr]
        let (sequenced, us_seq) =
                        {-# SCC "sequenceBlocks" #-}
                        runUniqueDSM usAlloc $ mapM (BlockLayout.sequenceTop
                                ncgImpl taken)
                            shorted

        let labels tops = setFromList
              [ blockId b | CmmProc _ _ _ (ListGraph bs) <- tops, b <- bs ]
            dropped = labels shorted `setDifference` labels sequenced :: LabelSet
        massertPpr (setNull dropped) $
          text "Block sequencing dropped blocks:" <> ppr dropped

        -- generate unwinding information from cmm
        --
        -- In general we would need to push unwinding information down the
        -- block-level call-graph to ensure that we fully account for all
        -- relevant register writes within a procedure.
        --
        -- However, the only unwinding information that we care about in GHC is for
        -- Sp. The fact that GHC.Cmm.LayoutStack already ensures that we have unwind
        -- information at the beginning of every block of the Cmm means that there
        -- is no need to perform this sort of push-down for these. BUG: the moves
        -- of a fixup block of the allocator run under the rules of the block
        -- placed before it.
        let !unwinds
              | ncgDwarfEnabled config
              = {-# SCC "unwindingInfo" #-} seqList points points
              | otherwise = []
            -- evaluated, or it would keep the code alive
            points = [ seqList uws (lbl, uws)
                     | CmmProc _ _ _ (ListGraph blocks) <- sequenced
                     , (lbl, uws) <- ofCmm blocks ]
            -- cmmDebugLink looks up the blocks of the Cmm alone. The points of
            -- the others, such as a fixup block of the allocator that ends in
            -- a copy of a small block, go to the block before them in the code.
            ofCmm [] = []
            ofCmm (BasicBlock lbl instrs : rest)
              = (lbl, concatMap (extractUnwindPoints ncgImpl)
                                (instrs : [ is | BasicBlock _ is <- new ]))
                : ofCmm others
              where
                (new, others) = break ((`mapMember` dbgMap) . blockId) rest

        return  ( us_seq
                , fileIds'
                , sequenced
                , colorStats
                , linearStats
                , unwinds
                )


-- | Build a doc for all the imports.
--
makeImportsDoc :: NCGConfig -> [CLabel] -> HDoc
makeImportsDoc config imports
 = symbol_pointers
            $$
            -- On recent versions of Darwin, the linker supports
            -- dead-stripping of code and data on a per-symbol basis.
            -- There's a hack to make this work in PprMach.pprNatCmmDecl.
            (if platformHasSubsectionsViaSymbols platform
             then line $ text ".subsections_via_symbols"
             else Outputable.empty)
            $$
                -- On recent GNU ELF systems one can mark an object file
                -- as not requiring an executable stack. If all objects
                -- linked into a program have this note then the program
                -- will not use an executable stack, which is good for
                -- security. GHC generated code does not need an executable
                -- stack so add the note in:
            (if platformHasGnuNonexecStack platform
             then line $ text ".section .note.GNU-stack,\"\"," <> sectionType platform "progbits"
             else Outputable.empty)
            $$
                -- And just because every other compiler does, let's stick in
                -- an identifier directive: .ident "GHC x.y.z"
            (if platformHasIdentDirective platform
             then let compilerIdent = text "GHC" <+> text cProjectVersion
                   in line $ text ".ident" <+> doubleQuotes compilerIdent
             else Outputable.empty)

 where
        platform = ncgPlatform config

        -- The symbol pointers that PowerPC code loads; symbolPtrsOf gives none
        -- on the other targets.
        symbol_pointers = vcat $ pprGotDeclaration config :
          map (pprImportedSymbol platform)
              (nubOrdOn label_text $ nubOrd imports)

        -- (Hack) sometimes two Labels pretty-print the same, but have
        -- different uniques; so we compare their text versions, too...
        label_text = showSDocOneLine (ncgAsmContext config)
                       . pprAsmLabel platform

-- -----------------------------------------------------------------------------
-- Generate jump tables

-- Analyzes all native code and generates data sections for all jump
-- table instructions.
generateJumpTables
        :: NcgImpl statics instr
        -> [NatCmmDecl statics instr] -> [NatCmmDecl statics instr]
generateJumpTables ncgImpl xs = concatMap f xs
    where f p@(CmmProc _ _ _ (ListGraph xs)) = p : concatMap g xs
          f p = [p]
          g (BasicBlock _ xs) = mapMaybe (generateJumpTableForInstr ncgImpl) xs

-- -----------------------------------------------------------------------------
-- Shortcut branches

-- | Redirect each jump to a block that only jumps on to the block that jump
-- leads to, and drop the block: Note [What is shortcutting] in
-- "GHC.Cmm.ContFlowOpt".
--
-- A block that only jumps out of the procedure stays. With -fPIC or -fPIE
-- a jump table could not name its destination instead: the entries are relative
-- to a block's label (Note [Jump tables] in "GHC.CmmToAsm.X86.CodeGen"), and
-- the assembler rejects the difference of labels in two sections or modules
-- (#28138, #21972). Few jumps and entries lead to such a block.
shortcutBranches
        :: Instruction instr
        => NCGConfig
        -> [NatCmmDecl statics instr]
        -> [NatCmmDecl statics instr]

shortcutBranches config tops
  | ncgEnableShortcutting config
  , not (mapNull cuts)
  = map redirect tops
  | otherwise
  = tops
  where
    -- The destination of each block that only jumps to a block, but for the meta
    -- instructions that -g adds. Not of a procedure's first block or one with
    -- an info table, which are entered from elsewhere, too.
    jumps :: LabelMap BlockId
    jumps = mapFromList
      [ (id, dest) | CmmProc info _ _ (ListGraph (_ : blocks)) <- tops
                   , BasicBlock id insns <- blocks
                   , [insn] <- [dropWhile isMetaInstr insns]
                   , [dest] <- [jumpDestsOfInstr insn]
                   , not (mapMember id info) ]

    -- Where these jumps end. A block whose jumps run into a cycle stays.
    cuts :: LabelMap BlockId
    cuts = mapMapMaybe (follow (mapSize jumps)) jumps
    follow :: Int -> BlockId -> Maybe BlockId
    follow n dest = case mapLookup dest jumps of
      Nothing           -> Just dest
      Just next | n > 0 -> follow (n - 1) next
      _                 -> Nothing

    redirect (CmmProc info lbl live (ListGraph blocks))
      = CmmProc info lbl live $ ListGraph
          [ BasicBlock id $! map (`patchJumpInstr` end) insns
          | BasicBlock id insns <- blocks, not (mapMember id cuts) ]
    redirect top = top
    end dest = mapFindWithDefault dest dest cuts

-- -----------------------------------------------------------------------------
-- Instruction selection

-- Native code instruction selection for a chunk of stix code.  For
-- this part of the computation, we switch from the UniqSM monad to
-- the NatM monad.  The latter carries not only a Unique, but also an
-- Int denoting the current C stack pointer offset in the generated
-- code; this is needed for creating correct spill offsets on
-- architectures which don't offer, or for which it would be
-- prohibitively expensive to employ, a frame pointer register.  Viz,
-- x86.

-- The offset is measured in bytes, and indicates the difference
-- between the current (simulated) C stack-ptr and the value it was at
-- the beginning of the block.  For stacks which grow down, this value
-- should be either zero or negative.

-- Along with the stack pointer offset, we also carry along a LabelMap of
-- DebugBlocks, which we read to generate .location directives.
--
-- Switching between the two monads whilst carrying along the same
-- Unique supply breaks abstraction.  Is that bad?

genMachCode
        :: NCGConfig
        -> (RawCmmDecl -> NatM [NatCmmDecl statics instr])
        -> DwarfFiles
        -> LabelMap DebugBlock
        -> RawCmmDecl
        -> UniqDSM
                ( [NatCmmDecl statics instr]
                , DwarfFiles
                )

genMachCode config cmmTopCodeGen fileIds dbgMap cmm_top
  = UDSM $ \initial_us -> do
      { let initial_st           = mkNatM_State initial_us 0 config
                                                fileIds dbgMap
            (new_tops, final_st) = initNat initial_st (cmmTopCodeGen cmm_top)
            final_delta          = natm_delta final_st
      ; if   final_delta == 0
        then DUniqResult
              (new_tops, natm_fileid final_st) (natm_us final_st)
        else DUniqResult (pprPanic "genMachCode: nonzero final delta" (int final_delta)) undefined
      }
