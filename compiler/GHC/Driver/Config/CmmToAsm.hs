module GHC.Driver.Config.CmmToAsm
  ( initNCGConfig
  )
where

import GHC.Prelude

import GHC.Driver.DynFlags

import GHC.Platform
import GHC.Unit.Types (Module)
import GHC.CmmToAsm.Config
import GHC.Utils.Outputable

-- | Initialize the native code generator configuration from the DynFlags
initNCGConfig :: DynFlags -> Module -> NCGConfig
initNCGConfig dflags this_mod = NCGConfig
   { ncgPlatform              = targetPlatform dflags
   , ncgThisModule            = this_mod
   , ncgAsmContext            = initSDocContext dflags PprCode
   , ncgProcAlignment         = cmmProcAlignment dflags
   , ncgExternalDynamicRefs   = gopt Opt_ExternalDynamicRefs dflags
   , ncgPIC                   = positionIndependent dflags
   , ncgInlineThresholdMemcpy = fromIntegral $ maxInlineMemcpyInsns dflags
   , ncgInlineThresholdMemset = fromIntegral $ maxInlineMemsetInsns dflags
   , ncgSplitSections         = gopt Opt_SplitSections dflags
   , ncgRegsIterative         = gopt Opt_RegsIterative dflags
   , ncgRegsGraph             = gopt Opt_RegsGraph dflags
   , ncgAsmLinting            = gopt Opt_DoAsmLinting dflags

     -- The cmmSink pass does constant-folding, so we don't need to do it again
     -- in the native code generator.
   , ncgDoConstantFolding     = not (gopt Opt_CmmSink dflags)

   , ncgInfoTableMap          = gopt Opt_InfoTableMap dflags
   , ncgDumpRegAllocStages    = dopt Opt_D_dump_asm_regalloc_stages dflags
   , ncgDumpAsmStats          = dopt Opt_D_dump_asm_stats dflags
   , ncgDumpAsmConflicts      = dopt Opt_D_dump_asm_conflicts dflags
   , ncgCpuFeatures           = targetCpuFeatures dflags
   , ncgLa664Enabled          = isLa664Enabled dflags

   , ncgDwarfEnabled        = osElfTarget (platformOS (targetPlatform dflags)) && debugLevel dflags > 0 && platformArch (targetPlatform dflags) /= ArchAArch64
   , ncgDwarfUnwindings     = osElfTarget (platformOS (targetPlatform dflags)) && debugLevel dflags > 0
   , ncgDwarfStripBlockInfo = osElfTarget (platformOS (targetPlatform dflags)) && debugLevel dflags < 2 -- We strip out block information when running with -g0 or -g1.
   , ncgDwarfSourceNotes    = osElfTarget (platformOS (targetPlatform dflags)) && debugLevel dflags > 2 -- We produce GHC-specific source-note DIEs only with -g3
   , ncgExposeInternalSymbols = gopt Opt_ExposeInternalSymbols dflags
   , ncgCmmStaticPred       = gopt Opt_CmmStaticPred dflags
   , ncgEnableShortcutting  = gopt Opt_AsmShortcutting dflags
                              && platformArch (targetPlatform dflags) `elem` [ArchX86, ArchX86_64]
                              -- Not tried on the others, on some of which
                              -- isMetaInstr holds of instructions that emit code
                              && not (osMachOTarget $ platformOS $ targetPlatform dflags)
                              -- Nor tried on Darwin since #21972, which
                              -- shortcutBranches no longer causes
   , ncgCopySmallBlocks     = gopt Opt_AsmCopySmallBlocks dflags && gopt Opt_CfgBlocklayout dflags
                              && gopt Opt_CmmStaticPred dflags
                              -- It finds the jumps that are worth a copy
                              && platformArch (targetPlatform dflags) == ArchX86_64
                              -- The copies are measured there alone
   , ncgEnableInterModuleFarJumps = gopt Opt_InterModuleFarJumps dflags
   }
