{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Native code generator for RiscV64 architectures
module GHC.CmmToAsm.RV64 (ncgRV64) where

import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.RV64.CodeGen qualified as RV64
import GHC.CmmToAsm.RV64.Instr qualified as RV64
import GHC.CmmToAsm.RV64.Ppr qualified as RV64
import GHC.CmmToAsm.Reg.Target (targetAllocatableRegs)
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Utils
import GHC.Prelude

ncgRV64 :: NCGConfig -> NcgImpl RawCmmStatics RV64.Instr
ncgRV64 config =
  NcgImpl
    { ncgConfig = config,
      cmmTopCodeGen = RV64.cmmTopCodeGen,
      generateJumpTableForInstr = RV64.generateJumpTableForInstr config,
      pprNatCmmDeclS = RV64.pprNatCmmDecl config,
      pprNatCmmDeclH = RV64.pprNatCmmDecl config,
      maxSpillSlots = RV64.maxSpillSlots config,
      allocatableRegs = targetAllocatableRegs platform,
      ncgAllocMoreStack = allocMoreStack RV64.moveSp RV64.spillSlotSize,
      ncgMakeFarBranches = RV64.makeFarBranches,
      extractUnwindPoints = const []
    }
  where
    platform = ncgPlatform config

-- | `Instruction` instance for RV64
instance Instruction RV64.Instr where
  regUsageOfInstr = RV64.regUsageOfInstr
  patchRegsOfInstr = RV64.patchRegsOfInstr
  jumpDestsOfInstr = RV64.jumpDestsOfInstr
  patchJumpInstr = RV64.patchJumpInstr
  mkSpillInstr = RV64.mkSpillInstr
  mkLoadInstr = RV64.mkLoadInstr
  takeDeltaInstr = RV64.takeDeltaInstr
  isMetaInstr = RV64.isMetaInstr
  mkRegRegMoveInstr _ _ = RV64.mkRegRegMoveInstr
  takeRegRegMoveInstr = RV64.takeRegRegMoveInstr
  mkJumpInstr = RV64.mkJumpInstr
  pprInstr = RV64.pprInstr
