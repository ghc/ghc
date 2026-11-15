{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Native code generator for LoongArch64 architectures
module GHC.CmmToAsm.LA64 ( ncgLA64 ) where

import GHC.Prelude

import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.Reg.Target (targetAllocatableRegs)
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Utils

import qualified GHC.CmmToAsm.LA64.CodeGen  as LA64
import qualified GHC.CmmToAsm.LA64.Instr    as LA64
import qualified GHC.CmmToAsm.LA64.Ppr      as LA64

ncgLA64 :: NCGConfig -> NcgImpl RawCmmStatics LA64.Instr
ncgLA64 config =
  NcgImpl
    { ncgConfig                 = config,
      cmmTopCodeGen             = LA64.cmmTopCodeGen,
      generateJumpTableForInstr = LA64.generateJumpTableForInstr config,
      pprNatCmmDeclS            = LA64.pprNatCmmDecl config,
      pprNatCmmDeclH            = LA64.pprNatCmmDecl config,
      maxSpillSlots             = LA64.maxSpillSlots config,
      allocatableRegs           = targetAllocatableRegs platform,
      ncgAllocMoreStack         = allocMoreStack LA64.moveSp LA64.spillSlotSize,
      ncgMakeFarBranches        = LA64.makeFarBranches,
      extractUnwindPoints       = const []
    }
  where
    platform = ncgPlatform config

-- | `Instruction` instance for LA64
instance Instruction LA64.Instr where
  regUsageOfInstr       = LA64.regUsageOfInstr
  patchRegsOfInstr      = LA64.patchRegsOfInstr
  jumpDestsOfInstr      = LA64.jumpDestsOfInstr
  patchJumpInstr        = LA64.patchJumpInstr
  mkSpillInstr          = LA64.mkSpillInstr
  mkLoadInstr           = LA64.mkLoadInstr
  takeDeltaInstr        = LA64.takeDeltaInstr
  isMetaInstr           = LA64.isMetaInstr
  mkRegRegMoveInstr _ _ = LA64.mkRegRegMoveInstr
  takeRegRegMoveInstr   = LA64.takeRegRegMoveInstr
  mkJumpInstr           = LA64.mkJumpInstr
  pprInstr              = LA64.pprInstr
