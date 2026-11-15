{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Native code generator for PPC architectures
module GHC.CmmToAsm.PPC
   ( ncgPPC
   )
where

import GHC.Prelude

import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Reg.Target (targetAllocatableRegs)
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Utils

import qualified GHC.CmmToAsm.PPC.Instr   as PPC
import qualified GHC.CmmToAsm.PPC.Ppr     as PPC
import qualified GHC.CmmToAsm.PPC.CodeGen as PPC

ncgPPC :: NCGConfig -> NcgImpl RawCmmStatics PPC.Instr
ncgPPC config = NcgImpl
   { ncgConfig                 = config
   , cmmTopCodeGen             = PPC.cmmTopCodeGen
   , generateJumpTableForInstr = PPC.generateJumpTableForInstr config
   , pprNatCmmDeclH            = PPC.pprNatCmmDecl config
   , pprNatCmmDeclS            = PPC.pprNatCmmDecl config
   , maxSpillSlots             = PPC.maxSpillSlots config
   , allocatableRegs           = targetAllocatableRegs platform
   , ncgAllocMoreStack         = allocMoreStack (PPC.moveSp platform) PPC.spillSlotSize
   , ncgMakeFarBranches        = PPC.makeFarBranches
   , extractUnwindPoints       = const []
   }
    where
      platform = ncgPlatform config

-- | Instruction instance for powerpc
instance Instruction PPC.Instr where
   regUsageOfInstr     = PPC.regUsageOfInstr
   patchRegsOfInstr    = PPC.patchRegsOfInstr
   jumpDestsOfInstr    = PPC.jumpDestsOfInstr
   patchJumpInstr      = PPC.patchJumpInstr
   mkSpillInstr        = PPC.mkSpillInstr
   mkLoadInstr         = PPC.mkLoadInstr
   takeDeltaInstr      = PPC.takeDeltaInstr
   isMetaInstr         = PPC.isMetaInstr
   mkRegRegMoveInstr _ = PPC.mkRegRegMoveInstr
   takeRegRegMoveInstr = PPC.takeRegRegMoveInstr
   mkJumpInstr         = PPC.mkJumpInstr
   pprInstr            = PPC.pprInstr
   symbolPtrsOf        = PPC.symbolPtrsOf
