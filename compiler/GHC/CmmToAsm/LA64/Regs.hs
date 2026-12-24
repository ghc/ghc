module GHC.CmmToAsm.LA64.Regs where

import GHC.Prelude
import GHC.Cmm
import GHC.Cmm.CLabel           ( CLabel )
import GHC.Data.FastString
import GHC.Platform
import GHC.Platform.Reg
import GHC.Platform.Regs
import GHC.Utils.Panic
import GHC.Types.Literal.Floating

-- All machine register numbers.
allMachRegNos :: [RegNo]
allMachRegNos = [0..31] ++ [32..63]

zeroReg, raReg, tpMachReg, fpMachReg, spMachReg, tmpReg :: Reg
zeroReg = regSingle 0
raReg = regSingle 1
tpMachReg = regSingle 2
-- Not to be confused with the `CmmReg` `spReg`
spMachReg = regSingle 3
fpMachReg = regSingle 22
-- Use t8(r20) for LA64 IP register.
tmpReg = regSingle 20

-- Registers available to the register allocator.
allocatableRegs :: Platform -> [RealReg]
allocatableRegs platform =
  let isFree = freeReg platform
   in map RealRegSingle $ filter isFree allMachRegNos

-- Integer argument registers according to the calling convention
allGpArgRegs :: [Reg]
allGpArgRegs = map regSingle [4..11]

-- | Floating point argument registers according to the calling convention
allFpArgRegs :: [Reg]
allFpArgRegs = map regSingle [32..39]

-- Addressing modes
data AddrMode
  = AddrRegReg Reg Reg
  | AddrRegImm Reg Imm
  | AddrReg Reg
  deriving (Eq, Show)

-- Immediates
data Imm
  = ImmInt      Int
  | ImmInteger  Integer     -- Sigh.
  | ImmCLbl     CLabel      -- AbstractC Label (with baggage)
  | ImmLit      FastString
  | ImmIndex    CLabel Int
  | ImmFloat    !Float
  | ImmDouble   !Double
  | ImmConstantSum Imm Imm
  | ImmConstantDiff Imm Imm
  deriving (Eq, Show)

-- Map CmmLit to Imm
litToImm :: CmmLit -> Imm
litToImm (CmmInt i w) = ImmInteger (narrowS w i)
-- narrow to the width: a CmmInt might be out of
-- range, but we assume that ImmInteger only contains
-- in-range values.  A signed value should be fine here.
litToImm (CmmFloat f LitFloat)  = ImmFloat $ litFloatingToHostFloat f
litToImm (CmmFloat f LitDouble) = ImmDouble $ litFloatingToHostDouble f
litToImm (CmmLabel l)     = ImmCLbl l
litToImm (CmmLabelOff l off) = ImmIndex l off
litToImm (CmmLabelDiffOff l1 l2 off _) =
  ImmConstantSum
    (ImmConstantDiff (ImmCLbl l1) (ImmCLbl l2))
    (ImmInt off)
litToImm l = panic $ "LA64.Regs.litToImm: no match for " ++ show l
