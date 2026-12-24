-- | What the register allocators and the instruction selectors ask about
-- a target's registers.
module GHC.CmmToAsm.Reg.Target (
        targetClassOfRealReg,
        firstFloatReg,
        targetAllocatableRegs,
        targetClassOfReg,
        targetFormatOfReg,
        getLocalRegReg,
        getRegisterReg,
        jumpRegs,
)

where

import GHC.Prelude

import GHC.Platform.Reg
import GHC.Platform.Reg.Class
import GHC.Platform.Reg.Class.Unified
import GHC.Platform.Regs (freeReg, globalRegMaybe)
import GHC.Cmm
import GHC.CmmToAsm.Format

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Platform

import qualified GHC.CmmToAsm.X86.Regs       as X86

targetClassOfRealReg :: Platform -> RealReg -> RegClass
targetClassOfRealReg platform = targetClassOfReg platform . RegReal

-- | The number of a target's first floating-point register, after the integer
-- ones on every target.
firstFloatReg :: Platform -> RegNo
firstFloatReg platform
    = case platformArch platform of
      ArchX86       -> X86.firstxmm
      ArchX86_64    -> X86.firstxmm
      _             -> 32

-- | The registers that the allocators may give to virtual ones: the target's
-- without those that have a fixed use.
targetAllocatableRegs :: Platform -> [RealReg]
targetAllocatableRegs platform
    = map RealRegSingle $ filter (freeReg platform) $
      case platformArch platform of
      ArchX86       -> X86.allMachRegNos platform
      ArchX86_64    -> X86.allMachRegNos platform
      _             -> [0 .. 63]

targetClassOfReg :: Platform -> Reg -> RegClass
targetClassOfReg platform reg
  | isFloatReg (firstFloatReg platform) reg = RcFloatOrVector
  | otherwise                               = RcInteger

-- | A word or a double, by the class of the register.
--      SIMD NCG TODO: the format is used for register spilling/unspilling.
--      This simple logic is OK for a target whose NCG does not currently
--      support SIMD registers.
targetFormatOfReg :: Platform -> Reg -> Format
targetFormatOfReg platform reg
 = case targetClassOfReg platform reg of
   RcInteger       -> intFormat (wordWidth platform)
   RcFloatOrVector -> FF64

getLocalRegReg :: LocalReg -> Reg
getLocalRegReg (LocalReg u ty) = RegVirtual $ mkVirtualReg u (cmmTypeFormat ty)

-- | The register that a Cmm register is in.
getRegisterReg :: Platform -> CmmReg -> Reg
getRegisterReg _ (CmmLocal local) = getLocalRegReg local
getRegisterReg platform (CmmGlobal use@(GlobalRegUse global ty))
  = assert (formatInBytes (cmmTypeFormat ty) >= 4) $
    case globalRegMaybe platform global of
      Just reg -> RegReal reg
      -- fixStgRegisters leaves none of the globals that are kept in memory
      Nothing  -> pprPanic "getRegisterReg-memory" (ppr use)

-- | The registers that a jump passes to its target.
jumpRegs :: Platform -> [GlobalRegUse] -> [RegWithFormat]
jumpRegs platform uses
  = [ RegWithFormat (RegReal reg) (cmmTypeFormat ty)
    | GlobalRegUse global ty <- uses
    , Just reg <- [globalRegMaybe platform global] ]
