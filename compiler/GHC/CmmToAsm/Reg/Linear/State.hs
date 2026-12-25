-- | State monad for the linear register allocator.

--      Here we keep all the state that the register allocator keeps track
--      of as it walks the instructions in a basic block.

module GHC.CmmToAsm.Reg.Linear.State (
        RA_State(..),
        RegM,
        runR,

        spillR,
        loadR,

        getFreeRegsR,
        setFreeRegsR,

        getAssigR,
        setAssigR,
        modifyAssigR,

        getBlockAssigR,
        recordBlockAssigR,

        getContextR,

        setDeltaR,

        getUniqueR,
        getConfig,
        getPlatform,

        recordSpill,
        recordFixupBlock
)
where

import GHC.Prelude

import GHC.CmmToAsm.Reg.Linear.StackMap
import GHC.CmmToAsm.Reg.Linear.Base
import GHC.CmmToAsm.Format
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Config
import GHC.Cmm.BlockId

import GHC.Platform
import GHC.Platform.Reg
import GHC.Types.Unique
import GHC.Types.Unique.DSM

import GHC.Utils.Monad.StrictState

-- | The register allocator monad type.
type RegM = State RA_State

-- | Get native code generator configuration
getConfig :: RegM NCGConfig
getConfig = rc_config <$> getContextR

-- | Get target platform from native code generator configuration
getPlatform :: RegM Platform
getPlatform = ncgPlatform <$> getConfig

-- | Run a computation in the RegM register allocator monad.
runR :: RA_Context -> DUniqSupply -> RegM a -> (a, RA_State)
runR ctx us thing = runState thing
        RA_State
                { ra_blockassig = emptyBlockAssignment
                , ra_freeregs   = rc_initFree ctx
                , ra_assig      = emptyAssignment
                , ra_delta      = 0{-???-}
                , ra_stack      = emptyStackMap
                , ra_us         = us
                , ra_stats      = RegAllocStats [] []
                , ra_context    = ctx }


-- | Store a register to the stack slot of the vreg.
spillR :: Instruction instr
       => SpillReason -> Unique -> RealReg -> Format -> RegM [instr]
-- INLINE, as loadR is: with both out of line, taking the Instruction
-- dictionary, compiling T3294 at -O0 took 0.94% more allocation, on
-- GHC 10.1.20261219.
{-# INLINE spillR #-}
spillR = viaSlotR mkSpillInstr

-- | Load a register from the stack slot of the vreg.
loadR :: Instruction instr
      => SpillReason -> Unique -> RealReg -> Format -> RegM [instr]
{-# INLINE loadR #-}
loadR = viaSlotR mkLoadInstr

viaSlotR :: (NCGConfig -> RegWithFormat -> Int -> StackSlot -> [instr])
         -> SpillReason -> Unique -> RealReg -> Format -> RegM [instr]
{-# INLINE viaSlotR #-}
viaSlotR mkInstr reason vreg reg fmt = do
  recordSpill reason vreg
  state $ \s ->
    let !config = rc_config (ra_context s)
        !(stack1, !slot) = getStackSlotFor (ra_stack s) fmt vreg
    in ( mkInstr config (RegWithFormat (RegReal reg) fmt) (ra_delta s) slot
       , s{ra_stack=stack1} )

-- The getters match on the state, as gets would return a thunk that keeps the
-- whole state alive in a GHC compiled at -O0.
getFreeRegsR :: RegM RealRegs
getFreeRegsR = state $ \s@RA_State{ra_freeregs = freeregs} -> (freeregs, s)

setFreeRegsR :: RealRegs -> RegM ()
setFreeRegsR regs = modify $ \s -> s{ra_freeregs = regs}

getAssigR :: RegM Assignment
getAssigR = state $ \s@RA_State{ra_assig = assig} -> (assig, s)

setAssigR :: Assignment -> RegM ()
setAssigR assig = modify $ \s -> s{ra_assig = assig}

modifyAssigR :: (Assignment -> Assignment) -> RegM ()
modifyAssigR f = modify $ \s -> s{ra_assig = f (ra_assig s)}

getBlockAssigR :: RegM BlockAssignment
getBlockAssigR = state $ \s@RA_State{ra_blockassig = assig} -> (assig, s)

-- | Record what a block starts with: this assignment and the current delta.
recordBlockAssigR :: BlockId -> Assignment -> RegM ()
recordBlockAssigR dest assig
  = modify $ \s@RA_State{ra_delta = delta, ra_blockassig = recorded} ->
      s{ra_blockassig = updateBlockAssignment dest delta assig recorded}

getContextR :: RegM RA_Context
getContextR = state $ \s@RA_State{ra_context = ctx} -> (ctx, s)

setDeltaR :: Int -> RegM ()
setDeltaR n = modify $ \s -> s{ra_delta = n}

getUniqueR :: RegM Unique
getUniqueR = state $ \s ->
  case takeUniqueFromDSupply (ra_us s) of
    (uniq, us) -> (uniq, s{ra_us = us})


-- | Record why an instruction was inserted for a vreg, for -ddump-asm-stats.
recordSpill :: SpillReason -> Unique -> RegM ()
recordSpill reason vreg = modify $ \s@RA_State{ra_stats = stats} ->
  if ncgDumpAsmStats (rc_config (ra_context s))
    then s{ra_stats = stats{ ra_spillInstrs
                               = (vreg, reason) : ra_spillInstrs stats }}
    else s

-- | Record a created fixup block
recordFixupBlock :: BlockId -> BlockId -> BlockId -> RegM ()
recordFixupBlock from between to = modify $ \s@RA_State{ra_stats = stats} ->
  s{ra_stats = stats{ra_fixupList = (from,between,to) : ra_fixupList stats}}
