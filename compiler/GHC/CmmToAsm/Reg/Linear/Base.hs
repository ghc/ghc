-- | Put common type definitions here to break recursive module dependencies.

module GHC.CmmToAsm.Reg.Linear.Base (
        BlockAssignment(firstUsed),
        lookupBlockAssignment,
        emptyBlockAssignment,
        updateBlockAssignment,

        Assignment(..),
        emptyAssignment,
        RealRegUsage(..),
        RealRegs, mkRealRegs, elemRealRegs, realRegsOf, heldRegs,

        -- for stats
        SpillReason(..),
        RegAllocStats(..),

        -- the allocator monad
        RA_State(..),
        RA_Context(..),
)

where

import GHC.Prelude

import Data.Word (Word64)

import GHC.CmmToAsm.Reg.Linear.StackMap
import GHC.CmmToAsm.Reg.Liveness
import GHC.CmmToAsm.Config
import GHC.Platform.Reg

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Types.Unique
import GHC.Types.Unique.FM
import GHC.Types.Unique.Set
import GHC.Types.Unique.DSM
import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Label
import GHC.CmmToAsm.Format

-- | Used to store the register assignment on entry to a basic block, with the
--      stack delta there, which can differ from 0 for a block split off in
--      a C call's set-up.
--      We use this to handle join points, where multiple branch instructions
--      target a particular label. We have to insert fixup code to make
--      the register assignments from the different sources match up.
--
data BlockAssignment
        = BlockAssignment { blockMap :: !(BlockMap (Int, Assignment))
                          , firstUsed :: !(RegMap RealRegUsage) }

-- | Find the stack delta and the assignment for a specific BlockId.
lookupBlockAssignment :: BlockId -> BlockAssignment -> Maybe (Int, Assignment)
lookupBlockAssignment bid ba = mapLookup bid (blockMap ba)

-- | An initial empty 'BlockAssignment'
emptyBlockAssignment :: BlockAssignment
emptyBlockAssignment = BlockAssignment mapEmpty emptyRegMap

-- | Add the stack delta and the assignment of a specific block.
updateBlockAssignment :: BlockId -> Int -> Assignment -> BlockAssignment
                      -> BlockAssignment
updateBlockAssignment dest delta assig (BlockAssignment blocks first)
  = BlockAssignment (mapInsert dest (delta, assig) blocks)
                    -- a vreg keeps the register it was first recorded in:
                    -- Note [The first jump into a block fixes its entry
                    -- assignment] in GHC.CmmToAsm.Reg.Linear.JoinToTargets
                    (inReg assig `plusUFM` first)

-- | Where the live vregs are, each with the format to store or reload it at.
-- One can be both in a register and in its stack slot ('StackMap'), as after
-- a reload: it can then leave the register without a store. A write leaves it
-- in the register alone.
data Assignment
        = Assignment
        { inReg  :: !(RegMap RealRegUsage)
        , inSlot :: !(RegMap Format) }

emptyAssignment :: Assignment
emptyAssignment = Assignment emptyRegMap emptyRegMap

-- | A 'RealReg', together with the specific 'Format' it is used at.
data RealRegUsage
  = RealRegUsage
    { realReg :: !RealReg
    , realRegFormat :: !Format
    } deriving Show

instance Outputable RealRegUsage where
  ppr (RealRegUsage r fmt) = ppr r <> dcolon <+> ppr fmt

-- | A set of real registers, bit n for register n: every target numbers those
-- it allocates below 64. A target with more needs a wider type here and as
-- the key of GHC.CmmToAsm.Reg.Linear's regClobbers.
type RealRegs = Word64

mkRealRegs :: [RealReg] -> RealRegs
{-# INLINE mkRealRegs #-}  -- fuses with the lists it is given
mkRealRegs = foldl' add 0
  where add rs (RealRegSingle n) = assertPpr (n < 64) (ppr n) $ setBit rs n

elemRealRegs :: RealReg -> RealRegs -> Bool
elemRealRegs (RealRegSingle n) rs = testBit rs n

-- | The real registers among the given ones. (The union is the same in any
-- order, here and in 'heldRegs':
-- Note [Unique Determinism and code generation].)
realRegsOf :: Regs -> RealRegs
realRegsOf = nonDetStrictFoldUniqSet add 0
  where add (RegReal rr) rs = rs .|. mkRealRegs [rr]
        add _            rs = rs

-- | The registers that hold the given vregs.
heldRegs :: RegMap RealRegUsage -> RealRegs
heldRegs = nonDetStrictFoldUFM add 0
  where add held rs = rs .|. mkRealRegs [realReg held]

-- | Why the allocator inserted an instruction, for -ddump-asm-stats.
data SpillReason
        -- | vreg was spilled to a slot so we could use its
        --      current hreg for another vreg
        = SpillAlloc

        -- | vreg was spilled because its hreg was clobbered
        | SpillClobber

        -- | vreg was loaded from a spill slot
        | SpillLoad

        -- | reg-reg move inserted during join to targets
        | SpillJoinRR

        -- | reg-mem move inserted during join to targets
        | SpillJoinRM
        deriving (Eq, Enum)


-- | The spills, for the statistics, and the fixup blocks, for block layout.
data RegAllocStats
        = RegAllocStats
        { ra_spillInstrs   :: [(Unique, SpillReason)]
        -- ^ each with its vreg, recorded only for -ddump-asm-stats
        , ra_fixupList     :: [(BlockId,BlockId,BlockId)]
        -- ^ (from,fixup,to) : We inserted fixup code between from and to
        }


-- | The register allocator state
data RA_State
        = RA_State

        {
        -- | the current mapping from basic blocks to
        --      the register assignments at the beginning of that block.
          ra_blockassig :: !BlockAssignment

        -- | the allocatable registers that hold neither a vreg of ra_assig nor
        --   a live real register's value
        , ra_freeregs   :: !RealRegs

        -- | where the live temps are
        , ra_assig      :: {-# UNPACK #-} !Assignment

        -- | current stack delta
        , ra_delta      :: !Int

        -- | free stack slots for spilling
        , ra_stack      :: !StackMap

        -- | unique supply for generating names for join point fixup blocks.
        , ra_us         :: !DUniqSupply

        -- | the spills and the fixup blocks inserted so far
        , ra_stats      :: !RegAllocStats

        -- | see 'RA_Context'
        , ra_context    :: !RA_Context

        }

-- | What the allocator uses, but does not update, while it allocates the
--   instructions of a block: one field of 'RA_State', whose every field costs
--   allocation at each update of the state.
data RA_Context
        = RA_Context
        {
        -- | the recorded assignments of the jump targets of the block being
        --   allocated, as they are when the block starts
          rc_jumpLocs   :: [Assignment]

        -- | the registers those assignments hold vregs in
        , rc_jumpRegs   :: RealRegs

        -- | 'GHC.CmmToAsm.Reg.Linear.moveDests' of the block being allocated
        , rc_here       :: UniqFM VirtualReg Reg

        -- | 'GHC.CmmToAsm.Reg.Linear.moveDests' of every block of the procedure
        --   being allocated: up to four destinations of a vreg
        , rc_later      :: UniqFM VirtualReg [Reg]

        -- | what counts as read before the rest of the block being allocated
        --   and what is read after it ('GHC.CmmToAsm.Reg.Linear.readsAhead')
        , rc_ahead      :: ([[Unique]], [[Unique]])

        -- | what liveness found of the procedure being allocated
        , rc_info       :: !LiveInfo

        -- | 'GHC.CmmToAsm.Reg.Linear.regClobbers' of the procedure being
        --   allocated
        , rc_clobbers   :: [(RealRegs, Regs)]

        -- | 'GHC.CmmToAsm.Reg.Linear.pushedOut' of the procedure being
        --   allocated
        , rc_pushedOut  :: BlockId -> RealRegs -> RealReg -> Reg -> Bool

        -- | every allocatable register, from which each block's free
        --   registers on entry are derived
        , rc_initFree   :: !RealRegs

        -- | Native code generator configuration
        , rc_config     :: !NCGConfig
        }
