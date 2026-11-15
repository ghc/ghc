-- | Handles joining of a jump instruction to its targets.

--      The first time we encounter a jump to a particular basic block, we
--      record the assignment of temporaries.  The next time we encounter a
--      jump to the same block, we compare our current assignment to the
--      stored one.  They might be different if spilling has occurred in one
--      branch; so some fixup code will be required to match up the assignments.
--
module GHC.CmmToAsm.Reg.Linear.JoinToTargets (joinToTargets) where

import GHC.Prelude

import GHC.CmmToAsm.Reg.Linear.State
import GHC.CmmToAsm.Reg.Linear.Base
import GHC.CmmToAsm.Reg.Liveness (LiveInfo (..))
import GHC.CmmToAsm.Format
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Types

import GHC.Platform.Reg

import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Label
import GHC.Data.Maybe
import GHC.Types.Unique
import GHC.Types.Unique.FM
import GHC.Types.Unique.Set

import Control.Monad (forM)
import Data.List (partition)
import GHC.Data.Word64Map.Strict (isSubmapOfBy)

-- | For a jump instruction at the end of a block, generate fixup code so its
--      vregs are in the correct regs for its destination.
--
joinToTargets
        :: Instruction instr
        => BlockId                      -- ^ id of the current block
        -> instr                        -- ^ branch instr on the end of the source block.

        -> RegM ([NatBasicBlock instr] -- fresh blocks of fixup code.
                , instr)               -- the original branch
                                       -- instruction, but maybe
                                       -- patched to jump
                                       -- to a fixup block first.

joinToTargets id instr = case jumpDestsOfInstr instr of
        -- none, as for most: tested here, where the test inlines at the call
        []    -> return ([], instr)
        dests -> joinToTargets' [] id instr dests

-- | Join to the remaining destinations, with the fixup blocks made so far.
joinToTargets' :: Instruction instr
               => [NatBasicBlock instr] -> BlockId -> instr -> [BlockId]
               -> RegM ([NatBasicBlock instr], instr)
joinToTargets' new_blocks _ instr [] = return (new_blocks, instr)
joinToTargets' new_blocks id instr (dest:dests) = do
        fixUpInstrs <- joinToTarget dest
        if null fixUpInstrs
         then joinToTargets' new_blocks id instr dests
         else do
          -- instr' jumps to the fixup block wherever instr jumped to dest, so
          -- dest's later occurrences in dests, a jump table's other entries for
          -- it, make no block
          fixup_block_id <- mkBlockId <$> getUniqueR
          recordFixupBlock id fixup_block_id dest
          let block  = BasicBlock fixup_block_id
                         $ fixUpInstrs ++ [mkJumpInstr dest]
              instr' = patchJumpInstr instr $ \bid ->
                         if bid == dest then fixup_block_id else bid
          joinToTargets' (block : new_blocks) id instr' (filter (/= dest) dests)

-- | The code that puts each vreg live into the block where the assignment
-- recorded for the block has it. The first jump to the block needs none: it
-- records the current assignment (Note [The first jump into a block fixes its
-- entry assignment]).
joinToTarget :: Instruction instr => BlockId -> RegM [instr]
joinToTarget dest = do
        block_assig     <- getBlockAssigR
        assig           <- getAssigR
        case lookupBlockAssignment dest block_assig of
          Just (_, dest_assig)
            | dest_assig `holdsIn` assig -> return []
            | otherwise -> fixupInstrs assig dest_assig
          Nothing         -> do
            RA_Context { rc_info = info } <- getContextR
            let live = getUniqSet $ expectJust $
                         mapLookup dest (li_regs info)
                Assignment regs slots = assig
            recordBlockAssigR dest $ Assignment (regs `intersectUFM` live)
                                                (slots `intersectUFM` live)
            return []


{- Note [The first jump into a block fixes its entry assignment]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Of the jumps into a block, the first that the allocator processes records
the block's entry assignment (joinToTarget): where each vreg live into the block
is, in a register, in its slot or in both. Every jump into the block that is
processed later is made to conform to that assignment by fixup code
(fixupInstrs), whatever its own assignment and however often its edge runs. So
the order in which a block's predecessors are allocated decides where the moves
run. Except where allocateBlocks in GHC.CmmToAsm.Reg.Linear moves them, the
blocks come in dependency order, the path into a loop before the loop's body, so
that a loop's head takes the registers of the path into it, and its back edge
pays for any difference at every iteration. The preferences of Note [Which
register to take] there, and the moves that pushedOut there keeps, work to keep
a loop's values in its head's registers.

BUG TODO #27800: a return continuation that enters a loop through another
block is still allocated before the loop, and so is, without estimated
frequencies (-fno-cmm-static-pred, as at -O0), one that enters a loop
calling a C function. The edges of the loop can then run fixup code at every
iteration. Taking the entry first and then, after each SCC, one with a block
whose entry assignment is recorded, a cyclic one first, was tried and made
nofib's fannkuch-redux run 13% more instructions.
-}

-- | Whether the second assignment has every vreg of the first where the first
-- has it, whatever the formats.
holdsIn :: Assignment -> Assignment -> Bool
holdsIn (Assignment to_regs to_slots) (Assignment regs slots)
  = isSubmapOfBy (\to held -> realReg to == realReg held)
                 (ufmToIntMap to_regs) (ufmToIntMap regs)
    && isSubmapOfBy (\_ _ -> True) (ufmToIntMap to_slots) (ufmToIntMap slots)

-- | The instructions that take each vreg of the second assignment, a block's
-- recorded one, from where the first has it to where the second does.
--
-- A vreg has one run of slots and shares none
-- (GHC.CmmToAsm.Reg.Linear.StackMap), so no value moves from slot to slot, the
-- stores can come first, while every value is still in its register, and the
-- loads last, into registers that no value has to leave any more.
fixupInstrs :: Instruction instr => Assignment -> Assignment -> RegM [instr]
fixupInstrs (Assignment regs slots) (Assignment to_regs to_slots) = do
  stores <- sequence [ spillR SpillJoinRM vreg s fmt
                     | (vreg, (RealRegUsage s _, fmt))
                         <- both regs (to_slots `minusUFM` slots) ]
  moves  <- moveRegs [ (s, d, (vreg, fmt))
                     | (vreg, (RealRegUsage s _, RealRegUsage d fmt))
                         <- both regs to_regs ]
  loads  <- sequence [ loadR SpillJoinRM vreg d fmt
                     | (vreg, (_, RealRegUsage d fmt))
                         <- both slots (to_regs `minusUFM` regs) ]
  return $ concat stores ++ moves ++ concat loads
  where
    -- the order of the uniques decides that of the instructions and where
    -- moveRegs breaks a cycle (Note [Unique Determinism and code generation])
    both from to = nonDetUFMToList (intersectUFM_C (,) from to)

-- | Move values from the first registers to the second, all at once. Each is
-- a vreg's, in the format given. No register is the source of two moves or the
-- destination of two.
moveRegs :: Instruction instr
         => [(RealReg, RealReg, (Unique, Format))] -> RegM [instr]
moveRegs all_moves = do
  config <- getConfig
  case partition (\(_, d, _) -> d `elem` sources) moves of
    ([], []) -> return []

    -- Only cycles are left. Where one instruction can, we swap the registers of
    -- a move: the value that was in d is then in s, and the cycle is one move
    -- shorter, or done. Elsewhere, to avoid needing a temp register, the value
    -- of one move waits in its vreg's slot.
    ((s, d, (vreg, fmt)) : rest, [])
      | Just swap <- mkRegRegSwapInstr config (RegReal s) (RegReal d) -> do
          recordSpill SpillJoinRR vreg
          (swap :) <$> moveRegs [ (if s' == d then s else s', d', value)
                                | (s', d', value) <- rest ]
      | otherwise -> do
          store  <- spillR SpillJoinRM vreg s fmt
          instrs <- moveRegs rest
          load   <- loadR SpillJoinRM vreg d fmt
          return $ store ++ instrs ++ load

    (blocked, ready) -> do
      instrs <- forM ready $ \(s, d, (vreg, fmt)) -> do
        recordSpill SpillJoinRR vreg
        return $ mkRegRegMoveInstr config fmt (RegReal s) (RegReal d)
      (instrs ++) <$> moveRegs blocked
  where
    moves   = [ move | move@(s, d, _) <- all_moves, s /= d ]
    sources = [ s | (s, _, _) <- moves ]
