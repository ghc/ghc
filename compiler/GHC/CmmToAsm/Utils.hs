module GHC.CmmToAsm.Utils
   ( topInfoTable
   , entryBlocks
   , allocMoreStack
   )
where

import GHC.Prelude

import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Label
import GHC.Cmm hiding (topInfoTable)
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Types (NatCmmDecl)
import GHC.Types.Unique.DSM

-- | Returns the info table associated with the CmmDecl's entry point,
-- if any.
topInfoTable :: GenCmmDecl a (LabelMap i) (ListGraph b) -> Maybe i
topInfoTable (CmmProc infos _ _ (ListGraph (b:_)))
  = mapLookup (blockId b) infos
topInfoTable _
  = Nothing

-- | Return the list of BlockIds in a CmmDecl that are entry points
-- for this proc (i.e. they may be jumped to from outside this proc).
entryBlocks :: GenCmmDecl a (LabelMap i) (ListGraph b) -> [BlockId]
entryBlocks (CmmProc info _ _ (ListGraph code)) = entries
  where
        infos = mapKeys info
        entries = case code of
                    [] -> infos
                    BasicBlock entry _ : _ -- first block is the entry point
                       | entry `elem` infos -> infos
                       | otherwise          -> entry : infos
entryBlocks _ = []

-- Note [extra spill slots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- If the register allocator used more spill slots than we have
-- pre-allocated (rESERVED_C_STACK_BYTES), then we must allocate more
-- C stack space on entry and exit from this proc.  Therefore we
-- insert a "sub $N, %rsp" at every entry point, and an "add $N, %rsp"
-- before every non-local jump.
--
-- This became necessary when the new codegen started bundling entire
-- functions together into one proc, because the register allocator
-- assigns a different stack slot to each virtual reg within a proc.
-- To avoid using so many slots we could also:
--
--   - split up the proc into connected components before code generator
--
--   - rename the virtual regs, so that we re-use vreg names and hence
--     stack slots for non-overlapping vregs.
--
-- Note that when a block is both a non-local entry point (with an
-- info table) and a local branch target, we have to split it into
-- two, like so:
--
--    <info table>
--    L:
--       <code>
--
-- becomes
--
--    <info table>
--    L:
--       subl $rsp, N
--       jmp Lnew
--    Lnew:
--       <code>
--
-- and all branches pointing to L are retargetted to point to Lnew.
-- Otherwise, we would repeat the $rsp adjustment for each branch to
-- L.

-- | Give a procedure that many more spill slots: Note [extra spill slots].
allocMoreStack
  :: Instruction instr
  => (Int -> [instr])  -- ^ move the C stack pointer by a multiple of 16
                       -- bytes, down to allocate
  -> Int               -- ^ the size of a spill slot
  -> Int               -- ^ the number of slots
  -> NatCmmDecl statics instr
  -> UniqDSM (NatCmmDecl statics instr)
allocMoreStack _ _ _ top@CmmData{} = return top
allocMoreStack moveSp slotSize slots
               proc@(CmmProc info lbl live (ListGraph code)) = do
    retargetList <- mapM (\e -> (e,) <$> newBlockId) (entryBlocks proc)
    let
      -- every target keeps the C stack pointer a multiple of 16
      delta = (slots * slotSize + 15) .&. complement 15

      new_blockmap :: LabelMap BlockId
      new_blockmap = mapFromList retargetList

      insert_stack_insns (BasicBlock id insns) =
        case mapLookup id new_blockmap of
          Just new_id -> [ BasicBlock id $ moveSp (-delta) ++ [mkJumpInstr new_id]
                         , BasicBlock new_id insns' ]
          Nothing     -> [ BasicBlock id insns' ]
        where insns' = patch insns

      -- A block ends in a jump, which leaves the procedure if it names none of
      -- its blocks. Far branches, which may go to one by a register, are made
      -- later. x86's jump to stg_badAlignment leaves in the middle of a block,
      -- never to come back.
      patch [] = []
      patch (insn : insns)
        | all isMetaInstr insns, not (isMetaInstr insn)
        , null (jumpDestsOfInstr insn)
        = moveSp delta ++ insn : insns
        | otherwise
        = let !insn' = patchJumpInstr insn retarget in insn' : patch insns

      retarget b = mapFindWithDefault b b new_blockmap

    return $ CmmProc info lbl live $ ListGraph $ concatMap insert_stack_insns code
