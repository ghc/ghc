
-----------------------------------------------------------------------------
--
-- The register allocator
--
-- (c) The University of Glasgow 2004
--
-----------------------------------------------------------------------------

{-
The registers of a procedure are allocated block by block, in the order
of the SCCs. The walk over a block keeps the free registers and
the register, the stack slot or both of each vreg ('RA_State'). 'raInsn' drops
a move of a value that nothing reads and most of those whose source dies,
and 'genRaInsn' has the steps for the other instructions.
The first jump into a block fixes where the block finds its vregs; a later one
that has them elsewhere goes through a new block of moves
(GHC.CmmToAsm.Reg.Linear.JoinToTargets).
-}

module GHC.CmmToAsm.Reg.Linear (
        regAlloc,
        module  GHC.CmmToAsm.Reg.Linear.Base,
        module  GHC.CmmToAsm.Reg.Linear.Stats
  ) where

import GHC.Prelude

import GHC.CmmToAsm.Reg.Linear.State
import GHC.CmmToAsm.Reg.Linear.Base
import GHC.CmmToAsm.Reg.Linear.StackMap
import GHC.CmmToAsm.Reg.Linear.Stats
import GHC.CmmToAsm.Reg.Linear.JoinToTargets
import GHC.CmmToAsm.Reg.Target
import GHC.CmmToAsm.Reg.Liveness
import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Monad (NcgImpl (..))
import GHC.CmmToAsm.Format
import GHC.CmmToAsm.Types
import GHC.Platform.Reg

import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Label
import GHC.Cmm

import GHC.Data.Graph.Directed
import GHC.Types.Unique
import GHC.Types.Unique.FM
import GHC.Types.Unique.DSM
import GHC.Types.Unique.Set
import GHC.Utils.Monad.StrictState (modify)
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Platform
import Data.Maybe
import Data.List (sortOn)
import Control.Monad

-- -----------------------------------------------------------------------------
-- Top level of the register allocator

-- Allocate registers
--
regAlloc
        :: Instruction instr
        => NcgImpl statics instr jumpDest
        -> LiveCmmDecl statics instr
        -> UniqDSM ( NatCmmDecl statics instr
                   , Maybe RegAllocStats )

regAlloc _ (CmmData sec d)
        = return
                ( CmmData sec d
                , Nothing )

regAlloc ncgImpl (CmmProc info lbl live sccs)
        = do
                !(!final_blocks, !stats, !stack_use)
                        <- linearRegAlloc (ncgConfig ncgImpl)
                                          (allocatableRegs ncgImpl)
                                          info sccs

                -- the later passes take the entry point from the front
                let front = sortOn ((/= head (li_entries info)) . blockId)
                    proc = CmmProc (li_statics info) lbl live
                                   (ListGraph (front final_blocks))
                    extra_stack = stack_use - maxSpillSlots ncgImpl

                proc' <- if extra_stack > 0
                    then fst <$> ncgAllocMoreStack ncgImpl extra_stack proc
                    else return proc

                return (proc', Just stats)


-- -----------------------------------------------------------------------------
-- Linear sweep to allocate registers


-- | Do register allocation on some basic blocks.
linearRegAlloc
        :: Instruction instr
        => NCGConfig
        -> [RealReg] -- ^ the allocatable registers
        -> LiveInfo
        -> [SCC (LiveBasicBlock instr)]
              -- ^ instructions annotated with liveness
        -> UniqDSM ([NatBasicBlock instr], RegAllocStats, Int)

linearRegAlloc config regs info sccs
 = UDSM $ \us -> do
    let !(!blocks, RA_State { ra_stack = stack, ra_stats = stats, ra_us = us' })
            = runR ctx us $
              linearRA_SCCs (li_entries info) (li_regs info) [] sccs
        ctx = RA_Context
                { rc_info      = info
                , rc_initFree  = mkRealRegs regs
                , rc_config    = config }
     in DUniqResult (blocks, stats, getStackUse stack) us'


linearRA_SCCs :: Instruction instr
              => [BlockId]
              -> BlockMap Regs
              -> [NatBasicBlock instr]
              -> [SCC (LiveBasicBlock instr)]
              -> RegM [NatBasicBlock instr]

linearRA_SCCs _ _ blocksAcc []
        = return $ reverse blocksAcc

linearRA_SCCs entry_ids block_live blocksAcc (AcyclicSCC block : sccs)
 = do   blocks' <- processBlock block
        linearRA_SCCs entry_ids block_live
                ((reverse blocks') ++ blocksAcc)
                sccs

linearRA_SCCs entry_ids block_live blocksAcc (CyclicSCC blocks : sccs)
 = do
        blockss' <- process entry_ids block_live blocks
        linearRA_SCCs entry_ids block_live
                (reverse (concat blockss') ++ blocksAcc)
                sccs

{- from John Dias's patch 2008/10/16:
   The linear-scan allocator sometimes allocates a block
   before allocating one of its predecessors, which could lead to
   inconsistent allocations. Make it so a block is only allocated
   if a predecessor has set the "incoming" assignments for the block, or
   if it's the procedure's entry block.

   BL 2009/02: Careful. If the assignment for a block doesn't get set for
   some reason then this function will loop. We should probably do some
   more sanity checking to guard against this eventuality.
-}

process :: forall instr. Instruction instr
        => [BlockId]
        -> BlockMap Regs
        -> [GenBasicBlock (LiveInstr instr)]
        -> RegM [[NatBasicBlock instr]]
process entry_ids _ =
    \blocks -> go blocks [] (return []) False
  where
    go :: [GenBasicBlock (LiveInstr instr)]
       -> [GenBasicBlock (LiveInstr instr)]
       -> [[NatBasicBlock instr]]
       -> Bool
       -> RegM [[NatBasicBlock instr]]
    go [] []         accum _madeProgress
      = return $ reverse accum

    go [] next_round accum madeProgress
      | not madeProgress
          {- BUGS: There are so many unreachable blocks in the code the warnings are overwhelming.
             pprTrace "RegAlloc.Linear.Main.process: no progress made, bailing out."
                (  text "Unreachable blocks:"
                $$ vcat (map ppr next_round)) -}
      = return $ reverse accum

      | otherwise
      = go next_round [] accum False

    go (b@(BasicBlock id _) : blocks) next_round accum madeProgress
      = do
          block_assig <- getBlockAssigR
          if isJust (lookupBlockAssignment id block_assig) || id `elem` entry_ids
            then do b' <- processBlock b
                    go blocks next_round (b' : accum) True

            else do go blocks (b : next_round) accum madeProgress

-- | Do register allocation on this basic block
--
processBlock
        :: Instruction instr
        => LiveBasicBlock instr         -- ^ block to do register allocation on
        -> RegM [NatBasicBlock instr]   -- ^ block with registers allocated

processBlock (BasicBlock id instrs)
 = do   bassig <- getBlockAssigR
        RA_Context { rc_info = info, rc_initFree = init_free } <- getContextR
        let -- what the first jump here recorded, and nothing where no jump here
            -- has been allocated
            !assig = fromMaybe emptyAssignment
                               (lookupBlockAssignment id bassig)
            live = mapFindWithDefault emptyUniqSet id (li_regs info)
        modify $ \s -> s
          { ra_assig    = assig
            -- The free registers are those that hold nothing live into the
            -- block, every real register live into it being in li_regs. Those
            -- free at the first jump here would lack a real register that only
            -- another way out of the jumping block needs, such as R1 where that
            -- is allocatable (#27981).
          , ra_freeregs = init_free .&. complement
                            (realRegsOf live .|. heldRegs (inReg assig)) }

        let go !code !fixups []  -- code: the instructions so far, last first
              = return $ BasicBlock id (reverse code) : fixups
            go code fixups (instr : rest) = do
              (code', new) <- raInsn code id instr rest
              go code' (new ++ fixups) rest
        go [] [] instrs

-- | Do allocation for a single instruction.
raInsn
        :: Instruction instr
        => [instr]                              -- ^ accumulator for instructions already processed.
        -> BlockId                              -- ^ the id of the current block
        -> LiveInstr instr                      -- ^ the instr to have its regs allocated, with liveness info.
        -> [LiveInstr instr]                    -- ^ the instructions after it in the block.
        -> RegM
                ( [instr]                       -- new instructions
                , [NatBasicBlock instr])        -- extra fixup blocks

raInsn new_instrs _ LiveInstr { liveInstr = instr } _
        | Just n        <- takeDeltaInstr instr
        = do    setDeltaR n
                return (new_instrs, [])

        | isMetaInstr instr
        = return (instr : new_instrs, [])


raInsn new_instrs id live@LiveInstr { liveInstr = instr } rest
 = do
    Assignment regs slots <- getAssigR

    -- If we have a reg->reg move into a virtual register, where the
    -- src register is not live after this instruction, and the dst
    -- register does not already have an assignment,
    -- and the source register is assigned to a register,
    -- then we can eliminate the instruction.
    -- (we can't eliminate it if the source register is on the stack alone,
    --  because we do not want to use one spill slot for different virtual
    --  registers)
    case takeRegRegMoveInstr instr of
        -- nothing reads the value moved
        Just (_, dst)   | isVirtualReg dst,
                          not (dst `elementOfUniqSet` liveAfter live) -> do
           releaseRegs (liveDieRead live) 0
           return (new_instrs, [])

        Just (src,dst)  | RegVirtual vr <- dst,
                          not (dst `elemUFM` regs || dst `elemUFM` slots),
                          src `elementOfUniqSet` liveDieRead live,
                          RU _ (RegWithFormat _ fmt : _) <- liveUsage live,
                          Just rr <- case src of
                            -- an allocatable one, as it dies here
                            RegReal r -> Just r
                            _         -> realReg <$> lookupUFM regs src
                          -> do
           let !held = RealRegUsage rr (heldAt vr fmt)
           -- (a real src is in neither map)
           setAssigR $ Assignment (addToUFM (delFromUFM regs src) dst held)
                                  (delFromUFM slots src)

           -- we have eliminated this instruction
           return (new_instrs, [])

        _ -> genRaInsn new_instrs id live rest

-- ToDo: what can we do about
--
--     R1 = x
--     jump I64[x] // [R1]
--
-- where x is mapped to the same reg as R1.  We want to coalesce x and
-- R1, but the register allocator doesn't know whether x will be
-- assigned to again later, in which case x and R1 should be in
-- different registers.  Right now we assume the worst, and the
-- assignment to R1 will clobber x, so we'll spill x into another reg,
-- generating another reg->reg move.


genRaInsn :: forall instr. Instruction instr
          => [instr]
          -> BlockId
          -> LiveInstr instr
          -> [LiveInstr instr]
          -> RegM ([instr], [NatBasicBlock instr])

genRaInsn new_instrs block_id
          live@LiveInstr { liveInstr = instr, liveUsage = RU read written }
          rest = do
    let !r_dying = liveDieRead live
        !w_dying = liveDieWrite live
        !real_written = mkRealRegs [ rr | RegWithFormat (RegReal rr) _ <- written
                                   ]

    -- (a), (b) allocate real regs for all vregs read by this instruction.
    r_spills <- allocateRegs True{-reading-} rest read [] read
    Assignment read_in _ <- getAssigR

    -- (c) save any temporaries which will be clobbered by this instruction
    --     After (a): with v1 in %rsi and read again later, "movq v1, %rsi"
    --     becomes "movq %rsi, %freereg; movq %rsi, %rsi", whose second move
    --     goes, not "movq %rsi, %freereg; movq %freereg, %rsi".
    clobber_saves <- saveClobberedTemps real_written r_dying rest

    -- (d) Update block map for new destinations
    -- NB. do this before removing dead regs from the assignment, because
    -- these dead regs might in fact be live in the jump targets (they're
    -- only dead in the code that follows in the current basic block).
    (fixup_blocks, adjusted_instr)
        <- joinToTargets block_id instr

    -- (e) Delete all register assignments for temps which are read
    --     (only) and die here.  Update the free registers.
    -- (f) Mark regs which are clobbered as unallocatable
    releaseRegs r_dying real_written

    -- (g) Allocate registers for the temporaries written, also those read
    w_spills <- allocateRegs False{-writing-} rest written [] written
    Assignment written_in _ <- getAssigR

    -- (h) Release registers for temps which are written here and not
    -- used again.
    releaseRegs w_dying 0

    let
        -- (i) Patch the instruction
        patched_instr :: instr
        !patched_instr
                = patchRegsOfInstr adjusted_instr patchLookup

        -- a vreg both read and written gets the register it is written in
        patchLookup :: Reg -> Reg
        patchLookup x
                | RegVirtual vr <- x
                , Just held <- lookupUFM
                    (if any ((== getUnique vr) . getUnique) written
                       then written_in else read_in) x
                = RegReal (realReg held)
                | otherwise
                = x

    -- (j) free up stack slots for dead spilled regs
    -- TODO (can't be bothered right now)

    -- The instructions are consed on in the order they are to run, the code so
    -- far being last first, and strictly: appended lazily, they leave a thunk
    -- an instruction until the block's end. A move within a register goes, even
    -- where the source lives on. A temp reloaded, by one instruction, only to
    -- die in a move is reloaded straight into the move's destination, after the
    -- store of the vreg that had that register, if there is one ('registerFor').
    let after = foldl' (flip (:))
        !saved = new_instrs `after` clobber_saves
        !before = saved `after` r_spills `after` w_spills
        !code = case takeRegRegMoveInstr patched_instr of
          Just (src, dst)
            | src == dst -> before
            | [load] <- r_spills, not (isEmptyUniqSet r_dying)
            , let !stored = saved `after` w_spills
            -> patchRegsOfInstr load (\r -> if r == src then dst else r)
                 : stored
          _ -> patched_instr : before

    return (code, fixup_blocks)

-- -----------------------------------------------------------------------------
-- releaseRegs

-- | Release the registers of what dies, then mark those of the second argument
-- allocated.
releaseRegs :: Regs -> RealRegs -> RegM ()
-- Where nothing dies and none is given the state is left unwritten: each write
-- builds a new RA_State, and with this one always made the compiler allocated
-- 2.3% more compiling T3294 at -O0, on GHC 10.1.20261108, measured before the
-- second argument.
releaseRegs dying written
  | isEmptyUniqSet dying, written == 0 = return ()
  | otherwise = do
      Assignment regs slots <- getAssigR
      free <- getFreeRegsR

      let gone = getUniqSet dying
          freed = realRegsOf dying .|. heldRegs (regs `intersectUFM` gone)
      setAssigR $ Assignment (regs `minusUFM` gone) (slots `minusUFM` gone)
      -- a register that is free already is a bug: two values had it
      setFreeRegsR $
        assertPpr (freed .&. free == 0) (ppr dying $$ ppr regs) $
        (freed .|. free) .&. complement written

-- | Take the given vreg out of its register, whose bit
-- in the free registers stays as it is, and return the store into its slot,
-- none where the slot has its value already.
toSlot :: Instruction instr
       => SpillReason -> Unique -> RealRegUsage -> RegM [instr]
{-# INLINE toSlot #-}  -- so that the state is built once with what follows
toSlot reason temp (RealRegUsage reg fmt) = do
  Assignment regs slots <- getAssigR
  store <- if temp `elemUFM_Directly` slots then return []
                                            else spillR reason temp reg fmt
  setAssigR $ Assignment (delFromUFM_Directly regs temp)
                         (addToUFM_Directly slots temp fmt)
  return store

-- -----------------------------------------------------------------------------
-- Clobber real registers

-- Move each vreg out of the registers that this instruction writes, unless it
-- is read there for the last time: into a register that is safe, else into its
-- slot. One that is in its slot too is only recorded there. The vregs the
-- instruction reads have their registers by now, which may be among those
-- written; the ones it writes get theirs after this, which may not.

saveClobberedTemps
        :: forall instr. Instruction instr
        => RealRegs              -- ^ real registers clobbered by this instruction
        -> Regs                  -- ^ registers which are no longer live after this instruction,
                                 -- because read for the last time
        -> [LiveInstr instr]     -- ^ the instructions after this one in the block
        -> RegM [instr]          -- return: instructions to spill any temps that will
                                 -- be clobbered.

saveClobberedTemps 0 _ _
        = return []

saveClobberedTemps clobbered dying rest
 = do
        Assignment regs _ <- getAssigR
        -- in the order of the uniques of the vregs, which decides which
        -- clobbered values move to free registers and which are spilled once
        -- those run out (Note [Unique Determinism and code generation])
        foldM save [] $ nonDetUFMToList $
          filterUFM ((`elemRealRegs` clobbered) . realReg) regs
            `minusUFM` getUniqSet dying
   where
     save :: [instr] -> (Unique, RealRegUsage) -> RegM [instr]
     save instrs (temp, held@(RealRegUsage reg fmt))
       = do config <- getConfig
            platform <- getPlatform

            freeRegs <- getFreeRegsR
            Assignment regs slots <- getAssigR
            let -- of the given free registers, those that the block leaves
                -- unwritten until it next reads the value: in any other the
                -- value would move again, or be spilled (#26631)
                unwritten free (RU rs ws : usages)
                  | free /= 0
                  , temp `notElem` map getUnique rs
                  = unwritten (free .&. complement (mkRealRegs
                                 [ r | RegWithFormat (RegReal r) _ <- ws ]))
                              usages
                unwritten free _ = free
                free = unwritten (freeRegs .&. classRegs platform (RegReal reg)
                                           .&. complement clobbered)
                                 (map liveUsage rest)

            if temp `elemUFM_Directly` slots || free == 0
              then (++ instrs) <$> toSlot SpillClobber temp held
              else do
                my_reg@(RealRegSingle n) <- firstFree temp free
                setFreeRegsR (clearBit freeRegs n)
                setAssigR $ Assignment
                  (addToUFM_Directly regs temp (RealRegUsage my_reg fmt)) slots
                return $ mkRegRegMoveInstr config fmt
                           (RegReal reg) (RegReal my_reg) : instrs

-- -----------------------------------------------------------------------------
-- allocateRegs

-- | Put each vreg that an instruction reads, or each that it writes, in
-- a register, reloading those read that are in their slots alone. The
-- instructions returned, stores and reloads, run before the instruction.
allocateRegs
        :: Instruction instr
        => Bool              -- ^ whether the instruction reads the vregs
        -> [LiveInstr instr] -- ^ the instructions after it in the block
        -> [RegWithFormat]   -- ^ all that it reads, or writes: not to push out
        -> [instr]           -- ^ the instructions so far (accum.)
        -> [RegWithFormat]   -- ^ those of them still to do
        -> RegM [instr]
allocateRegs _ _ _ spills [] = return spills
allocateRegs reading rest keep spills (RegWithFormat r fmt : rs) = do
  Assignment regs slots <- getAssigR
  spills' <- case r of
    RegReal _ -> return spills
    RegVirtual vr -> case lookupUFM regs r of
      Just (RealRegUsage reg regFmt) -> do
        unless (reading || fmt == regFmt && not (r `elemUFM` slots)) $
          wrote vr reg
        return spills
      Nothing -> do
        (stores, reg@(RealRegSingle n)) <- registerFor rest keep vr
        free <- getFreeRegsR
        setFreeRegsR $ clearBit free n
        case lookupUFM slots r of
          _ | not reading -> do
            wrote vr reg
            return $! stores ++ spills
          Just slotFmt -> do
            -- See Note [Use spilled format when reloading]
            load <- loadR SpillLoad (getUnique r) reg slotFmt
            modifyAssigR $ \assig ->
              let !held = RealRegUsage reg slotFmt
              in assig { inReg = addToUFM (inReg assig) r held }
            let !loaded = load ++ spills
            return $! stores ++ loaded
          Nothing ->
            pprPanic "allocateRegs: Cannot read from uninitialized register"
                     (ppr r)
            -- NOTE: if the input to the NCG contains some
            -- unreachable blocks with junk code, this panic
            -- might be triggered.  Make sure you only feed
            -- sensible code into the NCG.  In GHC.Cmm.Pipeline we
            -- call removeUnreachableBlocksProc at the end for this
            -- reason, and cmmToCmm drops what its folding leaves
            -- unreachable.
  allocateRegs reading rest keep spills' rs
  where
    -- the register alone has the value then, at the format written: (RF1) in
    -- Note [Allocated register formats]
    {-# INLINE wrote #-}  -- a call would take the state as a thunk
    wrote vr reg = modifyAssigR $ \(Assignment regs slots) ->
      let !held = RealRegUsage reg (heldAt vr fmt)
      in Assignment (addToUFM regs r held) (delFromUFM slots r)

-- | The format to record for a vreg that is written at the given one: (RF3) in
-- Note [Allocated register formats].
heldAt :: VirtualReg -> Format -> Format
heldAt VirtualRegD{}    VecFormat{}             = FF64
heldAt VirtualRegV128{} fmt | isFloatFormat fmt = VecFormat 2 FmtDouble
heldAt _                fmt                     = fmt

-- | Of the given free registers of a class, the one to take for the vreg with
-- the given unique: the one that the first assignment recorded with it has,
-- else the lowest.
firstFree :: Unique -> RealRegs -> RegM RealReg
firstFree u free = do
  bassig <- getBlockAssigR
  return $! case realReg <$> lookupUFM_Directly (firstUsed bassig) u of
    Just r | r `elemRealRegs` free -> r
    _ -> assert (free /= 0) $ RealRegSingle (countTrailingZeros free)

-- | The registers of the class of the given one, and numbers that no register
-- has.
classRegs :: Platform -> Reg -> RealRegs
classRegs platform reg | isFloatReg first reg = complement ints
                       | otherwise            = ints
  where first = firstFloatReg platform
        ints  = bit first - 1

-- | A register for a vreg that is in none: a free one, not marked allocated
-- yet, or that of another vreg, which goes to its slot, stored there by
-- the instructions returned.
registerFor :: Instruction instr
            => [LiveInstr instr]      -- ^ the instructions after it in the block
            -> [RegWithFormat]        -- ^ those not to push out
            -> VirtualReg -> RegM ([instr], RealReg)
registerFor _rest keep vr
 = do   platform <- getPlatform
        freeRegs <- getFreeRegsR
        Assignment regs slots <- getAssigR
        let ofClass = classRegs platform (RegVirtual vr)
            free = freeRegs .&. ofClass
            -- the registers of the class that hold no vreg of keep
            others = outside regs ofClass (map getUnique keep)
            -- of the vregs in the given registers, one in its slot too, which
            -- needs no store, else one that is not; the first by their uniques
            -- (Note [Unique Determinism and code generation])
            holder rs = listToMaybe
              [ v | m <- [regs `intersectUFM` slots, regs]
                  , v@(_, held) <- nonDetUFMToList m
                  , realReg held `elemRealRegs` rs ]

            goes | free /= 0 = Nothing
                 | held@(Just _) <- holder others = held
                 | otherwise
                 = pprPanic "RegAllocLinear.registerFor: no spill candidates" $
                     vcat [ text "allocating vreg:  " <> text (show vr)
                          , text "in registers: " <> ppr regs
                          , text "in slots: " <> ppr slots ]

        case goes of
          Just (temp, held) -> do
            store <- toSlot SpillAlloc temp held
            return (store, realReg held)
          Nothing -> do
            reg <- firstFree (getUnique vr) free
            return ([], reg)

-- | The registers of a set that hold none of the given vregs.
outside :: RegMap RealRegUsage -> RealRegs -> [Unique] -> RealRegs
outside regs = foldl' $ \rs u -> case lookupUFM_Directly regs u of
  Just held -> rs .&. complement (mkRealRegs [realReg held])
  Nothing   -> rs

{- Note [Allocated register formats]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We uphold the following principle for the format at which we keep track of
alllocated registers:

  RF1. Writes redefine the format.

    When we write to a register 'r' at format 'fmt', we consider the register
    to hold that format going forwards. This goes for the register that a move
    writes, too, where we eliminate the move.

    (An instruction that keeps a part of the register that is wanted later must
     have the format of the full register as its destination's, and must list
     the register as read: see Regs in GHC.CmmToAsm.Reg.Liveness.)

  RF2. Reads from a register do not redefine its format.

It is particularly important to get (RF1) correct, as otherwise we can end up in
the situation of T26411b, where of code such as

  movsd .Ln6m(%rip),%v1
  movupd %v1,%v2
  shufpd $0,%v2,%v2

we eliminate the move, so that %v2 takes the register of %v1 :: F64, but must
consider that %v2 :: F64x2 (shufpd broadcasts the low part to the high part). If
we fail to do that, then we will silently discard the top bits in spill/reload
operations.

  RF3. All formats that a vreg is recorded at take equally many stack slots.

    A vreg that outgrew its stack slot would need a new one. If one did so on one
    path to a join and not on another, the join could need a move from slot to
    slot, which fixupInstrs in GHC.CmmToAsm.Reg.Linear.JoinToTargets doesn't
    make (#27638). So getStackSlotFor panics.

    An unsafeCoerce# at the jump to a join point can write a vector to the vreg
    of a Double, or a Double to that of a vector. heldAt records the first as
    a Double, which is all that such a vreg has to give, and the second as
    a vector of 16 bytes: a vreg does not say how wide its vectors are. One that
    gets 32 bytes on another path can still lead to the panic.
-}

{- Note [Use spilled format when reloading]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Within a block we always reload at the full format that a register was spilled
at. The rationale is as follows:

  1. If later instructions only need the lower 64 bits of an XMM register,
     then we should have only spilled the lower 64 bits in the first place.
     (Whether this is true currently is another question.)
  2. If later instructions need say 128 bits, then we should immediately load
     the entire 128 bits, as this avoids multiple load instructions.

For (2), consider the situation of #26526, where we need to spill around a C
call (because we are using the System V ABI with no callee saved XMM registers).
Before register allocation, we have:

  vmovupd %v1 %v0
  call ...
  movsd   %v0 %v3
  movhlps %v0 %v4

The contents of %v0 need to be preserved across the call. We must spill %v0 at
format F64x2 (as later instructions need the entire 128 bits), and reload it
later. We thus expect something like:

  vmovupd %xmm1    %xmm0
  vmovupd %xmm0    72(%rsp) -- spill to preserve
  call ...
  vmovupd 72(%rsp) %xmm0    -- restore
  movsd   %xmm0    %xmm3
  movhlps %xmm0    %xmm4

This is certainly better than doing two loads from the stack, e.g.

  call ...
  movsd   72(%rsp) %xmm0 -- restore only lower 64 bits
  movsd   %xmm0    %xmm3
  vmovupd 72(%rsp) %xmm0 -- restore the full 128 bits
  movhlps %xmm0    %xmm4

The latter being especially risky because we don't want to believe %v0 is both
in a register and in its slot with format F64. The risk is that, when allocating
registers for the 'VMOVUPD' instruction, we think our data is already in
a register and thus doesn't need to be reloaded from memory, when in fact
we have only loaded the lower 64 bits of the data.
-}
