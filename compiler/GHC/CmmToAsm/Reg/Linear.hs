
-----------------------------------------------------------------------------
--
-- The register allocator
--
-- (c) The University of Glasgow 2004
--
-----------------------------------------------------------------------------

{-
The registers of a procedure are allocated block by block, in the order
of 'allocateBlocks'. The walk over a block keeps the free registers and
the register, the stack slot or both of each vreg ('RA_State'). 'raInsn' drops
a move of a value that nothing reads and most of those whose source dies,
and 'genRaInsn' has the steps for the other instructions; Note [Which register
to take] has the choice of a register.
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
import qualified GHC.CmmToAsm.X86.Instr as X86 (Instr)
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
import qualified GHC.Data.Word64Map.Strict as M
import GHC.Platform

import Data.Maybe
import Data.List (sortOn, transpose, union)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Control.Monad
import GHC.CmmToAsm.CFG (BlockFreqs)

-- -----------------------------------------------------------------------------
-- Top level of the register allocator

-- Allocate registers
--
-- Specialised, as is cmmTopLiveness, for x86: with neither SPECIALISE pragma
-- the compiler runs 0.74% more instructions compiling T3294 at -O, and 2.1%
-- more at -O0. NOINLINE [0] keeps the call in GHC.CmmToAsm for the pragma's
-- rule: the small alias that regAlloc is by Note [Cast worker/wrapper] in
-- GHC.Core.Opt.Simplify.Iteration would be inlined there before the rule
-- applies.
{-# NOINLINE [0] regAlloc #-}
regAlloc
        :: Instruction instr
        => NcgImpl statics instr jumpDest
        -> BlockFreqs
        -> LiveCmmDecl statics instr
        -> UniqDSM ( NatCmmDecl statics instr
                   , Maybe RegAllocStats )
{-# SPECIALISE regAlloc
      :: NcgImpl statics X86.Instr jumpDest -> BlockFreqs
      -> LiveCmmDecl statics X86.Instr
      -> UniqDSM ( NatCmmDecl statics X86.Instr, Maybe RegAllocStats )
  #-}

regAlloc _ _ (CmmData sec d)
        = return
                ( CmmData sec d
                , Nothing )

regAlloc ncgImpl freqs (CmmProc info lbl live sccs)
        = do
                !(!final_blocks, !stats, !stack_use)
                        <- linearRegAlloc (ncgConfig ncgImpl)
                                          (allocatableRegs ncgImpl) freqs
                                          info sccs

                let proc = CmmProc (li_statics info) lbl live
                                   (ListGraph final_blocks)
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
        -> BlockFreqs -- ^ each block's estimated frequency
        -> LiveInfo
        -> [SCC (LiveBasicBlock instr)]
              -- ^ instructions annotated with liveness
        -> UniqDSM ([NatBasicBlock instr], RegAllocStats, Int)

linearRegAlloc config regs freqs info sccs
 = UDSM $ \us -> do
    let -- found once for both users: twice, the compiler ran 0.07% more
        -- instructions compiling T9961 at -O0
        !loops = [ bs | CyclicSCC bs <- sccs ]
        !(!blocks, RA_State { ra_stack = stack, ra_stats = stats, ra_us = us' })
            = runR ctx us $ allocateBlocks freqs info loops sccs
        blocks_moves = [ (b, moveDests instrs)
                       | b@(BasicBlock _ instrs) <- flattenSCCs sccs ]
        clobbers = regClobbers blocks_moves
        ctx = RA_Context
                { rc_jumpLocs  = []
                , rc_jumpRegs  = 0
                , rc_here      = emptyUFM
                , rc_later     = plusUFMListWith
                                   (\as bs -> take 4 (as `union` bs))
                                   (map (mapUFM (: []) . snd) blocks_moves)
                , rc_ahead     = ([], [])
                , rc_info      = info
                , rc_clobbers  = clobbers
                , rc_pushedOut = pushedOut (ncgPlatform config) (li_regs info)
                                           clobbers loops
                , rc_initFree  = mkRealRegs regs
                , rc_config    = config }
     in DUniqResult (blocks, stats, getStackUse stack) us'

-- | The sets of real registers that some instruction writes, each with the
-- virtual registers live past such an instruction: one given a register of the
-- set would have to move out of it there. A vreg that its block moves into
-- a real register where it dies goes for that register ('firstFree'), so that
-- the instruction giving it a value counts as a write of the register: without
-- this containers' buildG ran 1.2% more instructions.
--
-- TODO: every write counts, however seldom its block runs: see
-- Note [Frequencies before register allocation] in GHC.CmmToAsm.CFG.
regClobbers :: Instruction instr
            => [(LiveBasicBlock instr, UniqFM VirtualReg Reg)]
            -> [(RealRegs, Regs)]
regClobbers blocks_moves
  = M.toList $ M.map fst $ M.fromListWith unite
      [ (hit, (others, others))
      | (BasicBlock _ instrs, moves) <- blocks_moves
      , let taken (RegVirtual vr) = lookupUFM moves vr
            taken r               = Just r
      , LiveInstr i (RU _ written) after <- instrs
      , let hit = mkRealRegs [ rr | RegWithFormat w _ <- written
                                  , Just (RegReal rr) <- [taken w] ]
            -- The real registers written stay, some thirty at a C call:
            -- firstFree and pushedOut look up vregs alone. A move of a vreg
            -- into a register is no such write for the vreg.
            others = foldl' delOneFromUniqSet after $
              [ w | RegWithFormat w@(RegVirtual _) _ <- written ]
              ++ [ v | Just (v, _) <- [takeRegRegMoveInstr i] ]
      , hit /= 0, uniqSetAny isVirtualReg others ]
  where
    -- the union and the last set that went into it: with that one, a few
    -- instructions back, a set shares all but what changed since, where
    -- minusUniqSet stops
    unite (new, _) (old, prev)
      = let !both = old `unionUniqSets` (new `minusUniqSet` prev) in (both, new)

-- | Whether 'raInsn' is to keep a move, in the given block, for the sake
-- of a loop: one to the given vreg from the given real register, or from
-- another vreg that is in it, where an instruction of the loop, a cyclic SCC,
-- writes the register while the vreg lives. In that register at the loop's
-- head, the vreg would leave it before the write and come back for each jump
-- back to the head, which takes the registers of the path into the loop.
--
-- Not where the block is in a loop itself, whose iterations would run the move,
-- too, nor where each of the given free registers of its class is written while
-- the vreg lives: it might then have to leave the next one as well, as in many
-- loops that call C.
--
-- The instructions of a loop are searched last, for a vreg that 'regClobbers'
-- has with the register and that is live into the block that the SCC lists
-- first: with every loop searched the compiler allocated 3% more compiling
-- a module of nofib's reptile. Made beforehand, the set of all vregs that
-- a loop pushes out made it run 0.5% more instructions compiling !16269's
-- CmmManyBasicBlocks.
pushedOut :: Instruction instr
          => Platform -> BlockMap Regs -> [(RealRegs, Regs)]
          -> [[LiveBasicBlock instr]]
          -> BlockId -> RealRegs -> RealReg -> Reg -> Bool
pushedOut _ _ _ [] _ _ _ _ = False
pushedOut platform live_into clobbers loops b free r v
  = or [ v `elementOfUniqSet` vregs | (hit, vregs) <- clobbers
                                    , r `elemRealRegs` hit ]
    && b `notElem` map blockId (concat loops)
    && free .&. classRegs platform v .&. complement written /= 0
    && or [ v `elementOfUniqSet` after
          | blocks@(BasicBlock first _ : _) <- loops
            -- first need not be the head. A vreg that the loop does not
            -- assign is live into all its blocks or into none. The move of one
            -- that it assigns can be dropped wrongly, which costs moves in the
            -- loop. To ask every block left no procedure of containers, parsec
            -- or Cabal-syntax fewer moves, and doubled the compiler's
            -- instructions for 2000 loops in a row.
          , v `elementOfUniqSet` mapFindWithDefault emptyUniqSet first live_into
          , BasicBlock _ instrs <- blocks
          , LiveInstr _ (RU _ ws) after <- instrs
          , RegWithFormat (RegReal w) _ <- ws, w == r ]
  where
    -- all that is written while v lives, as in 'firstFree'
    written = foldl' (.|.) 0 [ hit | (hit, vregs) <- clobbers
                                   , v `elementOfUniqSet` vregs ]

-- | Where a block first moves each vreg where it dies, followed through
-- the next such moves of others: a real register or a vreg.
moveDests :: Instruction instr
          => [LiveInstr instr] -> UniqFM VirtualReg Reg
moveDests = foldr add emptyUFM
  where
    add (LiveInstr instr _ after) dests
      | Just (RegVirtual v, d) <- takeRegRegMoveInstr instr
      , not $ RegVirtual v `elementOfUniqSet` after
      = addToUFM dests v $! case d of
          RegVirtual w | Just end <- lookupUFM dests w -> end
          _                                            -> d
      | otherwise = dests

-- | Allocate the blocks. The first jump allocated into a block fixes
-- the registers it starts with (Note [The first jump into a block fixes its
-- entry assignment] in GHC.CmmToAsm.Reg.Linear.JoinToTargets), so the hot path
-- should come first.
--
-- The procedure's first block goes first: it has to be first in the code, and
-- it has the arguments where the calling convention puts them, which a loop
-- calling the function again takes again. After it goes each time the first
-- in the given order, the SCCs in dependency order, of the blocks reached,
-- those that an allocated block jumps to and the return continuations, into
-- which no vreg is live, except that:
--
--  * With estimates, of a loop's blocks the hottest reached goes, so that
--    the colder side of a join pays its moves (megaparsec's skipManyTill ran
--    3.3% fewer instructions).
--
--  * A return continuation waits, until none is left but such ones, if at its
--    turn it jumps to a block not reached that runs over 'heatFactor' times
--    as often as it does, a loop's repeats counted: its reloads would choose
--    the registers of that block (#27800). Of those that wait the hottest goes.
--    How often the continuation jumps to the block is not what to compare with:
--    one that reaches it both directly and through an evaluation would wait,
--    and containers' IntSet.fromList ran 3.5% more instructions.
--
-- Without estimates a block counts as hot where it is in a loop that calls no
-- C function: a loop that calls one has its values in spill slots, and storing
-- them there at each iteration made nofib's fannkuch-redux run 9.7% more
-- instructions. A block that the estimates lack (#28088) counts as never run.
allocateBlocks :: Instruction instr
               => BlockFreqs -> LiveInfo
               -> [[LiveBasicBlock instr]]  -- ^ the cyclic ones of the SCCs
               -> [SCC (LiveBasicBlock instr)] -> RegM [NatBasicBlock instr]
allocateBlocks freqs info loops sccs
  -- nothing to move
  | null before, null loops
  , not estimated || null (drop 1 entry_ids)
  = foldr allocate (return []) from
  | otherwise
  = go Map.empty mapEmpty
       (zip [0 :: Int ..] (take 1 from ++ before ++ drop 1 from))
  where
    -- INLINE: without it the compiler allocated 0.16% more compiling T783 at -O0
    {-# INLINE allocate #-}
    allocate block others = do
      done <- processBlock ahead block
      (done ++) <$!> others

    -- the blocks past their turn that are reached, by heat where they wait and
    -- by place; those that are not, by label; and those whose turn is to come
    go !queue !unreached left
      | Just (((late, _), block), queue') <- Map.minViewWithKey queue
      , isNothing late || null left
      = allocate block $ uncurry go
          (foldl' reach (queue', unreached) (targets (blockId block))) left
      | (i, block@(BasicBlock b _)) : left' <- left
      = do
      assigs <- getBlockAssigR
      let reached d = isJust (lookupBlockAssignment d assigs)
                      || d `setMember` entries
          -- (the first block has place 0)
          late = heat b <$ guard (i > 0 && b `setMember` entries
            && or [ freq d > heatFactor * freq b
                  | d <- targets b, not (reached d) ])
      if reached b then go (Map.insert (late, i) block queue) unreached left'
                   else go queue (mapInsert b (i, block) unreached) left'
      | otherwise
      = assert (mapNull unreached) $ return []
    reach known@(queue, unreached) d = case mapLookup d unreached of
      Just (i, block) -> ( Map.insert (Nothing, i) block queue
                         , mapDelete d unreached )
      Nothing         -> known

    (before, from) = break ((`elem` take 1 entry_ids) . blockId)
                           (concatMap inScc sccs)
    inScc (CyclicSCC bs) | estimated = sortOn (heat . blockId) bs
    inScc scc                        = flattenSCC scc

    ahead = readsAhead freqs info (flattenSCCs sccs)
    entry_ids = li_entries info  -- the procedure's first block first
    entries = setFromList entry_ids
    targets b = mapFindWithDefault [] b (li_targets info)
    heat = Down . bucket . freq
    estimated = isJust freqs
    freq = fromMaybe (\b -> if b `setMember` quiet_loops then 2 else 1) freqs
    quiet_loops = setFromList
      [ b | bs <- loops, not (any calls bs), BasicBlock b _ <- bs ]
    -- only a call writes more than four registers
    calls (BasicBlock _ is)
      = or [ length (writes (liveUsage l)) > 4 | l <- is ]

-- | The factor by which two blocks' estimated frequencies count as different.
-- It damps what the estimate makes of the paths around an evaluation, where
-- static prediction can leave an unannotated test of a pointer's tag at 50/50
-- (Note [Static prediction of tag tests] in GHC.CmmToAsm.CFG).
heatFactor :: Double
heatFactor = 1.2

-- | The floor of the logarithm of an estimated frequency to base 'heatFactor',
-- so that blocks of about the same heat count as equal.
bucket :: Double -> Int
bucket h | h > 0     = floor (log h / log heatFactor)
         | otherwise = minBound

-- | Do register allocation on this basic block
--
processBlock
        :: Instruction instr
        => (BlockAssignment -> BlockId -> ([[Unique]], [[Unique]]))
                                        -- ^ 'readsAhead' of the procedure
        -> LiveBasicBlock instr         -- ^ block to do register allocation on
        -> RegM [NatBasicBlock instr]   -- ^ block with registers allocated

processBlock ahead (BasicBlock id instrs)
 = do   bassig <- getBlockAssigR
        ctx@RA_Context { rc_info = info, rc_initFree = init_free } <- getContextR
        let -- what the first jump here recorded, and nothing where no jump here
            -- has been allocated
            !(delta, assig) = fromMaybe (0, emptyAssignment)
                                        (lookupBlockAssignment id bassig)
            live = mapFindWithDefault emptyUniqSet id (li_regs info)
            dests = mapFindWithDefault [] id (li_targets info)
            -- the recorded assignments of the jump targets, in the jumps' order
            locs = mapMaybe (fmap snd . (`lookupBlockAssignment` bassig)) dests
        modify $ \s -> s
          { ra_delta    = delta
          , ra_assig    = assig
            -- The free registers are those that hold nothing live into the
            -- block, every real register live into it being in li_regs. Those
            -- free at the first jump here would lack a real register that only
            -- another way out of the jumping block needs, such as R1 where that
            -- is allocatable (#27981).
          , ra_freeregs = init_free .&. complement
                            (realRegsOf live .|. heldRegs (inReg assig))
          , ra_context  = ctx
              { rc_jumpLocs = locs
              , rc_jumpRegs = foldl' (.|.) 0 (map (heldRegs . inReg) locs)
              , rc_ahead    = ahead bassig id
              , rc_here     = moveDests instrs } }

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
    -- Nor do we eliminate it where the recorded assignments of the block's jump
    -- targets (rc_jumpLocs) have dst in a free register and another vreg in
    -- src's: the move puts dst there, which a jump to a block that has both so
    -- would otherwise have to swap with that vreg. Where none has a vreg in
    -- src's register, the jump moves dst on its own edge, where the move here
    -- would run on every path out of the block.
    -- Nor where a loop would push dst out of src's register ('pushedOut'), such
    -- as R1's, which each evaluation writes: the move here runs outside
    -- the loop, though on every path out of the block.
    RA_Context { rc_jumpLocs = locs, rc_jumpRegs = jumpRegs
               , rc_pushedOut = pushed_out } <- getContextR
    freeregs <- getFreeRegsR
    let wantedElsewhere rr dst
          = any (`elemRealRegs` freeregs) rs && rr `notElem` rs
            && rr `elemRealRegs` jumpRegs
          where rs = jumpLocRegs (getUnique dst) locs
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
                            _         -> realReg <$> lookupUFM regs src,
                          not (wantedElsewhere rr dst
                                 || pushed_out id freeregs rr dst) -> do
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

{- Note [Which register to take]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The free registers of a vreg's class are narrowed by these sets in turn, a set
with none of those left being passed over ('firstFree'). Of what is left it
takes the lowest.

 1. The register it has at a jump target of the block, where that is recorded
    (rc_jumpLocs). Where the blocks' frequencies are known, a vreg that holds
    it and is not read soon is evicted for it ('registerFor').

 2. That which it has in the first assignment that, recorded for a block it is
    live into, holds it in a register (Note [The first jump into a block fixes
    its entry assignment] in GHC.CmmToAsm.Reg.Linear.JoinToTargets), such as
    a loop's head.

 3. That into which the block moves it where it dies, so that the value is
    computed where it goes: a real register, such as R1 before an evaluation,
    or that of another vreg by 1 or 2, such as a loop variable's at the loop's
    end.

 4. Those that no instruction writes while it lives, as a C call writes
    an argument's, or gives a value to another vreg that goes there
    ('regClobbers'): it would have to move out of the way. A vreg that lives
    over a C call that writes every register of its class has none, and has to
    move whichever it takes. What is written before the move in 3 is not heeded
    there, nor in 3 and 5 what is written while the other vreg lives: neither
    gained anything in nofib.

 5. That into which any block moves it where it dies, as in 3, or moves that
    other vreg in turn, through up to four blocks: followed through one,
    containers' IntMap.fromAscList ran 1.6% more instructions, and the sum of a
    Data.Tree in post-order 4.8%. The blocks come in the order of the SCCs,
    which has a loop inside no other before what follows it, up to four
    destinations of a vreg: by the last block's alone Set.fromAscList ran 2.0%
    more, its loop computing a value where the loop's exit passes it on.

 6. Those that no jump target has another vreg in. Heeded in 2 to 5 too, this
    made nofib's fannkuch-redux run 0.8% more instructions.

 7. Those but register 1. On x86-64 it is R1's: an evaluation and a return
    write it, and a loop variable given it at the loop's entry moves at every
    iteration (#27981). AArch64 alone allocates it too, where nothing speaks
    for it or against it.

2, 4 and 5 are by vreg over the procedure, not by place: a Cmm local reloaded
after a call is one vreg with several lives, and the register recorded in its
first life is what 2 gives the later ones, so that life must keep out of what
is written in theirs. Masks of the writes ahead of each place, in place of
'regClobbers', were tried on an earlier form of this choice and made nofib's
k-nucleotide run 1.1% more instructions. A walk ahead from each place, by what
the instructions do with the vreg and with no first-used register, made it run
1.1% less, but the compiler 10% more compiling T3294 at -O0 and 5% at -O.
-}

-- | Of the given free registers of a class, the one to take for the vreg with
-- the given unique: Note [Which register to take].
firstFree :: Unique -> RealRegs -> RegM RealReg
firstFree u free = do
  bassig <- getBlockAssigR
  RA_Context { rc_jumpLocs = locs, rc_jumpRegs = jumpRegs, rc_here = here
             , rc_later = later, rc_clobbers = clobbers }
    <- getContextR
  let single rs = rs .&. (rs - 1) == 0
      -- what a set leaves of rs, unless that is nothing. Once a single one is
      -- left the set is not evaluated: written is a fold over all writes
      narrow rs s | single rs || rs .&. s == 0 = rs
                  | otherwise                  = rs .&. s
      only rs r = narrow rs (mkRealRegs [r])
      -- by the registers recorded for a vreg (1, 2)
      recorded rs v = foldl' only rs $ jumpLocRegs v locs
        ++ maybeToList (realReg <$> lookupUFM_Directly (firstUsed bassig) v)
      goal rs (RegReal r)    = only rs r
      goal rs (RegVirtual v) = recorded rs (getUnique v)
      -- what is written while u lives
      written = foldl' (.|.) 0 [ hit | (hit, vregs) <- clobbers
                                     , u `elemUniqSet_Directly` vregs ]
      -- by where blocks move v, and move that on, through n blocks
      onward :: Int -> RealRegs -> Unique -> RealRegs
      onward n rs v
        | n == 0 || single rs = rs
        | otherwise = foldl' next rs (lookupWithDefaultUFM_Directly later [] v)
          -- (a real register is no key of rc_later)
        where next rs' d = onward (n - 1) (goal rs' d) (getUnique d)
      own = foldl' goal (recorded free u) (lookupUFM_Directly here u)
      others = onward 4 (narrow own (complement written)) u
  return $! assert (free /= 0) $ RealRegSingle $ countTrailingZeros $
    foldl' narrow others [complement jumpRegs, complement (bit 1)]

-- | The registers of the class of the given one, and numbers that no register
-- has.
classRegs :: Platform -> Reg -> RealRegs
classRegs platform reg | isFloatReg first reg = complement ints
                       | otherwise            = ints
  where first = firstFloatReg platform
        ints  = bit first - 1

-- | 'jumpLocRegs' u locs: the registers the assignments locs give the virtual
-- register with unique u, in order: in rc_jumpLocs, those of the recorded jump
-- targets.
jumpLocRegs :: Unique -> [Assignment] -> [RealReg]
-- INLINE: out of line it made the compiler allocate 0.030% more compiling
-- nofib's puzzle at -O0 and 0.008% and 0.009% more at -O and -O2, and run
-- 0.013% more instructions compiling T3294 at -O0 and 0.008% more at -O2, on
-- GHC 10.1.20261108.
{-# INLINE jumpLocRegs #-}
jumpLocRegs u locs
  = [ r | assig <- locs
        , Just (RealRegUsage r _) <- [lookupUFM_Directly (inReg assig) u] ]

-- | A register for a vreg that is in none: a free one, not marked allocated
-- yet, or that of another vreg, which goes to its slot, stored there by
-- the instructions returned.
registerFor :: Instruction instr
            => [LiveInstr instr]      -- ^ the instructions after it in the block
            -> [RegWithFormat]        -- ^ those not to push out
            -> VirtualReg -> RegM ([instr], RealReg)
registerFor rest keep vr
 = do   platform <- getPlatform
        freeRegs <- getFreeRegsR
        Assignment regs slots <- getAssigR
        RA_Context { rc_ahead = ahead, rc_jumpLocs = locs } <- getContextR
        let ofClass = classRegs platform (RegVirtual vr)
            free = freeRegs .&. ofClass
            -- the registers of the class that hold no vreg of keep
            others = outside regs ofClass (map getUnique keep)
            -- those of the vregs read last. Not looked for where the block
            -- jumps to no other or the frequencies are not known: in the long
            -- blocks of T3294 it more than doubled the compiler's instructions
            -- at -O0 and saved a reload in two hundred
            left = case ahead of
              (_, [])         -> others
              (sooner, later) -> readLast regs (others .&. heldRegs regs)
                                          (sooner ++ vregsRead rest ++ later)
            -- of the vregs in the given registers, one in its slot too, which
            -- needs no store, else one that is not; the first by their uniques
            -- (Note [Unique Determinism and code generation])
            holder rs = listToMaybe
              [ v | m <- [regs `intersectUFM` slots, regs]
                  , v@(_, held) <- nonDetUFMToList m
                  , realReg held `elemRealRegs` rs ]

            goes -- the vreg in the first register that a jump target has vr in,
                 -- where nothing reads that vreg soon: on the way to the target
                 -- it would have to leave the register, if it is live there,
                 -- and vr to move there. A recorded target that readsAhead
                 -- leaves out, as it runs much less than another, or that is
                 -- over horizon instructions away can have that vreg in
                 -- a register: it is reloaded on the way there
                 | w : _ <- jumpLocRegs (getUnique vr) locs
                 , not (w `elemRealRegs` free), (_, later@(_ : _)) <- ahead
                 , held@(Just (temp, _)) <- holder (others .&. mkRealRegs [w])
                 , all (notElem temp) (take horizon (vregsRead rest ++ later))
                 = held
                 | free /= 0 = Nothing
                 | held@(Just _) <- holder left = held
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

-- | Belady's choice: of the given registers those that hold the vregs read
-- last, given what each instruction ahead reads. The registers of what one
-- reads leave the set, as long as others are left.
readLast :: RegMap RealRegUsage -> RealRegs -> [[Unique]] -> RealRegs
{-# INLINE readLast #-}  -- fuses with the list it is given
readLast regs start ahead = foldr leave (\_ left -> left) ahead horizon start
  where
    leave rs go n left
      | n == 0 || popCount left <= 1 = left
      | otherwise = go (n - 1) (if unread == 0 then left else unread)
      where unread = outside regs left rs

-- | For how many instructions ahead registerFor tells apart when
-- vregs are read.
horizon :: Int
horizon = 64

-- | What each instruction reads, the meta ones left out.
vregsRead :: Instruction instr => [LiveInstr instr] -> [[Unique]]
{-# INLINE vregsRead #-}  -- fuses with readLast
vregsRead instrs = [ map getUnique rs | LiveInstr instr (RU rs _) _ <- instrs
                                      , not (isMetaInstr instr) ]

-- | What is read after a block, as 'vregsRead': by its jump targets,
-- their instructions side by side, then by those of theirs; and before that
-- what counts as read sooner than by the rest of the block: the first of
-- the same where one of the targets runs much more often than the block, as
-- a loop's head does; not for a block of frequency 0, as one after a failed
-- heap check has, or one that the estimates lack (#28088).
-- A target that runs much less than another is left out. One with a recorded
-- assignment counts as reading the vregs that it has in registers, which are
-- reloaded on the way there, and no more: what it has in slots goes there in
-- any case. Nothing where the frequencies are not known.
readsAhead :: Instruction instr
           => BlockFreqs -> LiveInfo -> [LiveBasicBlock instr]
           -> BlockAssignment -> BlockId -> ([[Unique]], [[Unique]])
readsAhead Nothing _ _ = \_ _ -> ([], [])
readsAhead (Just freq) info blocks
  = \bassig ->
      let ahead b
            | freq b > 0, any ((> 4 * freq b) . freq) next
                        = (take (horizon `quot` 2) later, later)
            | otherwise = ([], later)
            where
              next  = targets b
              later = concat (transpose (map from next))
          from d
            | Just (_, Assignment regs _) <- lookupBlockAssignment d bassig
            = [nonDetKeysUFM regs]
            | otherwise = sooner ++ mapFindWithDefault [] d reads ++ later
            where (sooner, later) = ahead d
      in ahead
  where
    reads = mapFromList [ (b, vregsRead instrs) | BasicBlock b instrs <- blocks ]
    -- (a set, as a jump table names a target once for each entry)
    targets b = setElems $ setFromList [ d | d <- dests, 4 * freq d >= hottest ]
      where
        dests   = mapFindWithDefault [] b (li_targets info)
        hottest = foldl' max 0 (map freq dests)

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
