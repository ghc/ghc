{-# LANGUAGE RecordWildCards #-}
module GHC.Cmm.LayoutStack (
       cmmLayoutStack, setInfoTableStackMap
  ) where

import GHC.Prelude hiding ((<*>))

import GHC.Platform
import GHC.Platform.Profile

import GHC.StgToCmm.Monad      ( newTemp ) -- XXX layering violation
import GHC.StgToCmm.Utils      ( callerSaveVolatileRegs  ) -- XXX layering violation
import GHC.StgToCmm.Foreign    ( saveThreadState, loadThreadState ) -- XXX layering violation

import GHC.Cmm
import GHC.Cmm.Info
import GHC.Cmm.BlockId
import GHC.Cmm.Config
import GHC.Cmm.CLabel ( hasHaskellName )
import GHC.Cmm.Utils
import GHC.Cmm.Graph
import GHC.Cmm.Liveness
import GHC.Cmm.ProcPoint
import GHC.Runtime.Heap.Layout
import GHC.Cmm.Dataflow
import GHC.Cmm.Dataflow.Block
import GHC.Cmm.Dataflow.Graph
import GHC.Cmm.Dataflow.Label
import GHC.Data.Maybe
import GHC.Data.Graph.Directed ( Node(..), SCC(..)
                               , stronglyConnCompFromEdgedVerticesUniq )
import GHC.Types.Name.Set ( NameSet, elemNameSet )
import GHC.Types.Unique.FM
import GHC.Types.Unique.Set ( differenceUniqueSet, filterUniqueSet
                            , foldrUniqueSet, intersectionUniqueSet )
import GHC.Cmm.LRegSet
import GHC.Types.Unique.DSM
import GHC.Utils.Misc

import GHC.Utils.Outputable hiding ( isEmpty )
import GHC.Utils.Panic
import Control.Monad.Fix
import Data.Array as Array
import Data.List ( partition )
import Data.List.NonEmpty ( NonEmpty (..) )

{- Note [Stack Layout]
   ~~~~~~~~~~~~~~~~~~~
The job of this pass is to

 - replace references to abstract stack Areas with fixed offsets from Sp.

 - replace the CmmHighStackMark constant used in the stack check with
   the maximum stack usage of the proc.

 - save any variables that are live across a call, and reload them as
   necessary.

Before stack allocation, local variables remain live across native
calls (CmmCall{ cmm_cont = Just _ }), and after stack allocation local
variables are clobbered by native calls.

We want to do stack allocation so that as far as possible
 - stack use is minimized, and
 - unnecessary stack saves and loads are avoided.

The algorithm we use is a variant of linear-scan register allocation,
where the stack is our register file.

We proceed in two passes, see Note [Two pass approach] for why they are not easy
to merge into one.

Pass 1:

 - First, we do a liveness analysis, which annotates every block with
   the variables live on entry to the block.

 - We traverse blocks in reverse postorder DFS; that is, we visit at
   least one predecessor of a block before the block itself.  The
   stack layout flowing from the predecessor of the block will
   determine the stack layout on entry to the block, together with what
   the loop needs where the block is a loop's head: see Note [Frames of loops].

 - We maintain a data structure

     Map Label StackMap

   which describes the contents of the stack and the stack pointer on
   entry to each block that is a successor of a block that we have
   visited.

 - For each block we visit:

    - Look up the StackMap for this block.

    - If this block is a proc point (or a call continuation, if we aren't
      splitting proc points), we need to reload all the live variables from the
      stack - but this is done in Pass 2, which calculates more precise liveness
      information (see description of Pass 2).

    - Walk forwards through the instructions:
      - At an assignment  x = Sp[loc]
        - Record the fact that Sp[loc] contains x, so that we won't
          need to save x if it ever needs to be spilled.
      - At an assignment  x = E
        - If x was previously on the stack, it isn't any more
      - At a store to an old slot, or an assignment that takes the address
        of old slots, as a reserve in a .cmm file does
        - The variables that were in those slots aren't there any more
      - At the last node, if it is a call or a jump to a proc point
        - Lay out the stack frame for the call (see setupStackFrame)
        - emit instructions to save all the live variables
        - Remember the StackMaps for all the successors
        - emit an instruction to adjust Sp
      - If the last node is a branch, then the current StackMap is the
        StackMap for the successors.

    - Manifest Sp: replace references to stack areas in this block
      with real Sp offsets. We cannot do this until we have laid out
      the stack area for the successors above.

      In this phase we also eliminate redundant stores to the stack;
      see elimStackStores.

  - There is one important gotcha: sometimes we'll encounter a control
    transfer to a block that already has a stack map (a join point),
    and in that case we might need to rearrange the stack to match
    what the block is expecting. (exactly the same as in linear-scan
    register allocation, except here we have the luxury of an infinite
    supply of temporary variables).

  - Finally, we update the magic CmmHighStackMark constant with the
    stack usage of the function, and eliminate the whole stack check
    if there was no stack use. (in fact this is done as part of the
    main traversal, by feeding the high-water-mark output back in as
    an input. I hate cyclic programming, but it's just too convenient
    sometimes.)

  There are plenty of tricky details: update frames, proc points, return
  addresses, foreign calls, and some ad-hoc optimisations that are
  convenient to do here and effective in common cases.  Comments in the
  code below explain these.

Pass 2:

- Calculate live registers, but taking into account that nothing is live at the
  entry to a proc point.

- At each proc point and call continuation, and at each body that Pass 1 split
  off one, insert reloads of live registers from the stack (they were saved by
  Pass 1).


Note [Two pass approach]
~~~~~~~~~~~~~~~~~~~~~~~~
The main reason for Pass 2 is being able to insert only the reloads that are
needed and the fact that the two passes need different liveness information.
Let's consider an example:

  .....
   \ /
    D   <- proc point
   / \
  E   F
   \ /
    G   <- proc point
    |
    X

Pass 1 needs liveness assuming that local variables are preserved across calls.
This is important because it needs to save any local registers to the stack
(e.g., if register a is used in block X, it must be saved before any native
call).
However, for Pass 2, where we want to reload registers from stack (in a proc
point), this is overly conservative and would lead us to generate reloads in D
for things used in X, even though we're going to generate reloads in G anyway
(since it's also a proc point).
So Pass 2 calculates liveness knowing that nothing is live at the entry to a
proc point. This means that in D we only need to reload things used in E or F.
This can be quite important, for an extreme example see testcase for #3294.

Merging the two passes is not trivial - Pass 2 is a backward rewrite and Pass 1
is a forward one. Furthermore, Pass 1 is creating code that uses local registers
(saving them before a call), which the liveness analysis for Pass 2 must see to
be correct.

-}


-- All stack locations are expressed as positive byte offsets from the
-- "base", which is defined to be the address above the return address
-- on the stack on entry to this CmmProc.
--
-- Lower addresses have higher StackLocs.
--
type StackLoc = ByteOff

{-
 A StackMap describes the stack at any given point.  At a continuation
 it has a particular layout, like this:

         |             | <- base
         |-------------|
         |     ret0    | <- base + 8
         |-------------|
         .  upd frame  . <- base + sm_ret_off
         |-------------|
         |             |
         .    vars     .
         . (live/dead) .
         |             | <- base + sm_sp - sm_args
         |-------------|
         |    ret1     |
         .  ret vals   . <- base + sm_sp    (<--- Sp points here)
         |-------------|

Why do we include the final return address (ret0) in our stack map?  I
have absolutely no idea, but it seems to be done that way consistently
in the rest of the code generator, so I played along here. --SDM

Note that we will be constructing an info table for the continuation
(ret1), which needs to describe the stack down to, but not including,
the update frame (or ret0, if there is no update frame).
-}

data StackMap = StackMap
 {  sm_sp   :: StackLoc
       -- ^ the offset of Sp relative to the base on entry
       -- to this block.
 ,  sm_args :: ByteOff
       -- ^ the number of bytes of arguments in the area for this block
       -- Defn: the offset of young(L) relative to the base is given by
       -- (sm_sp - sm_args) of the StackMap for block L.
 ,  sm_ret_off :: ByteOff
       -- ^ Number of words of stack that we do not describe with an info
       -- table, because it contains an update frame.
 ,  sm_regs :: UniqFM LocalReg (LocalReg,StackLoc)
       -- ^ regs on the stack
 }

instance Outputable StackMap where
  ppr StackMap{..} =
     text "Sp = " <> int sm_sp $$
     text "sm_args = " <> int sm_args $$
     text "sm_ret_off = " <> int sm_ret_off $$
     text "sm_regs = " <> pprUFM sm_regs ppr


cmmLayoutStack :: CmmConfig -> NameSet -> Bool -> ProcPointSet
               -> ByteOff
               -> (BlockId -> Bool)     -- cafsReachedToo
               -> CmmGraph
               -> UniqDSM (CmmGraph, LabelMap StackMap)
cmmLayoutStack cfg recursion by_thunk procpoints entry_args
               cafs_too graph0@(CmmGraph { g_entry = entry })
  = do
    -- We need liveness info. Dead assignments are removed later
    -- by the sinking pass.
    let livenessOf g = cmmLocalLivenessL (gen_killL platform) platform g
        liveness0 = livenessOf graph0
        blocks0   = revPostorder graph0
        -- See Note [Fields loaded again after a call]
        !(graph, blocks, liveness)
          | cmmFromStg cfg, cmmOptSink cfg
          , Just bs <- refetchFields platform procpoints cafs_too liveness0 cold
                                     blocks0 graph0
          , let g = ofBlockList entry bs
          = (g, bs, livenessOf g)
          | otherwise = (graph0, blocks0, liveness0)
        profile  = cmmProfile   cfg
        platform = profilePlatform profile
        -- the variables live on entry to a proc point, by unique, for the
        -- frames allocate sets up: each is defined in some block, none being
        -- live on entry
        regTable = foldl' (\m (BlockCC _ mid lst) ->
                         foldNodesBwdOO def mid (def lst m)) emptyUFM blocks
        def :: CmmNode e x -> UniqFM LocalReg LocalReg
            -> UniqFM LocalReg LocalReg
        def n m = foldLocalRegsDefd platform add m n
        add m r | r `elemLRegSet` across = addToUFM m r r
                | otherwise              = m
        -- each proc point's liveness forced as the list is built, not a thunk
        across = unionsLRegSet [ live | l <- setElems procpoints
                                      , let !live = liveOnEntry "cmmLayoutStack"
                                                                liveness l ]
        -- the blocks by label, and the cold ones
        blockmap = toBlockMap graph
        cold = unlikelyOnlyBlocks entry (toBlockMap graph0)
        -- a non-tail call that leads back to this procedure by known calls
        recCall :: CmmNode O C -> Bool
        recCall CmmCall{ cml_target = CmmLit (CmmLabel lbl), cml_cont = Just _ }
                  = maybe False (`elemNameSet` recursion) (hasHaskellName lbl)
        recCall _ = False
        -- the loops, a GC call's left out, looked for only where a block
        -- branches to one no later in reverse postorder
        loops = nestOf (const True)
        nestOf ok | back_edge = loopNest [ b | b <- blocks, let l = entryLabel b
                                             , not (l `setMember` cold), ok l ]
                  | otherwise = []
        back_edge = fst (foldr edges (False, setEmpty) blocks)
        edges b (found, later)
          = ( found || any (\s -> not (s `setMember` later || l `setMember` cold))
                           (successors (lastNode b))
            , setInsert l later )
          where l = entryLabel b
        -- See Note [Frames of loops]
        (frames, keeps)
          | cmmFromStg cfg = loopFrames platform recCall by_thunk ahead
                                        evaluation procpoints
                                        liveness regTable loops
          | otherwise      = (mapEmpty, setEmpty)
        -- the return point of the evaluation that a block ends in
        evaluation l = snd <$> mapLookup l diamonds
        diamonds | cmmFromStg cfg = diamondsOf procpoints blockmap blocks
                 | otherwise      = mapEmpty
        across_inner = acrossInner platform liveness conts $
                         nestOf (\l -> not (l `setMember` procpoints)
                                         || l `setMember` conts)
        conts = setFromList (map snd (mapElems diamonds))
        -- what two more calls on one path from a continuation need in slots,
        -- and what its block leaves there unread for the call that it ends in:
        -- see Note [Tagged path skips the stores]
        shared l
          | Just b <- mapLookup l blockmap, warmCall (lastNode b)
          = (two, one `differenceUniqueSet` atMiddle platform b mapEmpty)
          | otherwise = (two, emptyLRegSet)
          where (one, two) = needed l
        ahead  = fst . needed
        needed = neededAhead platform warmCall liveness blocks
        warmCall n = case n of
          CmmCall{ cml_cont = Just k } -> not (k `setMember` cold)
          CmmForeignCall{ succ = k }   -> not (k `setMember` cold)
          _                            -> False
        -- what a later call needs too, for the slot order of a recursive one
        -- where the procedure loops (allocate)
        laterOf n | notNull loops, recCall n
                  = unionsLRegSet (map ahead (successors n))
                  | otherwise = emptyLRegSet

    (final_stackmaps, _final_high_sp, new_blocks, bodies) <-
        mfix $ \ ~(rec_stackmaps, rec_high_sp, _new_blocks, _bodies) ->
            layout cfg across_inner shared laterOf diamonds
                   procpoints liveness entry entry_args regTable frames keeps
                   rec_stackmaps rec_high_sp blocks
    let -- what each body reloads itself
        slotted = mapFilter (not . isNullUFM . sm_regs) $ mapFromList
          [ (body_lbl b, sm { sm_regs = delListFromUFM (sm_regs sm)
                                                       (body_regs b) })
          | b <- mapElems bodies, let sm = body_map b ]
    graph_with_reloads <-
        insertReloadsAsNeeded cfg procpoints final_stackmaps slotted
                              entry new_blocks
    -- whether a block ends in a safe foreign call, Pass 2 changing no last node
    let safe_call = any (\b -> case lastNode b of
                                 CmmForeignCall{} -> True
                                 _                -> False) new_blocks
        blocks_with_reloads = toBlockList graph_with_reloads
    new_blocks' <-
        if safe_call
          then mapM (lowerSafeForeignCall profile) blocks_with_reloads
          else return blocks_with_reloads
    let -- Pass 2's graph as it is where the lowering changes no block
        graph | safe_call = ofBlockList entry new_blocks'
              | otherwise = graph_with_reloads
    return (graph, final_stackmaps)

-- -----------------------------------------------------------------------------
-- Pass 1
-- -----------------------------------------------------------------------------

layout :: CmmConfig
       -> (BlockId -> Maybe LRegSet)    -- acrossInner
       -> (BlockId -> (LRegSet, LRegSet)) -- what to store before a tag test
       -> (CmmNode O C -> LRegSet)      -- what a later call needs too
       -> LabelMap (BlockId, BlockId)   -- diamondsOf
       -> LabelSet                      -- proc points
       -> LabelMap CmmLocalLive         -- liveness
       -> BlockId                       -- entry
       -> ByteOff                       -- stack args on entry
       -> UniqFM LocalReg LocalReg      -- the variables live on entry to
                                        -- a proc point, by unique
       -> LabelMap (LRegSet, Maybe (ByteOff, LRegSet))
                                        -- loop heads' variables and frames
       -> LabelSet                      -- continuations whose frames keep
                                        -- the stack's depth

       -> LabelMap StackMap             -- [final] stack maps
       -> ByteOff                       -- [final] Sp high water mark

       -> [CmmBlock]                    -- [in] blocks

       -> UniqDSM
          ( LabelMap StackMap           -- [out] stack maps
          , ByteOff                     -- [out] Sp high water mark
          , [CmmBlock]                  -- [out] new blocks
          , LabelMap SplitBody          -- [out] bodies split off continuations
          )

layout cfg across_inner shared laterOf diamonds procpoints liveness
       entry entry_args regTable frames keeps final_stackmaps final_sp_high
       blocks
  = go blocks init_stackmap entry_args [] mapEmpty
  where
    (updfr, cont_info)  = collectContInfo blocks

    init_stackmap = mapSingleton entry
                      StackMap{ sm_sp   = entry_args
                              , sm_args = entry_args
                              , sm_ret_off = updfr
                              , sm_regs = emptyUFM
                              }

    go :: [Block CmmNode C C]
       -> LabelMap StackMap
       -> StackLoc
       -> [CmmBlock]
       -> LabelMap SplitBody
       -> UniqDSM ( LabelMap StackMap, StackLoc, [CmmBlock]
                  , LabelMap SplitBody )
    go [] acc_stackmaps acc_hwm acc_blocks bodies
      = return (acc_stackmaps, acc_hwm, acc_blocks, bodies)

    go (b0 : bs) acc_stackmaps acc_hwm acc_blocks bodies
      = do
       let (entry1@(CmmEntry entry_lbl tscope), middle0, last0) = blockSplit b0

       -- of a continuation that a tag test jumps to, the return point,
       -- which goes on to the body, laid out here. The body cannot assume
       -- in their slots the variables stored in the call's block only
           (return_point, entry0, stack0@StackMap { sm_sp = sp0 })
             | Just (SplitBody l' sm _) <- mapLookup entry_lbl bodies
             = ( [ blockJoin entry1
                     (maybeAddSpAdj cfg (sm_sp stack_ret)
                                    (sm_sp stack_ret - sm_sp sm) emptyBlock)
                     (CmmBranch l') ]
               , CmmEntry l' tscope
               , sm )
             | otherwise = ([], entry1, stack_ret)
           stack_ret
               = mapFindWithDefault
                     (pprPanic "no stack map for" (ppr entry_lbl))
                     entry_lbl acc_stackmaps

       -- (a) Update the stack map to include the effects of
       --     assignments in this block
       let stack1 = foldBlockNodesF (procMiddle (cmmPlatform cfg) acc_stackmaps)
                                    middle0 stack0

       -- (b) Look at the last node and if we are making a call or
       --     jumping to a proc point, we must save the live
       --     variables, adjust Sp, and construct the StackMaps for
       --     each of the successor blocks.  See handleLastNode for
       --     details.
       (middle1, sp_off, last1, fixup_blocks, out, new_bodies)
           <- handleLastNode cfg procpoints liveness cont_info frames keeps
                             regTable shared (laterOf last0) across_inner
                             (mapLookup entry_lbl diamonds) bodies
                             acc_stackmaps stack1 tscope last0

       -- (c) Manifest Sp: run over the nodes in the block and replace
       --     CmmStackSlot with CmmLoad from Sp with a concrete offset.
       --
       -- our block:
       --    middle0          -- the original middle nodes
       --    middle1          -- live variable saves from handleLastNode, before
       --                        the assignments of argument registers that end
       --                        middle0
       --    Sp = Sp + sp_off -- Sp adjustment goes here
       --    last1            -- the last node
       --
       let middle0' = blockToList middle0
           -- copied by (++) only where something is appended: always copied,
           -- the nodes made the compiler run 0.23% more instructions and
           -- allocate 0.5% more compiling T3294 at -O0, 0.086% more and 0.17%
           -- more at -O, and 0.081% more and 0.17% more at -O2, on GHC
           -- 10.1.20261108
           middle_pre | null middle1 = middle0'
                      | (regs, before) <- spanEnd assignsArg middle0'
                      = before ++ middle1 ++ regs
           -- The saves go before the assignments of argument registers that
           -- end the block: behind them, a variable saved from such a register
           -- would first have to move out of the way. They pass what no save
           -- changes, a local or a literal assigned to any global register but
           -- Sp, by which the slots are addressed. An argument that this block
           -- loads from the slot that a save writes keeps its place before
           -- the saves: behind them, the load would need another register.
           assignsArg (CmmAssign (CmmGlobal (GlobalRegUse r _)) e) = r /= Sp &&
             case e of CmmReg (CmmLocal l) -> not (overwritten l)
                       CmmLit _            -> True
                       _                   -> False
           assignsArg _ = False
           -- (the variables in slots are loaded at the proc points)
           overwritten l
             | entry_lbl `setMember` procpoints
             , Just (_, n) <- lookupUFM (sm_regs stack1) l
             = or [ m == n | CmmStore (CmmStackSlot Old m) _ _ <- middle1 ]
             | otherwise = False

       let final_blocks =
               manifestSp cfg final_stackmaps stack0 sp0 final_sp_high
                          entry0 middle_pre sp_off last1 fixup_blocks

       let acc_stackmaps' = mapUnion acc_stackmaps out

           -- If this block jumps to the GC, then we do not take its
           -- stack usage into account for the high-water mark.
           -- Otherwise, if the only stack usage is in the stack-check
           -- failure block itself, we will do a redundant stack
           -- check.  The stack has a buffer designed to accommodate
           -- the largest amount of stack needed for calling the GC.
           --
           this_sp_hwm | isGcJump last0 = 0
                       | otherwise      = sp0 - sp_off

           hwm' = maximum (acc_hwm :| this_sp_hwm : map sm_sp (mapElems out))

       go bs acc_stackmaps' hwm' (return_point ++ final_blocks ++ acc_blocks)
          (mapUnion bodies new_bodies)

-- | The cycles of the blocks given: the strongly connected components with
-- a cycle of the graph of their edges among themselves.
blockCycles :: [CmmBlock] -> [[CmmBlock]]
blockCycles bs =
  [ xs | CyclicSCC xs <- stronglyConnCompFromEdgedVerticesUniq
                           [ DigraphNode b (entryLabel b) (successors (lastNode b))
                           | b <- bs ] ]

-- | The loops of the blocks given, which are in reverse postorder, as each loop
-- is, its head first. Each is followed by the loops inside it: the cycles left
-- without its head. (The bound on the depth is arbitrary: without one,
-- functions that all jump to one another would lose a block a level.)
loopNest :: [CmmBlock] -> [[CmmBlock]]
loopNest = go (8 :: Int)
  where
    go 0 _  = []
    go n bs = [ l | loop <- mapElems loops, l <- loop : go (n - 1) (drop 1 loop) ]
      where
        loops = mapFromListWith (++)
                  [ (k, [b]) | b <- reverse bs
                             , Just k <- [mapLookup (entryLabel b) cycleOf] ]
        cycleOf = mapFromList
                    [ (entryLabel x, entryLabel k)
                    | xs@(k : _) <- blockCycles bs, x <- xs ] :: LabelMap BlockId

-- | A last node with its edges to the first label sent to the second.
retargetTo :: BlockId -> BlockId -> CmmNode O C -> CmmNode O C
retargetTo a b = mapSuccessors (\x -> if x == a then b else x)

-- | The blocks that every path from the entry reaches by the unlikely side of
-- a conditional branch, as a heap or stack check's call to the GC and its
-- continuation are
unlikelyOnlyBlocks :: BlockId -> LabelMap CmmBlock -> LabelSet
unlikelyOnlyBlocks entry blockmap
  = setFromList [ l | l <- mapKeys blockmap, not (l `setMember` others) ]
  where
    others = regionFrom likely blockmap [entry]
    likely :: CmmNode O C -> BlockId -> Bool
    likely CmmCondBranch{ cml_true = t, cml_false = f, cml_likely = Just lk } s
      = s == (if lk then t else f)
    likely _ _ = True

-- | The variable a node stores
storedReg :: CmmNode O O -> Maybe LocalReg
storedReg (CmmStore _ (CmmReg (CmmLocal r)) _) = Just r
storedReg _                                    = Nothing

{- Note [Frames of loops]
~~~~~~~~~~~~~~~~~~~~~~~~~
A block takes the stack map of the first of its predecessors that layout visits,
and every later edge into it gets a fixup making the stack look the same. For
a loop's head that first edge is the one into the loop. So a variable in a slot
there that the loop assigns would be stored on every turn (#27991), and a call
that returns into the loop would push its frame on every turn and the turn's end
pop it, storing each time what the loop never changes.

So a loop's head takes from that edge only the slots of variables that no block
of the loop assigns (but for the blocks that only unlikely branches reach, which
count as outside: the fixup of an edge back from one stores what it assigned),
and where a call returns into the loop, the edge sets a frame up for the whole
loop (handleBranch): it saves all such variables live at the head, and moves Sp
as deep as the largest frame of the loop's return points needs. What the calls
behind the loop need of these variables has the oldest of the slots that
the edge fills, so that the frames of those calls can be trimmed.
The return points keep that depth, as a diamond's does (Note [Diamond frames
keep their depth]). The variables saved are live in all of the loop, so each
of its calls needs them in a slot. The edge into a loop in a loop saves what
only the inner one leaves alone, in free slots of the outer frame where there
is one.

But a call of the loop can lead back to it through a thunk or an unknown
function, and each level of that recursion then holds the frame of the call. So
the frame is trimmed, at the price of two moves of Sp (callDepth),
  - where Sp is more than twice as deep as this frame needs. Otherwise nested
    lazy filters over records, with a call on a rare path that all fields
    of a record are live across, used four times the stack.
  - at any depth for the evaluation at the loop's head, where a thunk
    of the CmmGroup calls the procedure. In filter that thunk is the lazy rest
    of the result, and the evaluation is of the list that the loop consumes,
    so that nested filters lead from one such evaluation to the next.
    In nofib's primes, 1000 filters deep, a word more a level had nearly
    every element cross the end of a stack chunk.

Saving any variables live at the head, at any depth, would be right, since
every later edge into it is fixed up; which loops get a frame is a matter
of speed. It costs a loop of no turn an Sp move at its entry and one at its
exit, and the stores. So none is set up
  - for return points reached only through unlikely branches: the GC call
    of a heap check returns into many a loop that makes no other call.
  - where the loop makes a non-tail call that leads back to its procedure,
    at once or by known calls of others of the CmmGroup: it turns about once
    an entry (nofib's tak, a self tail call around calls of itself). But where
    the head itself sets up a diamond's frame (Note [diamond proc point]), as
    a loop over a list does, one before the loop costs nothing. The frame of
    the recursive call is trimmed there, or each level of the recursion would
    hold the loop's depth, a stack the GC then scans (containers' folds over
    a line-shaped tree, a procedure for the node and one for its children).
    A call of a local function that does not call back is no such call: vector's
    nextPermutationBijective makes two in every turn of its benchmark's loop.
  - where the head is a proc point: always so, for a loop with a return point,
    where proc points are split.
  - in hand-written Cmm: a stack check in the loop or behind it would read
    as passed, the frame being set up before it, and a push or a reserve can lie
    around the head. A procedure made from STG starts with its stack check.
-}

-- | For each loop, by its head, the variables live there that the loop assigns
-- nowhere and, where the edge into it sets a frame up, the size of the largest
-- frame in the loop and what the calls behind the loop need; and the return
-- points that callDepth keeps deep. Given which calls recur, whether a thunk
-- of the CmmGroup calls the procedure, what the calls from a block on need and,
-- for a block that sets up a diamond's frame, the return point of its call. See
-- Note [Frames of loops].
loopFrames :: Platform -> (CmmNode O C -> Bool) -> Bool -> (BlockId -> LRegSet)
           -> (BlockId -> Maybe BlockId)
           -> ProcPointSet -> LabelMap CmmLocalLive -> UniqFM LocalReg LocalReg
           -> [[CmmBlock]]
           -> (LabelMap (LRegSet, Maybe (ByteOff, LRegSet)), LabelSet)
loopFrames platform recCall by_thunk ahead evaluation procpoints liveness
           regTable loops
  = ( mapFromList [ (h, (kept, size)) | (h, kept, size, _) <- found ]
    , setFromList [ k | (_, _, Just _, ks) <- found, k <- ks ] )
  where
    -- the evaluations at the loops' heads, where a thunk can lead back to them
    at_heads = setFromList [ k | by_thunk, b : _ <- loops
                               , Just k <- [evaluation (entryLabel b)] ]
    found =
      [ ( h
        , kept
        , if notNull conts && (null deeper || isJust (evaluation h))
            then Just (largest, behind) else Nothing
        , [ k | k <- conts, k `notElem` deeper
              , not (k `setMember` at_heads) ] )
      | loop <- loops
      , h : ls <- [map entryLabel loop]
      , not (h `setMember` procpoints)
      , let kept   = live h `differenceUniqueSet`
                       foldr (foldBlockNodesF defd) emptyLRegSet loop
            conts  = filter (`setMember` procpoints) ls
            deeper = [ k | b <- loop, let n = lastNode b, recCall n
                         , k <- successors n ]
            -- what the calls behind the loop need
            behind = unionsLRegSet
              [ ahead s | b <- loop, s <- successors (lastNode b)
                        , not (s `setMember` inside) ]
            inside = setFromList (h : ls) :: LabelSet
            largest = platformWordSizeInBytes platform + foldl' max 0
              [ sum [ localRegBytes platform r
                    | u <- elemsLRegSet (live c)
                    , Just r <- [lookupUFM_Directly regTable u] ]
              | c <- conts ] ]
    live l = liveOnEntry "loopFrames" liveness l
    defd :: CmmNode e x -> LRegSet -> LRegSet
    defd n s = foldLocalRegsDefd platform (flip insertLRegSet) s n

-- -----------------------------------------------------------------------------

-- Not foolproof, but GCFun is the culprit we most want to catch
isGcJump :: CmmNode O C -> Bool
isGcJump (CmmCall { cml_target = CmmReg (CmmGlobal (GlobalRegUse l _)) })
  = l == GCFun || l == GCEnter1
isGcJump _something_else = False

-- -----------------------------------------------------------------------------

-- This doesn't seem right somehow.  We need to find out whether this
-- proc will push some update frame material at some point, so that we
-- can avoid using that area of the stack for spilling. Ideally we would
-- capture this information in the CmmProc (e.g. in CmmStackInfo; see #18232
-- for details on one ill-fated attempt at this).
--
-- So we'll just take the max of all the cml_ret_offs.  This could be
-- unnecessarily pessimistic, but probably not in the code we
-- generate.

-- Beside it, the calls' ContInfo by the label each returns to.
collectContInfo :: [CmmBlock] -> (ByteOff, LabelMap ContInfo)
collectContInfo blocks
  = (maximum (expectNonEmpty ret_offs), mapFromList (catMaybes mb_argss))
 where
  (mb_argss, ret_offs) = mapAndUnzip get_cont blocks

  get_cont :: Block CmmNode x C -> (Maybe (Label, ContInfo), ByteOff)
  get_cont b =
     case lastNode b of
        CmmCall { cml_cont = Just l, .. }
           -> (Just (l, ContInfo cml_ret_args cml_ret_off), cml_ret_off)
        CmmForeignCall { .. }
           -> (Just (succ, ContInfo ret_args ret_off), ret_off)
        _other -> (Nothing, 0)

-- | The bytes of arguments that a proc point takes, returned by the calls that
-- return there, and the offset its frame starts at, their cml_ret_off
data ContInfo = ContInfo !ByteOff !ByteOff

-- -----------------------------------------------------------------------------
-- Updating the StackMap from middle nodes

-- Look for loads from stack slots, and update the StackMap.  This is
-- purely for optimisation reasons, so that we can avoid saving a
-- variable back to a different stack slot if it is already on the
-- stack.
--
-- This happens a lot: for example when function arguments are passed
-- on the stack and need to be immediately saved across a call, we
-- want to just leave them where they are on the stack.
--
-- A variable leaves the StackMap where its slot can get another value. That is
-- at a store to an old slot, such as an argument of a tail call or a field
-- of a frame that a push in a .cmm file makes. It is also where a reserve
-- in a .cmm file takes the address of old slots, since its body can write
-- through that address. A variable stored in the slot it is in leaves too: the
-- slot is the pushed frame's from there on, and another push of the frame can
-- have put another value in it. Stores to young slots need no such care: a
-- call's young area is above the slot of every variable that is live where the
-- call returns.
--
procMiddle :: Platform -> LabelMap StackMap -> CmmNode e x -> StackMap
           -> StackMap
procMiddle platform stackmaps node sm
  = case node of
     CmmAssign (CmmLocal r) (CmmLoad (CmmStackSlot area off) _ _)
       -> sm { sm_regs = addToUFM (sm_regs sm) r (r,loc) }
        where loc = getAreaOff stackmaps area + off
     CmmAssign reg e
       | CmmStackSlot Old n <- e -> overwritten 0 n sm'
       | otherwise               -> sm'
        where sm' = case reg of
                CmmLocal r -> sm { sm_regs = delFromUFM (sm_regs sm) r }
                CmmGlobal{} -> sm
     CmmStore (CmmStackSlot Old n) e _
       -> overwritten (n - width) n sm
        where width = widthInBytes (typeWidth (cmmExprType platform e))
     CmmUnsafeForeignCall _ results _
       -> sm { sm_regs = delListFromUFM (sm_regs sm) results }
     _other
       -> sm
  where
    -- the bytes from offset @from@, excluded, to offset @to@ get new values,
    -- and the frame of a proc point that no call returns to, where a branch
    -- from here on sets it up, starts no lower than @to@
    overwritten from to m = m { sm_regs = filterUFM untouched (sm_regs m)
                              , sm_ret_off = max to (sm_ret_off m) }
      where untouched (r, off) = off <= from
                                 || off - localRegBytes platform r >= to

-- -----------------------------------------------------------------------------
-- Handling stack allocation for a last node

-- | What a continuation that a tag test jumps to is split into beside the return
-- point: Note [Tagged path skips the reloads]
data SplitBody = SplitBody
  { body_lbl  :: BlockId     -- ^ the block the tag test jumps to instead
  , body_map  :: StackMap    -- ^ the frame that the test sets up, without the
                             -- variables stored in a call's block only
  , body_regs :: [LocalReg]  -- ^ the variables taken in registers
  }

-- We take a single last node and turn it into:
--
--    C1 (some statements)
--    Sp = Sp + N
--    C2 (some more statements)
--    call f()          -- the actual last node
--
-- plus possibly some more blocks (we may have to add some fixup code
-- between the last node and the continuation).
--
-- C1: is the code for saving the variables across this last node onto
-- the stack, if the continuation is a call or jumps to a proc point.
--
-- C2: if the last node is a safe foreign call, we have to inject some
-- extra code that goes *after* the Sp adjustment.

handleLastNode
   :: CmmConfig -> ProcPointSet -> LabelMap CmmLocalLive
   -> LabelMap ContInfo -> LabelMap (LRegSet, Maybe (ByteOff, LRegSet))
   -> LabelSet -> UniqFM LocalReg LocalReg
   -> (BlockId -> (LRegSet, LRegSet)) -> LRegSet
   -> (BlockId -> Maybe LRegSet)
   -> Maybe (BlockId, BlockId)
   -> LabelMap SplitBody -> LabelMap StackMap -> StackMap -> CmmTickScope
   -> CmmNode O C
   -> UniqDSM
      ( [CmmNode O O]      -- nodes to go *before* the Sp adjustment
      , ByteOff            -- amount to adjust Sp
      , CmmNode O C        -- new last node
      , [CmmBlock]         -- new blocks
      , LabelMap StackMap  -- stackmaps for the continuations
      , LabelMap SplitBody -- the body split off here, by its continuation
      )

handleLastNode cfg procpoints liveness cont_info frames keeps regTable shared
               later across_inner diamond bodies stackmaps
               stack0@StackMap { sm_sp = sp0 } tscp last
  = case last of
      --  At each return / tail call,
      --  adjust Sp to point to the last argument pushed, which
      --  is cml_args, after popping any other junk from the stack.
      CmmCall{ cml_cont = Nothing, .. } -> do
        let sp_off = sp0 - cml_args
        return ([], sp_off, last, [], mapEmpty, mapEmpty)

      --  At each CmmCall with a continuation:
      CmmCall{ cml_cont = Just cont_lbl, .. } ->
        return $ lastCall cont_lbl cml_args cml_ret_args cml_ret_off

      CmmForeignCall{ succ = cont_lbl, .. } ->
        return $ lastCall cont_lbl (platformWordSizeInBytes platform) ret_args ret_off
              -- one word of args: the return address

      CmmBranch {}     ->  handleBranches
      CmmCondBranch {} ->  handleBranches
      CmmSwitch {}     ->  handleBranches
  where
     platform = cmmPlatform cfg
     -- Calls and ForeignCalls are handled the same way:
     lastCall :: BlockId -> ByteOff -> ByteOff -> ByteOff
              -> ( [CmmNode O O]
                 , ByteOff
                 , CmmNode O C
                 , [CmmBlock]
                 , LabelMap StackMap
                 , LabelMap SplitBody
                 )
     lastCall lbl cml_args cml_ret_args cml_ret_off
      =  ( assignments
         , spOffsetForCall sp0 cont_stack cml_args
         , last
         , [] -- no new blocks
         , mapSingleton lbl cont_stack
         , mapEmpty )
      where
         (assignments, cont_stack) = prepareStack (callDepth lbl) lbl
                                                  cml_ret_args cml_ret_off

     -- How deep the frame of a call that returns to l is, given the depth that
     -- it needs: see Note [Frames of loops]
     callDepth l sp | l `setMember` keeps, sp0 <= 2 * sp = max sp0 sp
                    | otherwise                          = sp

     prepareStack depth lbl cml_ret_args cml_ret_off
       | Just cont_stack <- mapLookup lbl stackmaps
             -- If we have already seen this continuation before, then
             -- we just have to make the stack look the same:
       = (fixupStack stack0 cont_stack, cont_stack)
             -- Otherwise, we have to allocate the stack frame
       | otherwise
       = ( save_assignments
         , new_cont_stack { sm_sp = depth (sm_sp new_cont_stack) } )
       where
        (new_cont_stack, save_assignments)
           = setupStackFrame platform later lbl liveness
                             regTable cml_ret_off cml_ret_args stack0


     -- For other last nodes (branches), if any of the targets is a
     -- proc point, we have to set up the stack to match what the proc
     -- point is expecting.
     --
     handleBranches :: UniqDSM ( [CmmNode O O]
                                , ByteOff
                                , CmmNode O C
                                , [CmmBlock]
                                , LabelMap StackMap
                                , LabelMap SplitBody )

     handleBranches
         -- an earlier test has split l: give the body what it expects
       | Just (c, l) <- diamond, Just b <- mapLookup l bodies
       = return ( fixupStack stack0 (body_map b)
                , sp0 - sm_sp (body_map b)
                , retargetTo l (body_lbl b) last, []
                , mapSingleton c (body_map b)
                , mapEmpty )

       | Just (c, l) <- diamond
       , let !(ContInfo cont_args ret_off) = contInfo l
             (assigs, cont_stack) = prepareStack id l cont_args ret_off
       = do
         let -- See Note [Tagged path skips the stores]
             lazy_regs | whole = []
                       | otherwise = take 16
                           [ r | Just r <- map storedReg assigs
                               , not (r `elemLRegSet` twice)
                               , slot r >= hole ]
             (twice, passed) = shared l
             -- the oldest slot of a variable that is not in passed
             hole = foldl' min maxBound
                      [ o | (r, o) <- stackSlotRegs cont_stack
                          , not (r `elemLRegSet` passed) ]
             slot r = maybe maxBound snd (lookupUFM (sm_regs cont_stack) r)
             -- See Note [Diamond frames keep their depth]
             (test_sp, call_sp)
               | whole     = (sm_sp cont_stack, sm_sp cont_stack)
               | otherwise = ( max sp0 (sm_sp cont_stack)
                             , callDepth l (sm_sp cont_stack) )
             -- the frame without them: the call's block stores them
             test_stack = cont_stack
               { sm_sp = test_sp
               , sm_regs = delListFromUFM (sm_regs cont_stack) lazy_regs }
             -- See Note [Tagged path skips the reloads]
             regs = case across_inner l of
               Nothing  -> lazy_regs
               Just acr -> [ r | (r, _) <- stackSlotRegs cont_stack
                               , not (r `elemLRegSet` acr) || r `elem` lazy_regs ]
             -- l stays in one block, and its frame has every variable, where
             -- another way into l was laid out before this one
             whole = cmmSplitProcPoints cfg || l `mapMember` stackmaps
         split <- if whole || null regs && call_sp == test_sp
           then return Nothing
           else do l' <- newBlockId
                   return (Just (SplitBody l' test_stack regs))
         return ( filter (maybe True (`notElem` lazy_regs) . storedReg) assigs
                , sp0 - test_sp
                , maybe last (\b -> retargetTo l (body_lbl b) last) split, []
                , mapFromList [ (l, cont_stack { sm_sp = call_sp })
                              , (c, test_stack) ]
                , maybe mapEmpty (mapSingleton l) split )

        | otherwise = do
          pps <- mapM handleBranch (successors last)
          let lbl_map :: LabelMap Label
              lbl_map = mapFromList [ (l,tmp) | (l,tmp,_,_) <- pps ]
              fix_lbl l = mapFindWithDefault l l lbl_map
          return ( []
                 , 0
                 , mapSuccessors fix_lbl last
                 , concat [ blk | (_,_,_,blk) <- pps ]
                 , mapFromList [ (l, sm) | (l,_,sm,_) <- pps ]
                 , mapEmpty )

     -- For a branch to a proc point, the bytes of arguments it takes and
     -- the offset its frame starts at, both those of the calls returning to it,
     -- as the offset here can be that before or after a push in a .cmm file;
     -- where no call returns to it, no arguments and the offset here
     contInfo l = fromMaybe (ContInfo 0 (sm_ret_off stack0))
                            (mapLookup l cont_info)

     -- For each successor of this block
     handleBranch :: BlockId -> UniqDSM (BlockId, BlockId, StackMap, [CmmBlock])
     handleBranch l
        --   (a) if the successor already has a stackmap, we need to
        --       shuffle the current stack to make it look the same.
        --       We have to insert a new block to make this happen.
        | Just stack2 <- mapLookup l stackmaps
        = fixup stack2 (fixupStack stack0 stack2)

        --   (b) if the successor is a proc point, save everything
        --       on the stack.
        | l `setMember` procpoints
        = let !(ContInfo cont_args ret_off) = contInfo l
          in uncurry fixup (setupStackFrame platform emptyLRegSet l
                              liveness regTable ret_off cont_args stack0)

        --   (c) if it is a loop's head, save the loop's invariants and move
        --       Sp to where the loop's calls need it: Note [Frames of loops].
        | Just (saved, Just (size, behind)) <- mapLookup l frames
        = let ret_off = sm_ret_off stack0
              (stack2, assigs) = allocate platform behind ret_off
                                          regTable saved stack0
              -- with a word for the return address beyond the variables
          in fixup stack2 { sm_sp = sp0 `max` (ret_off + size)
                                      `max` plusW platform (sm_sp stack2) 1 }
                   assigs

        --   (d) otherwise, the current StackMap is the StackMap for
        --       the continuation.  But we must remember to remove any
        --       variables from the StackMap that are *not* live at
        --       the destination, because this StackMap might be used
        --       by fixupStack if this is a join point; and where that is
        --       a loop's head, any that the loop assigns.
        | otherwise = return (l, l, stack1, [])
        where live = mapFindWithDefault (panic "handleBranch") l liveness
              kept = maybe live fst (mapLookup l frames)
              stack1 = stack0 { sm_regs = filterUFM is_kept (sm_regs stack0) }
              is_kept (r,_) = r `elemLRegSet` kept
              fixup stack2 assigs = do
                (tmp_lbl, block) <- makeFixupBlock cfg sp0 l stack2 tscp assigs
                return (l, tmp_lbl, stack2, block)


makeFixupBlock :: CmmConfig -> ByteOff -> Label -> StackMap
               -> CmmTickScope -> [CmmNode O O]
               -> UniqDSM (Label, [CmmBlock])
makeFixupBlock cfg sp0 l stack tscope assigs
  | null assigs && sp0 == sm_sp stack = return (l, [])
  | otherwise = do
    tmp_lbl <- newBlockId
    let sp_off = sp0 - sm_sp stack
        block = blockJoin (CmmEntry tmp_lbl tscope)
                          ( maybeAddSpAdj cfg sp0 sp_off
                           $ blockFromList assigs )
                          (CmmBranch l)
    return (tmp_lbl, [block])


-- Sp is currently pointing to current_sp,
-- we want it to point to
--    (sm_sp cont_stack - sm_args cont_stack + args)
-- so the difference is
--    sp0 - (sm_sp cont_stack - sm_args cont_stack + args)
spOffsetForCall :: ByteOff -> StackMap -> ByteOff -> ByteOff
spOffsetForCall current_sp cont_stack args
  = current_sp - (sm_sp cont_stack - sm_args cont_stack + args)


-- | create a sequence of assignments to establish the new StackMap,
-- given the old StackMap.
fixupStack :: StackMap -> StackMap -> [CmmNode O O]
fixupStack old_stack new_stack = concatMap move new_locs
 where
     old_map  = sm_regs old_stack
     new_locs = stackSlotRegs new_stack

     move (r,n)
       | Just (_,m) <- lookupUFM old_map r, n == m = []
       | otherwise = [CmmStore (CmmStackSlot Old n)
                               (CmmReg (CmmLocal r))
                               NaturallyAligned]


-- | The variables live on entry to a block the procedure's entry reaches, each
-- of which has a fact: fixpointAnalysis gives one to every block it reaches.
-- Every proc point is so reached, as is every continuation layout sets up a
-- frame for, cpsTop's passes leaving no call in an unreached block that returns
-- to an unreached one; a missing fact would give a frame saving nothing live.
liveOnEntry :: String -> LabelMap CmmLocalLive -> BlockId -> CmmLocalLive
liveOnEntry site liveness l = case mapLookup l liveness of
  Just live -> live
  Nothing   -> pprPanic site (text "no liveness for" <+> ppr l)

setupStackFrame
             :: Platform
             -> LRegSet                 -- @later@: see allocate
             -> BlockId                 -- label of continuation
             -> LabelMap CmmLocalLive   -- liveness
             -> UniqFM LocalReg LocalReg -- the live variables by unique
             -> ByteOff      -- updfr
             -> ByteOff      -- bytes of return values on stack
             -> StackMap     -- current StackMap
             -> (StackMap, [CmmNode O O])

setupStackFrame platform later lbl liveness regTable updfr_off ret_args
                stack0
  = (cont_stack, assignments)
  where
      -- get the set of LocalRegs live in the continuation
      live = liveOnEntry "setupStackFrame" liveness lbl

      -- the stack from the base to updfr_off is off-limits.
      -- our new stack frame contains:
      --   * saved live variables
      --   * the return address [young(C) + 8]
      --   * the args for the call,
      --     which are replaced by the return values at the return
      --     point.

      -- everything up to updfr_off is off-limits
      -- stack1 contains updfr_off, plus everything we need to save
      (stack1, assignments) = allocate platform later updfr_off regTable
                                       live stack0

      -- And the Sp at the continuation is:
      --   sm_sp stack1 + ret_args
      cont_stack = stack1{ sm_sp = sm_sp stack1 + ret_args
                         , sm_args = ret_args
                         , sm_ret_off = updfr_off
                         }


-- Note [diamond proc point]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- This special case looks for the pattern we get from a typical
-- tagged case expression:
--
--    if (R1 & 7) != 0 goto L1 else goto L2
--  L2:
--    Sp[young(L1)] = L1
--    call [R1] returns to L1
--  L1: live: {y}
--    x = R1
--
-- If we let the generic case handle this, we get
--
--    if (R1 & 7) != 0 goto L1a else goto L2
--  L2:
--    Sp[-16] = L1
--    Sp[-8] = y
--    Sp = Sp - 16
--    call [R1] returns to L1
--  L1a:
--    Sp[-8] = y
--    Sp = Sp - 16
--    goto L1
--  L1:
--    x = R1
--
-- The code for saving the live vars is duplicated in each branch, and
-- furthermore there is an extra jump in the fast path (assuming L1 is
-- a proc point, which it probably is if there is a heap check).
--
-- So to fix this we want to set up the stack frame before the
-- conditional jump.  That is right where one way leads to L1 and the other to
-- a block that only stores the return address L1 and makes the call, and that is
-- entered by such jumps alone: the frame set up before the jump is then the one
-- that each way would set up.  The jump's condition is evaluated after that,
-- so it must not read the stack.
--
-- In Cmm generated from STG both hold where the call passes a register, which
-- its block then does not set.  Only emitEnter makes such a block, any other
-- call's setting each register that it passes (copyOutOflow; no argument is
-- the register itself), and makes it for a test of that register.  Common
-- block elimination merges two such blocks only where their continuations are
-- one.  Not so where the call passes no register, as one of an IO () function's
-- worker can: as it returns nothing either, its continuation can be merged with
-- the other way out of a branch, and its block with that of another call, which
-- a branch to elsewhere enters, with Sp not moved.  In a .cmm file anything can
-- be, hence cmmFromStg.

-- | The diamonds: for each block that ends in such a jump, the block of the call
-- and the continuation. See Note [diamond proc point]
diamondsOf :: ProcPointSet -> LabelMap CmmBlock -> [CmmBlock]
           -> LabelMap (BlockId, BlockId)
diamondsOf procpoints blockmap blocks
  = mapFromList
      [ (entryLabel b, (c, l))
      | b <- blocks
      , CmmCondBranch{ cml_true = t, cml_false = f } <- [lastNode b]
      , (c, l) <- [(f, t), (t, f)]
      , not (c `setMember` procpoints)
      , Just (BlockCC _ mid CmmCall{ cml_cont = Just l'
                                   , cml_args_regs = _ : _ }) <-
          [mapLookup c blockmap]
      , [CmmStore (CmmStackSlot (Young l1) _) (CmmLit (CmmBlock l2)) _] <-
          [blockToList mid]
      , all (== l) [l', l1, l2] ]

-- -----------------------------------------------------------------------------
-- Saving live registers

-- | Given a set of live registers and a StackMap, save all the registers
-- on the stack and return the new StackMap and the assignments to do
-- the saving.
--
-- Those that a later call needs in a slot too (@later@) get the oldest free
-- slots, so that the frame of that call, once the others have died, trims from
-- the young end rather than keeping their slots as holes, which each level
-- of a recursion through that call holds (containers' Data.Graph.dfs on a star).
-- @later@ is given only for the frame of a recursive non-tail call in
-- a procedure that loops, and for the frame of a loop.
allocate :: Platform -> LRegSet -> ByteOff
         -> UniqFM LocalReg LocalReg -> CmmLocalLive -> StackMap
         -> (StackMap, [CmmNode O O])
allocate platform later ret_off tbl live
         stackmap@StackMap{ sm_sp = sp0, sm_regs = regs0 }
 =
   -- we only have to save regs that are not already in a slot of the frame,
   -- in the order of their uniques (elemsLRegSet) but for those in later:
   -- see Note [Unique Determinism and code generation].
   -- A slot below ret_off can lie in a pushed frame: in a .cmm file a branch
   -- from outside a push can lead to the block that a call in the push's body
   -- returns to.
   let to_save = ordered (++)
                   [ expectJust (lookupUFM_Directly tbl u)
                   | u <- elemsLRegSet live, not (u `elemUFM_Directly` regs1) ]
       ordered join xs
         | nullLRegSet later = xs
         | (needed, others) <- partition (`elemLRegSet` later) xs
         = join needed others
       regs1   = filterUFM (\(r, off) -> r `elemLRegSet` live
                               && off - localRegBytes platform r >= ret_off)
                           regs0
   in

   -- make a map of the stack
   let stack = reverse $ Array.elems $
               accumArray (\_ x -> x) Empty (1, toWords platform (max sp0 ret_off)) $
                 ret_words ++ live_words
            where ret_words =
                   [ (x, Occupied)
                   | x <- [ 1 .. toWords platform ret_off] ]
                  live_words =
                   [ (toWords platform x, Occupied)
                   | (r,off) <- nonDetEltsUFM regs1,
                   -- See Note [Unique Determinism and code generation]
                     let w = localRegBytes platform r,
                     x <- [ off, off - platformWordSizeInBytes platform .. off - w + 1] ]
   in

   -- Pass over the stack: find slots to save all the new live variables,
   -- choosing the oldest slots first (hence a foldr).
   let
       save slot ([], stack, n, assigs, regs) -- no more regs to save
          = ([], slot:stack, plusW platform n 1, assigs, regs)
       save slot (to_save, stack, n, assigs, regs)
          = case slot of
               Occupied ->  (to_save, Occupied:stack, plusW platform n 1, assigs, regs)
               Empty
                 | Just (stack', r, to_save') <-
                       select_save to_save (slot:stack)
                 -> let assig = CmmStore (CmmStackSlot Old n')
                                         (CmmReg (CmmLocal r))
                                         NaturallyAligned
                        n' = plusW platform n 1
                   in
                        (to_save', stack', n', assig : assigs, (r,(r,n')):regs)

                 | otherwise
                 -> (to_save, slot:stack, plusW platform n 1, assigs, regs)

       -- we should do better here: right now we'll fit the smallest first,
       -- but it would make more sense to fit the biggest first.
       select_save :: [LocalReg] -> [StackSlot]
                   -> Maybe ([StackSlot], LocalReg, [LocalReg])
       select_save regs stack = go regs []
         where go []     _no_fit = Nothing
               go (r:rs) no_fit
                 | Just rest <- dropEmpty words stack
                 = Just (replicate words Occupied ++ rest, r, rs++no_fit)
                 | otherwise
                 = go rs (r:no_fit)
                 where words = localRegWords platform r

       -- fill in empty slots as much as possible
       (still_to_save, save_stack, n, save_assigs, save_regs)
          = foldr save (to_save, [], 0, [], []) stack

       -- push any remaining live vars on the stack
       (push_sp, push_assigs, push_regs)
          = foldr push (n, [], []) (ordered (flip (++)) still_to_save)
          where
              push r (n, assigs, regs)
                = (n', assig : assigs, (r,(r,n')) : regs)
                where
                  n' = n + localRegBytes platform r
                  assig = CmmStore (CmmStackSlot Old n')
                                   (CmmReg (CmmLocal r))
                                   NaturallyAligned

       trim_sp
          | not (null push_regs) = push_sp
          | otherwise
          = plusW platform n (- length (takeWhile isEmpty save_stack))

       final_regs = regs1 `addListToUFM` push_regs
                          `addListToUFM` save_regs

   in
  -- XXX should be an assert
   if ( n /= max sp0 ret_off ) then pprPanic "allocate" (ppr n <+> ppr sp0 <+> ppr ret_off) else

   if (trim_sp .&. (platformWordSizeInBytes platform - 1)) /= 0  then pprPanic "allocate2" (ppr trim_sp <+> ppr final_regs <+> ppr push_sp) else

   ( stackmap { sm_regs = final_regs , sm_sp = trim_sp }
   , push_assigs ++ save_assigs )


-- -----------------------------------------------------------------------------
-- Manifesting Sp

-- | Manifest Sp: turn all the CmmStackSlots into CmmLoads from Sp.  The
-- block looks like this:
--
--    middle_pre       -- the middle nodes
--    Sp = Sp + sp_off -- Sp adjustment goes here
--    last             -- the last node
--
-- And we have some extra blocks too (that don't contain Sp adjustments)
--
-- The adjustment for middle_pre will be different from that for
-- middle_post, because the Sp adjustment intervenes.
--
manifestSp
   :: CmmConfig
   -> LabelMap StackMap  -- StackMaps for other blocks
   -> StackMap           -- StackMap for this block
   -> ByteOff            -- Sp on entry to the block
   -> ByteOff            -- SpHigh
   -> CmmNode C O        -- first node
   -> [CmmNode O O]      -- middle
   -> ByteOff            -- sp_off
   -> CmmNode O C        -- last node
   -> [CmmBlock]         -- new blocks
   -> [CmmBlock]         -- final blocks with Sp manifest

manifestSp cfg stackmaps stack0 sp0 sp_high
           first middle_pre sp_off last fixup_blocks
  = final_block : fixup_blocks'
  where
    area_off = getAreaOff stackmaps
    platform = cmmPlatform cfg

    adj_pre_sp, adj_post_sp :: CmmNode e x -> CmmNode e x
    adj_pre_sp  = mapExpDeep (areaToSp platform sp0            sp_high area_off)
    adj_post_sp = mapExpDeep (areaToSp platform (sp0 - sp_off) sp_high area_off)

    final_middle = maybeAddSpAdj cfg sp0 sp_off
                 . blockFromList
                 . map adj_pre_sp
                 . elimStackStores platform stack0 stackmaps area_off
                 $ middle_pre
    final_last    = optStackCheck (adj_post_sp last)

    final_block   = blockJoin first final_middle final_last

    fixup_blocks' = map (mapBlock adj_post_sp) fixup_blocks

getAreaOff :: LabelMap StackMap -> (Area -> StackLoc)
getAreaOff _ Old = 0
getAreaOff stackmaps (Young l) =
  case mapLookup l stackmaps of
    Just sm -> sm_sp sm - sm_args sm
    Nothing -> pprPanic "getAreaOff" (ppr l)


maybeAddSpAdj
  :: CmmConfig -> ByteOff -> ByteOff -> Block CmmNode O O -> Block CmmNode O O
maybeAddSpAdj cfg sp0 sp_off block =
  foldr blockCons (foldl' blockSnoc block adj) (spUnwind cfg sp0)
  where
    platform = cmmPlatform cfg
    adj | sp_off /= 0
        = CmmAssign (spReg platform)
                    (cmmOffset platform (spExpr platform) sp_off)
          : spUnwind cfg (sp0 - sp_off)
        | otherwise = []

-- | Under -g, the unwind pseudo-instruction that documents the Sp level given:
-- at the start of each block, after its reloads ('insertReloadsAsNeeded')
-- and after its Sp adjustment, where there are any.
spUnwind :: CmmConfig -> ByteOff -> [CmmNode O O]
spUnwind cfg sp =
  [ CmmUnwind [(Sp, Just (CmmRegOff (spReg platform)
                                    (sp - platformWordSizeInBytes platform)))]
  | cmmGenStackUnwindInstr cfg ]
  where platform = cmmPlatform cfg

{- Note [SP old/young offsets]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~
Sp(L) is the Sp offset on entry to block L relative to the base of the
OLD area.

SpArgs(L) is the size of the young area for L, i.e. the number of
arguments.

 - in block L, each reference to [old + N] turns into
   [Sp + Sp(L) - N]

 - in block L, each reference to [young(L') + N] turns into
   [Sp + Sp(L) - Sp(L') + SpArgs(L') - N]

 - be careful with the last node of each block: Sp has already been adjusted
   to be Sp + Sp(L) - Sp(L')
-}

areaToSp :: Platform -> ByteOff -> ByteOff -> (Area -> StackLoc) -> CmmExpr -> CmmExpr

areaToSp platform sp_old _sp_hwm area_off (CmmStackSlot area n)
  = cmmOffset platform (spExpr platform) (sp_old - area_off area - n)
    -- Replace (CmmStackSlot area n) with an offset from Sp

areaToSp platform _ sp_hwm _ (CmmLit CmmHighStackMark)
  = mkIntExpr platform (toTargetInt sp_hwm)
    -- Replace CmmHighStackMark with the number of bytes of stack used,
    -- the sp_hwm.   See Note [Stack usage] in GHC.StgToCmm.Heap

areaToSp platform _ _ _ (CmmMachOp (MO_U_Lt _) args)
  | falseStackCheck args
  = zeroExpr platform
areaToSp platform _ _ _ (CmmMachOp (MO_U_Ge _) args)
  | falseStackCheck args
  = mkIntExpr platform 1
    -- Replace a stack-overflow test that cannot fail with a no-op
    -- See Note [Always false stack check]

areaToSp _ _ _ _ other = other

-- | Determine whether a stack check cannot fail.
falseStackCheck :: [CmmExpr] -> Bool
falseStackCheck [ CmmMachOp (MO_Sub _)
                      [ CmmRegOff (CmmGlobal (GlobalRegUse Sp _)) x_off
                      , CmmLit (CmmInt y_lit _)]
                , CmmReg (CmmGlobal (GlobalRegUse SpLim _))]
  = fromIntegral x_off >= y_lit
falseStackCheck _ = False

-- Note [Always false stack check]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- We can optimise stack checks of the form
--
--   if ((Sp + x) - y < SpLim) then .. else ..
--
-- where are non-negative integer byte offsets.  Since we know that
-- SpLim <= Sp (remember the stack grows downwards), this test must
-- yield False if (x >= y), so we can rewrite the comparison to False.
-- Pass 2 drops the blocks that are then not reached.
-- Optimising this away depends on knowing that SpLim <= Sp, so it is
-- really the job of the stack layout algorithm, hence we do it now.
--
-- The control flow optimiser may negate a conditional to increase
-- the likelihood of a fallthrough if the branch is not taken.  But
-- not every conditional is inverted as the control flow optimiser
-- places some requirements on the predecessors of both branch targets.
-- So we better look for the inverted comparison too.

optStackCheck :: CmmNode O C -> CmmNode O C
optStackCheck n = -- Note [Always false stack check]
 case n of
   CmmCondBranch (CmmLit (CmmInt 0 _)) _true false _ -> CmmBranch false
   CmmCondBranch (CmmLit (CmmInt _ _)) true _false _ -> CmmBranch true
   other -> other


-- -----------------------------------------------------------------------------

-- | Eliminate stores of the form
--
--    Sp[area+n] = r
--
-- when we know that r is already in the same slot as Sp[area+n].  We
-- could do this in a later optimisation pass, but that would involve
-- a separate analysis and we already have the information to hand
-- here.  It helps clean up some extra stack stores in common cases.
--
-- Note that we may have to modify the StackMap as we walk through the
-- code using procMiddle, since an assignment to a variable in the
-- StackMap, or a store over its slot, will invalidate its mapping there.
--
elimStackStores :: Platform
                -> StackMap
                -> LabelMap StackMap
                -> (Area -> ByteOff)
                -> [CmmNode O O]
                -> [CmmNode O O]
elimStackStores platform stackmap stackmaps area_off nodes
  = go stackmap nodes
  where
    go _stackmap [] = []
    go stackmap (n:ns)
     = case n of
         CmmStore (CmmStackSlot area m) (CmmReg (CmmLocal r)) _
            | Just (_,off) <- lookupUFM (sm_regs stackmap) r
            , area_off area + m == off
            -> go stackmap ns
         _otherwise
            -> n : go (procMiddle platform stackmaps n stackmap) ns


-- -----------------------------------------------------------------------------
-- Update info tables to include stack liveness


setInfoTableStackMap :: Platform -> LabelMap StackMap -> CmmDecl -> CmmDecl
setInfoTableStackMap platform stackmaps (CmmProc top_info@TopInfo{..} l v g)
  = CmmProc top_info{ info_tbls = mapMapWithKey fix_info info_tbls } l v g
  where
    fix_info lbl info_tbl@CmmInfoTable{ cit_rep = StackRep _ } =
       info_tbl { cit_rep = StackRep (get_liveness lbl) }
    fix_info _ other = other

    get_liveness :: BlockId -> Liveness
    get_liveness lbl
      = case mapLookup lbl stackmaps of
          Nothing -> pprPanic "setInfoTableStackMap" (ppr lbl <+> pdoc platform info_tbls)
          Just sm -> stackMapToLiveness platform sm

setInfoTableStackMap _ _ d = d


stackMapToLiveness :: Platform -> StackMap -> Liveness
stackMapToLiveness platform StackMap{..} =
   reverse $ Array.elems $
        accumArray (\_ x -> x) True (toWords platform sm_ret_off + 1,
                                     toWords platform (sm_sp - sm_args)) live_words
   where
     live_words =  [ (toWords platform off, False)
                   | (r,off) <- nonDetEltsUFM sm_regs
                   , isGcPtrType (localRegType r) ]
                   -- See Note [Unique Determinism and code generation]

-- -----------------------------------------------------------------------------
-- The tagged path into a continuation
-- -----------------------------------------------------------------------------

{- Note [Tagged path skips the reloads]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a diamond (Note [diamond proc point]) the tagged path reaches the
continuation L with every live variable in its register: only the call's return
clobbers them. Yet Pass 2 would have L reload them all on either path. So, where
proc points are not split, L's body moves to a new block L', which the tagged
path jumps to, and L is left as the return point, which reloads what L' takes
in registers and goes on to L'. What L' does not take in registers it reloads
itself, on both paths, so that each of those reloads sinks to its uses as at L.

L' takes in registers

  - the variables stored in the call's block only, which on the tagged path are
    nowhere else: Note [Tagged path skips the stores].

  - on a loop, as in a traversal of evaluated data, the others too, but for
    those live across an inner loop that does not read them (acrossInner). Held
    in a register they crowd the inner loop: vector's spectral, evaluating an
    index each turn of its outer loop, spilled one more value to the C stack and
    reloaded it every turn of the inner loop, which sums a row. An inner loop is
    any cycle without L in the innermost loop that holds L. The way round
    an outer loop that skips that loop, as past an empty row, is none: counted
    as one, it would have what it does not read, the array say, reloaded
    at every element.

    A loop in which every turn passes the return point of a call other than
    an evaluation is a chain of evaluations here, as below: that return point
    would reload in every turn what L' takes in registers, ahead of its uses.

    But where the loop holds more than five diamonds' continuations, only those
    of the others that two of its blocks read, and where it holds more than
    eight, none. A register saves a load at each block that reads the variable
    and costs one at each return point that a call comes back to. So where one
    block reads it, a single evaluation that calls takes back what a turn gains,
    and the more evaluations a turn has, the likelier one of them calls.
    Across still more join points the allocator spills the variables to the
    C stack and shuffles them with xchg (nofib's puzzle, whose go1 loop holds
    over sixteen continuations of fifteen to twenty variables each). And where
    many of the evaluations call after all, for an indirection say, each return
    point reloads them all (nofib's sphere and simple at -O1, with loops
    of fifteen and nine continuations). A cap on the variables instead, which
    puzzle's loops of few continuations reach too, cost vector's quickhull
    11 to 13%.

  - elsewhere, as in a chain of evaluations of thunks, none of the others: L
    would reload them ahead of their uses (megaparsec's skipSomeTill reloaded
    six variables above a heap check, and spilled one of them to the C stack).

What L' takes in registers is live at the tag test, and so possibly at an
earlier proc point, where Pass 2 then reloads it too. On a loop only the call's
path pays for that, but in a chain of evaluations (#3294) every continuation
would reload everything live, were more than the variables stored in the call's
block only taken in registers there.
-}

-- | For a continuation on a loop of at most eight diamonds' continuations,
-- the variables live across a cycle in it that does not read them and, if there
-- are more than five, those that fewer than two blocks of it read: Note [Tagged
-- path skips the reloads]. Given the diamonds' continuations and the loops
-- that pass no return point but these. (Five and eight are arbitrary, and may
-- be revised where a case needs it. Against a bound of five and no variables
-- beyond it, with no bound nofib's puzzle ran 5.6% more instructions at -O1;
-- with sixteen its sphere ran 9.2% more and simple 4.2% more, vector's tridiag
-- 3.8% fewer; with eight knights 6.2% more at -O2, where the variables that two
-- blocks read cost it 1.7%; with four k-nucleotide 2.7% more at -O2; and
-- with none on any loop vector's quickhull 19.6% more at -O1.)
acrossInner :: Platform -> LabelMap CmmLocalLive -> LabelSet -> [[CmmBlock]]
            -> BlockId -> Maybe LRegSet
acrossInner platform liveness conts loops
  = \l -> across l <$> mapLookup l innermost
  where
    -- of the loops that hold a block, loopNest gives the innermost last
    innermost = mapFromList
      [ (entryLabel b, (loop, once))
      | loop <- loops
      , let n  = length (filter ((`setMember` conts) . entryLabel) loop)
            rs = map reads loop
            twice = unionsLRegSet $ zipWith intersectionUniqueSet rs $
                      drop 1 (scanr unionLRegSet emptyLRegSet rs)
            once l | n <= 5    = emptyLRegSet
                   | otherwise = live l `differenceUniqueSet` twice
      , n <= 8
      , b <- loop ]
    reads b = atMiddle platform b mapEmpty
    live = liveOnEntry "acrossInner" liveness
    across l (loop, once) = unionsLRegSet $ once l :
      [ unionsLRegSet (map (live . entryLabel) xs)
          `differenceUniqueSet` unionsLRegSet (map reads xs)
      | xs <- blockCycles (filter ((/= l) . entryLabel) loop) ]

-- | The blocks given and those reached from them by edges the predicate holds
-- of, given the last node of the block each leaves and the block it enters
regionFrom :: (CmmNode O C -> BlockId -> Bool) -> LabelMap CmmBlock
           -> [BlockId] -> LabelSet
regionFrom enter blockmap starts = go (setFromList starts) starts
  where
    go seen [] = seen
    go seen (x : xs) = case mapLookup x blockmap of
      Nothing -> go seen xs
      Just (BlockCC _ _ lst) ->
        let new = [ s | s <- successors lst, not (s `setMember` seen)
                      , enter lst s ]
        in go (foldl' (flip setInsert) seen new) (new ++ xs)

-- | The variables live at the start of a block's middle nodes
atMiddle :: Platform -> CmmBlock -> FactBase LRegSet -> LRegSet
atMiddle platform blk fb =
  let (_, middle, last) = blockSplit blk
      joined = gen_killL platform last $! joinOutFacts liveLatticeL last fb
  in foldNodesBwdOO (gen_killL platform) middle joined

{- Note [Diamond frames keep their depth]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A diamond's frame (Note [diamond proc point]) is set up before the tag test, Sp
moved on both paths. Trimmed to its live variables, as a call's frame is, it
would move Sp whenever two diamonds in a loop differ in depth, on the evaluated
path too: up at one, down at the next. So a diamond's frame keeps the stack's
depth, trimming at most the word its return address takes, and the dead slots
stay as holes.

But the call can evaluate a thunk that leads back to such a frame, and then
each level of the recursion holds the holes (nofib's multiplier, whose gates
evaluate their inputs in frames holding a return address and a hole). So
the frame that the call pushes is trimmed all the same, in a loop with a frame
only where that takes more than half of it or a thunk is likely to lead back
(Note [Frames of loops]). Where proc points are split, and L stays in one block,
it is trimmed before the test, for both paths.

The info table of L then describes the trimmed frame. Each call returning to
L moves Sp up to it, and L moves Sp back down to the depth that the test left
before going on to its body (Note [Tagged path skips the reloads]), split off
L even where it takes no variable in a register. The tagged path, jumping to
the body, moves Sp nowhere. This costs an evaluation that calls two instructions,
hence the rule for a loop with a frame, such as one consuming a list.
-}

-- | The variables that a call needs in a slot on some path from a block, and
-- those that two calls on one path need there, of the calls that the predicate
-- holds of. The blocks are in reverse postorder, and no path goes round a loop:
-- see Note [Tagged path skips the stores].
neededAhead :: Platform -> (CmmNode O C -> Bool) -> LabelMap CmmLocalLive
            -> [CmmBlock] -> BlockId -> (LRegSet, LRegSet)
neededAhead platform counted liveness blocks
  = \l -> mapFindWithDefault none l facts
  where
    none  = (emptyLRegSet, emptyLRegSet)
    -- each block after those that follow it, so that an edge back finds none
    facts = foldr add mapEmpty blocks
    add (BlockCC e mid lst) later = mapInsert (entryLabel e) (one, two) later
      where
        next = [ mapFindWithDefault none l later | l <- successors lst ]
        ones = unionsLRegSet (map fst next)
        !one | counted lst = before $ unionsLRegSet
                 (map (liveOnEntry "neededAhead" liveness) (successors lst))
             | otherwise   = before ones
        !two | counted lst = before ones
             | otherwise   = before (unionsLRegSet (map snd next))
        before out = foldNodesBwdOO kill mid (kill lst out)
    kill :: CmmNode e x -> LRegSet -> LRegSet
    kill n s = foldLocalRegsDefd platform deleteFromLRegSet s n

{- Note [Tagged path skips the stores]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A diamond (Note [diamond proc point]) stores the variables live in its
continuation L before the tag test. But a variable that no two more calls on one
path from L need in a slot, being live in their continuations too, is stored in
the call's block only (but see below). L's body then does not take it to be in
its slot, so that a later call that needs it there stores it on its own path. A
variable that two such calls need is stored before the test, so that they share
the store (#3294's chain of evaluations). Calls on different paths do not count
together, and a heap check's call to the collector not at all: counted so, they
had a fold over a map store what it stored again before the next call. A path
round a loop does not count its calls twice either: a loop without a frame (Note
[Frames of loops]) would store in every turn what it leaves alone, whether or
not the turn calls (nofib's solid).

A variable that L's block does not read, but leaves in its slot for the call
that the block ends in, is stored before the test too. Both paths reach that
call: the tagged one has the store in either place, and the other would have
it twice, as a recursion over a list whose tails are all indirections had at
every element. This goes only for a variable with no slot older than its own but
those of other such variables, so that it has the slot that the call would have
given it. If a variable that dies in L had an older slot, the frame of that call
would keep a hole, a word at each level of a recursion through the call: with
one, containers' foldl' over a line-shaped tree in post-order used a third more
stack.

At most sixteen variables are stored in the call's block only. Were more held
in registers across the test, most would go to the C stack, and that block would
copy them from there (Cabal-syntax's extract evaluates one field of a record
of 47 and uses all the others after it).

Where proc points are split there is no body, and L reads every variable from
its slot on either path: all are stored before the test.
-}

-- -----------------------------------------------------------------------------
-- Pass 2
-- -----------------------------------------------------------------------------

insertReloadsAsNeeded
    :: CmmConfig
    -> ProcPointSet
    -> LabelMap StackMap
    -> LabelMap StackMap  -- split bodies' own reloads
    -> BlockId
    -> [CmmBlock]
    -> UniqDSM CmmGraph
insertReloadsAsNeeded cfg procpoints final_stackmaps bodies entry blocks =
    fst <$>
        rewriteCmmBwd liveLatticeL rewriteCC (ofBlockList entry blocks) mapEmpty
  where
    platform = cmmPlatform cfg

    -- The block's unwind, once more before the reloads if there are any: what
    -- comes before a block's first unwind is under the Sp rule of the block
    -- laid out before it.
    withReloads sm live reloads middle = foldr cons middle (unwind ++ reloads)
      where
        unwind = [ u | u <- spUnwind cfg (sm_sp sm), not (nullLRegSet live) ]
        cons r !b = r `BCons` b

    rewriteCC :: RewriteFun CmmLocalLive
    rewriteCC blk@(BlockCC e_node middle0 x_node) fact_base0 = do
        let entry_label = entryLabel e_node
            stackmap = case mapLookup entry_label final_stackmaps of
                Just sm -> sm
                Nothing -> panic "insertReloadsAsNeeded: rewriteCC: stackmap"

            -- What is live at the start of middle0.
            live_at_middle0 = atMiddle platform blk fact_base0

            -- If this is a procpoint we need to add the reloads, but only if
            -- they're actually live. Furthermore, nothing is live at the entry
            -- to a proc point.
            (middle1, live_with_reloads)
                | entry_label `setMember` procpoints
                = let reloads = insertReloads platform stackmap live_at_middle0
                  in ( withReloads stackmap live_at_middle0 reloads middle0
                     , emptyLRegSet )
                -- A body split off a continuation reloads itself the variables
                -- in their slots on both paths, Note [Tagged path skips the
                -- reloads]
                | Just sm <- mapLookup entry_label bodies
                = let reloads = insertReloads platform sm live_at_middle0
                  in ( withReloads sm live_at_middle0 reloads middle0
                     , filterUniqueSet
                         (\r -> not (r `elemUFM_Directly` sm_regs sm))
                         live_at_middle0 )
                | otherwise
                = (middle0, live_at_middle0)

            -- Final liveness for this block.
            !fact_base2 = mapSingleton entry_label live_with_reloads

        return (BlockCC e_node middle1 x_node, fact_base2)

insertReloads :: Platform -> StackMap -> CmmLocalLive -> [CmmNode O O]
insertReloads platform stackmap live =
     [ CmmAssign (CmmLocal reg)
                 -- This cmmOffset basically corresponds to manifesting
                 -- @CmmStackSlot Old sp_off@, see Note [SP old/young offsets]
                 (CmmLoad (cmmOffset platform (spExpr platform) (sp_off - reg_off))
                          (localRegType reg)
                          NaturallyAligned)
     | (reg, reg_off) <- stackSlotRegs stackmap
     , reg `elemLRegSet` live
     ]
   where
     sp_off = sm_sp stackmap

-- -----------------------------------------------------------------------------
-- Fields loaded again after a call

{- Note [Fields loaded again after a call]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A case alternative loads the fields of its constructor where it starts
(GHC.StgToCmm.DataCon.bindConArgs), and a function closure its free variables
where its code starts (GHC.StgToCmm.Bind). So a field x used only after a call
is loaded before the call and saved across it, beside the constructor's variable
c where c is saved too (#20334). Before stack layout, refetchFields therefore
repeats the load after the call:

     x = I64[c + 7];                      x = I64[c + 7];
     call f() returns to L;       ==>     call f() returns to L;
  L: .. x ..                           L: x = I64[c + 7];
                                          .. x ..

Now x is dead across the call, so layout saves c alone, and sinking drops
the first load if nothing uses it any more and moves the second to its use.

Where x is live, such a load changes nothing:

  * It loads a word from a local of a GC pointer's type, at an offset
    that is no multiple of the word size, and yet from an aligned address
    (readWord8ArrayAsWord#, which loads from a mutable array, promises
    none). Heap objects are aligned to words, so the pointer is tagged,
    and a tagged pointer points to a constructor or a function, which are
    immutable. Hand-written Cmm keeps no such convention, so this is done only
    in Cmm generated from STG (cmmFromStg), and only where sinking runs, without
    which the first load stays.
  * c still points to the object x was loaded from. The code generator gives
    each binder a register, and binders are unique (Note [Cloning
    in CorePrep] in GHC.CoreToStg.Prep). So x is assigned nowhere else, and c
    only by the case expression that binds it, before the alternative that is
    the scope of x, or, being the closure, where the function's code starts.

The rest is about where it pays. If c is reloaded at L too, x costs no more
to load from c than from its slot, but on a path after L that reads only x, c
is one load more. This is done at each proc point where c is live and x would
be reloaded, or at none. Otherwise a loop could load x from c after one call
and save it for the next at every turn (Data.Graph's buildG ran up to 7% more
instructions). If x is also reloaded where c is dead and not saved in its place,
x has to be saved, but only on the way there (in IntSet's union, only on the
paths that recurse). So it is loaded at each proc point where both are live,
also where nothing reads it, if c is reloaded at all of these: loaded at fewer,
it could be saved at every turn of a loop again. A loop that only passes x on
then takes a load a turn for it. Proc points reached only through unlikely
branches, as the continuation of a GC call is, don't count and are left as they
are.

If c is dead at L, it can still be saved in place of x and the other fields, one
store for several (#20333), but only if all of them are live, as c would keep
the others alive. The fields are those loaded in a row from c: an alternative
that uses a field but not every one that is a GC pointer loads one of the unused
ones too, whose register is live nowhere, and sinking drops that load. A
function also keeps alive the CAFs that its code reaches, by its SRT. So the
code after L must reach all of them, too (cafsReachedToo in GHC.Cmm.Info.Build):
in

     \h -> do { mapM_ (hPrint h) big; finish a b }

the closure, saved across the first call in place of a and b, would keep all
of the top-level list big in memory until the call returns.

This is done (inPlace) if it can be at each proc point that would reload one of
the fields and where c is dead, and

  * these are fewer than the fields: c takes one store in place of theirs,
    and one load more at each of these proc points, for a diamond's also
    on the path without the call; and
  * after them, all the fields are live throughout no loop, where c would be
    reloaded at each turn. For a function, no such loop comes before them
    either: there the closure would take a register beside the free variables
    (nofib's spectral-norm ran 5.9% more instructions).
-}

-- | The blocks with fields loaded again after calls, if there are any to load:
-- see Note [Fields loaded again after a call]
refetchFields :: Platform -> ProcPointSet -> (BlockId -> Bool)
              -> LabelMap CmmLocalLive
              -> LabelSet       -- ^ the blocks only unlikely branches lead to
              -> [CmmBlock]     -- ^ the graph's, in reverse postorder
              -> CmmGraph -> Maybe [CmmBlock]
refetchFields platform procpoints cafs_too liveness cold blocks graph
  | null loads = Nothing
  | otherwise  = Just [ foldr load b
                          (mapFindWithDefault [] (entryLabel b) starts)
                      | b <- blocks ]
  where
    entry    = g_entry graph
    blockmap = toBlockMap graph
    load :: CmmNode O O -> CmmBlock -> CmmBlock
    load n (BlockCC e mid x) = BlockCC e (BCons n mid) x

    -- the loads at the start of proc points, in the order of the runs
    starts = mapFromListWith (flip (++)) loads :: LabelMap [CmmNode O O]
    loads = [ (l, [n])
            | (b, c, run) <- runs
            , let in_place = inPlace b c (map fst run)
                  c_live = isLive c
            , (x, n) <- run
            , let pps = reloadedIn x
                  again | all c_live pps || in_place = pps
                        | otherwise = filter (isLive x) (liveIn c)
            , all (\l -> not (c_live l) || c `elemLRegSet` reloads l) again
            , l <- again ]

    -- the fields loaded in a row from one variable, with the block that loads
    -- them, where that variable and one of them are live at likely proc points,
    -- or all of them are, two or more, and at the same ones. The last is tested
    -- at 64 of these, to skip the search for reloads where it is in vain:
    -- inPlace decides
    runs = [ (entryLabel b, c, run)
           | not (nullLRegSet across)
           , b@(BlockCC _ mid _) <- blocks
           , (c, run) <- foldNodesBwdOO fieldLoad mid []
           , let xs = map fst run
           , if c `elemLRegSet` across then any (`elemLRegSet` across) xs
             else xs `lengthAtLeast` 2 && all (`elemLRegSet` across) xs
                  && and [ allLive xs l | l <- take 64 likely
                                        , any (`isLive` l) xs ] ]
    fieldLoad :: CmmNode O O -> [(LocalReg, [(LocalReg, CmmNode O O)])]
              -> [(LocalReg, [(LocalReg, CmmNode O O)])]
    fieldLoad n rs = case n of
      CmmAssign (CmmLocal x) (CmmLoad (CmmRegOff (CmmLocal c) k) ty
                                      NaturallyAligned)
        | typeWidth ty == wordWidth platform, isGcPtrType (localRegType c)
        , k .&. (platformWordSizeInBytes platform - 1) /= 0
        -> case rs of
             (c', run) : rs' | c' == c -> (c, (x, n) : run) : rs'
             _                         -> (c, [(x, n)]) : rs
      _ -> rs
    -- the proc points that not only unlikely branches lead to, but for
    -- the entry, where nothing is live: for a procedure that makes no call,
    -- liveness is not evaluated here
    likely   = [ l | l <- setElems procpoints, l /= entry
                   , not (l `setMember` cold) ]
    across   = unionsLRegSet (map liveAt likely)
    liveAt l = mapFindWithDefault emptyLRegSet l liveness
    isLive x l = x `elemLRegSet` liveAt l
    allLive xs l = all (`isLive` l) xs

    -- the likely proc points where a variable that the fields are loaded from
    -- is live, and those where Pass 2 would reload a field: found once for all
    -- of them, as a search for each would cost the square of the procedure's
    -- length
    liveIn     = pointsIn liveAt [ c | (_, c, _) <- runs ]
    reloadedIn = pointsIn reloads [ x | (_, _, run) <- runs, (x, _) <- run ]
    pointsIn :: (BlockId -> LRegSet) -> [LocalReg] -> LocalReg -> [BlockId]
    pointsIn vars_at vars = lookupWithDefaultUFM (foldr points emptyUFM likely) []
      where points l m = foldrUniqueSet (add l) m
                           (vars_at l `intersectionUniqueSet` asked)
            add l x m = alterUFM_Directly (Just . maybe [l] (l :)) m x
            asked = foldr insertLRegSet emptyLRegSet vars

    -- the variables that Pass 2 would reload at a likely proc point: those that
    -- it or the code after it up to the next ones reads
    reloads l = mapFindWithDefault emptyLRegSet l reload_map
    reload_map = mapFromList [ (l, atMiddle platform b afterReloads)
                             | l <- likely, Just b <- [mapLookup l blockmap] ]
    afterReloads = analyzeCmmBwd liveLatticeL
      (\b facts -> let l = entryLabel b in mapSingleton l $!
         if l `setMember` procpoints then emptyLRegSet
                                     else atMiddle platform b facts)
      graph mapEmpty

    -- whether to save c in place of the fields xs, which block b loads from it,
    -- at each proc point that would reload one of them and where c is dead
    inPlace b c xs
      = compareLength pps xs == LT && all (allLive xs) pps
        && (not is_closure || all cafs_too pps)
        && null (blockCycles [ blk | l <- setElems held
                                   , Just blk <- [mapLookup l blockmap] ])
      where
        pps = filter (not . isLive c)
                     (setElems (setFromList (concatMap reloadedIn xs)))
        held = regionFrom (\_ l -> not (l `setMember` cold) && allLive xs l)
                          blockmap (if is_closure then [b] else pps)
        is_closure = c `elem` closure

    -- the variable of the function's closure
    closure = [ r | Just (BlockCC _ mid _) <- [mapLookup entry blockmap]
                  , CmmAssign (CmmLocal r) (CmmReg (CmmGlobal g))
                      <- blockToList mid
                  , globalRegUse_reg g == node ]

-- -----------------------------------------------------------------------------
-- Lowering safe foreign calls

{-
Note [Lower safe foreign calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We start with

   Sp[young(L1)] = L1
 ,-----------------------
 | r1 = foo(x,y,z) returns to L1
 '-----------------------
 L1:
   R1 = r1 -- copyIn, inserted by mkSafeCall
   ...

the stack layout algorithm will arrange to save and reload everything
live across the call.  Our job now is to expand the call so we get

   Sp[young(L1)] = L1
 ,-----------------------
 | SAVE_THREAD_STATE()
 | token = suspendThread(BaseReg, interruptible)
 | r = foo(x,y,z)
 | BaseReg = resumeThread(token)
 | LOAD_THREAD_STATE()
 | R1 = r  -- copyOut
 | jump Sp[0]
 '-----------------------
 L1:
   r = R1 -- copyIn, inserted by mkSafeCall
   ...

Note the copyOut, which saves the results in the places that L1 is
expecting them (see Note [safe foreign call convention]). Note also
that safe foreign call is replace by an unsafe one in the Cmm graph.
-}

lowerSafeForeignCall :: Profile -> CmmBlock -> UniqDSM CmmBlock
lowerSafeForeignCall profile block
  | (entry@(CmmEntry _ tscp), middle, CmmForeignCall { .. }) <- blockSplit block
  = do
    let platform = profilePlatform profile
    -- Both 'id' and 'new_base' are KindNonPtr because they're
    -- RTS-only objects and are not subject to garbage collection
    id <- newTemp (bWord platform)
    new_base <- newTemp (cmmRegType $ baseReg platform)
    let (caller_save, caller_load) = callerSaveVolatileRegs platform
    save_state_code <- saveThreadState profile
    load_state_code <- loadThreadState profile
    let suspend = save_state_code  <*>
                  caller_save <*>
                  mkMiddle (callSuspendThread platform id intrbl)
        midCall = mkUnsafeCall tgt res args
        resume  = mkMiddle (callResumeThread new_base id) <*>
                  -- Assign the result to BaseReg: we
                  -- might now have a different Capability!
                  mkAssign (baseReg platform) (CmmReg (CmmLocal new_base)) <*>
                  caller_load <*>
                  load_state_code

        (_, regs, copyout) =
             copyOutOflow profile NativeReturn Jump (Young succ)
                            (map (CmmReg . CmmLocal) res)
                            ret_off []

        -- NB. after resumeThread returns, the top-of-stack probably contains
        -- the stack frame for succ, but it might not: if the current thread
        -- received an exception during the call, then the stack might be
        -- different.  Hence we continue by jumping to the top stack frame,
        -- not by jumping to succ.
        jump = CmmCall { cml_target    = entryCode platform $
                                         cmmLoadBWord platform (spExpr platform)
                       , cml_cont      = Just succ
                       , cml_args_regs = regs
                       , cml_args      = widthInBytes (wordWidth platform)
                       , cml_ret_args  = ret_args
                       , cml_ret_off   = ret_off }

    graph' <- lgraphOfAGraph ( suspend <*>
                               midCall <*>
                               resume  <*>
                               copyout <*>
                               mkLast jump, tscp)

    case toBlockList (removeDetermGraph graph') of
      [one] -> let (_, middle', last) = blockSplit one
               in return (blockJoin entry (middle `blockAppend` middle') last)
      _ -> panic "lowerSafeForeignCall0"

  -- Block doesn't end in a safe foreign call:
  | otherwise = return block


callSuspendThread :: Platform -> LocalReg -> Bool -> CmmNode O O
callSuspendThread platform id intrbl =
  CmmUnsafeForeignCall (PrimTarget MO_SuspendThread)
       [id] [baseExpr platform, mkIntExpr platform (toTargetInt (fromEnum intrbl))]

callResumeThread :: LocalReg -> LocalReg -> CmmNode O O
callResumeThread new_base id =
  CmmUnsafeForeignCall (PrimTarget MO_ResumeThread)
       [new_base] [CmmReg (CmmLocal id)]

-- -----------------------------------------------------------------------------

plusW :: Platform -> ByteOff -> WordOff -> ByteOff
plusW platform b w = b + w * platformWordSizeInBytes platform

data StackSlot = Occupied | Empty
     -- Occupied: a return address or part of an update frame

instance Outputable StackSlot where
  ppr Occupied = text "XXX"
  ppr Empty    = text "---"

dropEmpty :: WordOff -> [StackSlot] -> Maybe [StackSlot]
dropEmpty 0 ss           = Just ss
dropEmpty n (Empty : ss) = dropEmpty (n-1) ss
dropEmpty _ _            = Nothing

isEmpty :: StackSlot -> Bool
isEmpty Empty = True
isEmpty _ = False

localRegBytes :: Platform -> LocalReg -> ByteOff
localRegBytes platform r
    = roundUpToWords platform (widthInBytes (typeWidth (localRegType r)))

localRegWords :: Platform -> LocalReg -> WordOff
localRegWords platform = toWords platform . localRegBytes platform

toWords :: Platform -> ByteOff -> WordOff
toWords platform x = x `quot` platformWordSizeInBytes platform


stackSlotRegs :: StackMap -> [(LocalReg, StackLoc)]
stackSlotRegs sm = nonDetEltsUFM (sm_regs sm)
  -- See Note [Unique Determinism and code generation]
