{-# LANGUAGE TypeFamilies #-}

--
-- Copyright (c) 2018 Andreas Klebinger
--

module GHC.CmmToAsm.BlockLayout
    ( sequenceTop, splitBlocks, jumpWeights )
where

import GHC.Prelude

import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.CFG
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Config

import GHC.Cmm
import GHC.Cmm.BlockId
import GHC.Cmm.Dataflow.Block (lastNode)
import GHC.Cmm.Dataflow.Label

import GHC.Data.Maybe

import GHC.Utils.Misc

import Data.List (sortBy)
import Data.Ord (comparing)
import Control.Monad (mfilter)
import GHC.Types.Unique.DSM (UniqDSM)

{-
  Note [CFG based code layout]
  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  The major steps in placing blocks are as follow:
  * Estimate how often each edge of the Cmm's control flow graph is taken each
    time the procedure runs (`staticPredCfg`).
  * After we convert Cmm to Asm, tell by it how often the last two jumps of each
    block are taken (`jumpWeights`).
  * Feed these weights into `sequenceTop` in this module, which orders the
    blocks (Note [Chain based CFG serialization]), drops the jumps to the block
    that comes next, and copies short blocks, loop heads above all, over other
    jumps to them (Note [Copying small blocks]).

  Without static prediction all jumps weigh the same.


  Note [Chain based CFG serialization]
  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  For additional information also look at
  https://gitlab.haskell.org/ghc/ghc/wikis/commentary/compiler/code-layout

  A jump can go where its target is placed after it: a block's last jump, and
  the conditional one before it where the backend can swap the two (swapJumps).
  It has to stay where the target has an info table or is the procedure's first
  block.

  For example consider this example:

  A:  ...
      jmp cond D (weak successor)
      jmp B
  B:  ...
      jmp C
  C:  ...
      jmp X
  D:  ...
      jmp B (weak successor)

  We determine a block layout by building up chunks (calling them chains) of
  possible control flows for which blocks will be placed sequentially.

  Eg for our example we might end up with two chains like:
  [A->B->C->X],[D]. Blocks inside chains will always be placed sequentially.

  At first each block is a chain. We then go over the jumps that can go, those
  taken most often first, and join the chain that the jump's block ends and
  the one that its target starts, if they are two. If two jumps compete for
  the same target block, the one taken more often wins, resulting in fewer
  instructions being executed; where they weigh the same, as all do without
  static prediction, that of a block that ends in one jump, then one that goes
  back in the list we are given, as that at a loop's end (#27799), or else that
  of the block that comes first there.

  The chains come in the order of their first blocks in that list, which has the
  order of register allocation.

  -}


{- Note [Copying small blocks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Of the jumps to a block, layout can let one fall through. Where a block's last
jump stays, endBlocks puts a copy of the block it goes to in its place, if that
is short for how often the jump is taken. Most is gained at a loop's head:
layout lets a back edge fall into it, as a rule (pred_LEH in GHC.CmmToAsm.CFG),
and makes the others jump, the loop's entry once a run, every other back edge
once an iteration. At the loop's entry a copy of the head saves the jump into
the loop, and at the source of a back edge it rotates the loop for that edge. No
path executes more instructions than it would without the copies: the copy's
branches stand for the jump and for the block's own.

A copy's last jump can give way to a copy in turn, as that of a loop's head to
one of the loop's exit, and is taken to weigh as much as that of the block
copied. The copies at the end of one block have together at most maxCopied
instructions. Those in the place of a jump taken w times each time the procedure
runs have at most about 16 * w, so that the code does not grow for jumps that
seldom run: with 10 in place of 16 megaparsec's choice ran 0.6% more
instructions, on GHC 10.1.20261219. Three are copied even so, as a jump that
runs often can be predicted to be rare: with 0 in place of 3 megaparsec's
reachOffsetNoLine ran 1.15% more. Nothing is copied over a jump that by the
prediction never runs, as one that only a failed heap or stack check leads to.

A block that jumps to another ends with the registers and the stack that the
other starts with, so the copies need no register allocation.
-}

-- | The most instructions that the copies at the end of a block have, counted
-- before their last jumps go: as many as the heads of the loops of (^)
-- (GHC.Real's powImpl), without whose copies nofib's x2n1 ran 0.86% more
-- instructions, on GHC 10.1.20261107.
maxCopied :: Double
maxCopied = 10

-- | The blocks short enough to be copied over a jump to them, each with its
-- number of instructions. Note [Copying small blocks]
copiedBlocks :: Instruction instr
             => [NatBasicBlock instr] -> LabelMap (Double, [instr])
copiedBlocks blocks = mapFromList
  [ (lbl, (size, ins))
  | BasicBlock lbl ins <- blocks
  , let !size = fromIntegral (count (not . isMetaInstr) ins)
  , size <= maxCopied ]

-- | The blocks, given in a list and by their labels, chain after chain, in the
-- order of the chains' first blocks. The target of an edge comes right after
-- its source where no edge before it in the list took one of the two places
-- and no cycle closes. See Note [Chain based CFG serialization]
chainsAlong :: [(BlockId, BlockId)] -> LabelMap (GenBasicBlock i)
            -> [GenBasicBlock i] -> [GenBasicBlock i]
chainsAlong edges byLabel blocks =
    concat [ chain block
           | block <- blocks, not (setMember (blockId block) placed) ]
  where
    chain block = block
                : maybe [] (chain . target) (mapLookup (blockId block) next)
    target label = expectJust (mapLookup label byLabel)
    -- the block after each, the blocks that come after one, and of each chain
    -- of two or more the last block by its first and the first by its last
    (next, placed, _) = foldl' join (mapEmpty, setEmpty, mapEmpty) edges
    join acc@(!after, !taken, !ends) (from, to)
      | mapMember from after || setMember to taken || first == to = acc
      | otherwise = ( mapInsert from to after
                    , setInsert to taken
                    , mapInsert first end (mapInsert end first ends) )
      where
        first = mapFindWithDefault from from ends
        end = mapFindWithDefault to to ends

-- | The blocks, the first one first, placed for the jumps that can go then,
-- those taken most often first. See Note [Chain based CFG serialization]
sequenceBlocks :: Instruction instr
               => LabelMap a -- ^ Keys indicate an info table on the block.
               -> (BlockId -> (Double, Double)) -- ^ 'jumpWeights'
               -> [NatBasicBlock instr] -> [NatBasicBlock instr]
sequenceBlocks _    _     [] = []
sequenceBlocks info taken blocks@(BasicBlock entry _ : _) =
    chainsAlong edges byLabel blocks
  where
    edges = map snd (sortBy (comparing fst) (back ++ ahead))
    -- the jumps that go back and those that go ahead, with how seldom each is
    -- taken
    (byLabel, back, ahead) = foldr jumps (mapEmpty, [], []) blocks
    jumps block@(BasicBlock from ins) (!after, backs, aheads) =
        foldr jump (mapInsert from block after, backs, aheads) $
        lastJumps from ins
      where
        jump (often, to) acc@(labels, !bs, !as)
          | to == entry || mapMember to info = acc
          | mapMember to after = (labels, bs, edge : as)
          | otherwise          = (labels, edge : bs, as)
          where !cold = negate often
                !edge = (cold, (from, to))
    -- Where a block ends in two jumps, one stays. So the jump of a block that
    -- ends in one comes first where it is taken as often (#18053).
    lastJumps from ins = case swapJumps ins of
      Just (t1, t2, _) -> [ (0.96875 * w2, t2), (0.96875 * w1, t1) ]
      Nothing          -> [ (w2, to) | Just to <- [lastTarget ins] ]
      where (w1, w2) = taken from

-- | The pieces into which instruction selection split blocks of the Cmm, but
-- the first one of each, which has the label of its block: the block, the piece
-- before, the piece. They stand one after another. So PowerPC64's entry block,
-- which can have a new label, is a piece of the entry.
splitBlocks :: Estimate -> [NatCmmDecl statics instr]
            -> [(BlockId, BlockId, BlockId)]
splitBlocks estimate tops = concat
  [ go entry entry blocks
  | let entry = g_entry (cfg estimate)
  , CmmProc _ _ _ (ListGraph blocks) <- tops ]
  where
    go _ _ [] = []
    go node before (BasicBlock b _ : rest)
      | mapMember b (toBlockMap (cfg estimate)) = go b b rest
      | otherwise = (node, before, b) : go node b rest

-- | How often the jump before the last one and the last one of a block of the
-- code are taken, by the estimate: every backend ends a conditional branch in
-- the jump to its false side. Register allocation and the shortcuts change
-- where a jump goes, but not which it is of its block, unless spill slots
-- beyond the preallocated ones split it. The last piece of a block that
-- instruction selection split has the jumps of the block. The others end in a
-- jump to another piece, and each counts for half the one before it, so that
-- of two ways that meet the first is taken for the likelier (genWordToFloat in
-- GHC.CmmToAsm.X86.CodeGen).
jumpWeights :: Estimate
            -> [(BlockId, BlockId, BlockId)] -- ^ 'splitBlocks'
            -> BlockId -> (Double, Double)
jumpWeights estimate split =
    \b -> fromMaybe (jumps b) (mapLookup b pieces)
  where
    jumps b = case lastNode <$> mapLookup b (toBlockMap (cfg estimate)) of
      Just (CmmCondBranch _ true false _) -> (weight true, weight false)
        where weight to = fromMaybe 0 (edgeFreq estimate b to)
      Just _  -> (0, blockFreq estimate b)
      Nothing -> (1, 1)
    !pieces = fst (foldl' piece (mapEmpty, 0) split)
    piece (!weights, !often) (node, before, b) =
      (mapInsert before (0, w) (mapInsert b (jumps node) weights), w)
      where !w | before == node = blockFreq estimate node
               | otherwise      = often / 2

-- | The block to which the last instruction jumps, if it can go where control
-- falls through to that block.
lastTarget :: Instruction instr => [instr] -> Maybe BlockId
lastTarget ins
  | Just jump <- lastMaybe ins, [to] <- jumpDestsOfInstr jump = Just to
  | otherwise = Nothing

{-# SCC endBlocks #-}
-- | End each block as the blocks placed after it call for. Its last jump goes
-- where control falls through to the target. Two last jumps @jcc t1; jmp t2@
-- reach t1 by one jump and t2 by two, so they become @jncc t2@ where control
-- falls through to t1, and @jncc t2; jmp t1@ where t2 is the likelier target.
-- A last jump that stays gives way to the copy of a short block
-- (Note [Copying small blocks]).
endBlocks :: Instruction instr
          => LabelMap a -- ^ Keys indicate an info table on the block.
          -> (BlockId -> (Double, Double)) -- ^ 'jumpWeights'
          -> LabelMap (Double, [instr]) -- ^ 'copiedBlocks'
          -> [NatBasicBlock instr] -> [NatBasicBlock instr]
endBlocks info taken copies blocks = go blocks
  where
    go [] = []
    go (BasicBlock lbl ins0 : todo) = BasicBlock lbl ins1 : done
      where
        !done = go todo
        !ins1 = end maxCopied copies lbl ins0

        -- the instructions of the given block, or their copy, with copies
        -- of the short blocks at their end that have at most room instructions
        end room short from ins
          | Just rest <- withoutLast ins = rest
          | Just (t1, t2, swapped) <- swapJumps ins
          = case withoutLast swapped of
              Just rest -> rest
              Nothing | (w2, near t2) > (w1, near t1) -> stay w1 swapped
              _         -> stay w2 ins
          | otherwise = stay w2 ins
          where
            (w1, w2) = taken from
            -- given how often the last jump is taken
            stay w code
              | w > 0, Just to <- lastTarget code
              , Just (size, copied) <- mapLookup to short
              -- the half is for the rounding of weights
              , let left = min room (max 3 (16.5 * w)) - size
              , left >= 0
              -- no block twice, for the labels of its unwinding rules
              -- (copyInstr)
              = dropTail 1 code ++
                end left (mapDelete to short) to (map (copyInstr lbl) copied)
              | otherwise = code
            -- Of two that weigh the same, the one that stands before the block,
            -- or is it, the nearer of two: the edges of a loop's last branch
            -- can weigh the same, as all do without static prediction, and
            -- the loop goes on by that target (#27799).
            near to = mfilter ((<= place lbl) . Just) (place to)

        withoutLast ins
          | Just to <- lastTarget ins, fallsInto to done = Just (dropTail 1 ins)
          | otherwise = Nothing

    -- Control falls through a block left without code, such as a lone jump
    -- to the block after it. isMetaInstr holds of AArch64's, RV64's and LA64's
    -- PUSH_STACK_FRAME and POP_STACK_FRAME, which emit code, but their block
    -- has a call too.
    fallsInto to (BasicBlock next ins : rest) =
      not (mapMember next info) &&
      (to == next || all isMetaInstr ins && fallsInto to rest)
    fallsInto _ [] = False

    place lbl = mapLookup lbl places
    places = mapFromList $ zip (map blockId blocks) [0 :: Int ..]


-- -----------------------------------------------------------------------------
-- Sequencing the basic blocks

-- Cmm BasicBlocks are self-contained entities: they always end in a
-- jump, either non-local or to another basic block in the same proc.
-- In this phase, we place the basic blocks in a sequence and leave out or
-- replace the jumps that it makes needless: Note [CFG based code layout].

sequenceTop
    :: Instruction instr
    => NcgImpl statics instr
    -> (BlockId -> (Double, Double))
       -- ^ 'jumpWeights', with those of the allocator's fixup blocks
    -> NatCmmDecl statics instr -- ^ Function to serialize
    -> UniqDSM (NatCmmDecl statics instr)

sequenceTop _       _     top@(CmmData _ _) = pure top
sequenceTop ncgImpl taken (CmmProc info lbl live (ListGraph blocks)) = do
    let config = ncgConfig ncgImpl
        copies | ncgCopySmallBlocks config = copiedBlocks blocks
               | otherwise = mapEmpty

    far_blocks <- ncgMakeFarBranches ncgImpl (ncgPlatform config) info $
                  endBlocks info taken copies $
                  {-# SCC layoutBlocks #-} sequenceBlocks info taken blocks
    pure $ CmmProc info lbl live $ ListGraph far_blocks
