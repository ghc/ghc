--
-- Copyright (c) 2018 Andreas Klebinger
--

module GHC.CmmToAsm.CFG
    ( staticPredCfg, Estimate(..), BlockFreqs, pprEdgeWeights )
where

import GHC.Prelude

import GHC.Cmm.BlockId
import GHC.Cmm as Cmm
import GHC.Cmm.Dataflow.Label
import GHC.Cmm.Dataflow.Block
import qualified GHC.Cmm.Dataflow.Graph as G
import GHC.Data.Maybe

import qualified Data.IntMap.Strict as IM
import qualified GHC.Data.Word64Map.Strict as WM
import Data.Array.Unboxed (UArray)

import GHC.Utils.Outputable
import GHC.Utils.Panic
-- DEBUGGING ONLY
--import GHC.Cmm.DebugBlock
--import GHC.Data.OrdList
--import GHC.Cmm.DebugBlock.Trace

import Data.List (sort)
import Data.STRef.Strict
import Control.Monad.ST

import Data.Array.MArray
import Data.Array.ST
import Data.Array.IArray
import Data.Array.Unsafe (unsafeFreeze)
import Data.Array.Base (unsafeRead, unsafeWrite, unsafeAt)

import Control.Monad

type Prob = Double

-- | Whether a branch on the condition is a heap or stack check. fixStgRegisters
-- has made every global register without a machine register a load off BaseReg:
-- HpLim, but CurrentTSO and CurrentNursery too, whose tests count as checks.
isHeapOrStackCheck :: CmmExpr -> Bool
isHeapOrStackCheck =
  foldRegsUsed (panic "GHC.CmmToAsm.CFG.isHeapOrStackCheck: foldRegsUsed")
               (\b r -> b || r == SpLim || r == BaseReg) False

-- | The edges of an estimate, in the format of dot.
pprEdgeWeights :: Estimate -> SDoc
pprEdgeWeights estimate =
    text "digraph {\n" <> hcat (map printEdge edges) <>
        hcat [ text "\t" <> ppr node <> text ";\n"
             | node <- mapKeys blocks, not (setMember node ends) ] <>
    text "}\n"
  where
    blocks = toBlockMap (cfg estimate)
    edges = sort [ (weight, from, to)
                 | (from, block) <- mapToList blocks
                 , to <- setElems (setFromList (G.successors block))
                 , Just weight <- [edgeFreq estimate from to] ]
    ends = setFromList (concat [ [from, to] | (_, from, to) <- edges ])
    printEdge (weight, from, to)
      = text "\t" <> ppr from <+> text "->" <+> ppr to <>
        text "[label=\"" <> doublePrec 5 weight <> text "\",weight=\"" <>
        doublePrec 5 weight <> text "\"];\n"

-- | How likely control is to take each edge out of a block, by the block alone,
-- and whether Cmm states so, having annotated the branch.
branches :: CmmBlock -> (Bool, LabelMap Prob)
branches block = case lastNode block of
    CmmCondBranch cond t f (Just l) ->
      (True, sides t f (if l then likely else 1 - likely))
      where
        -- a heap or stack check never fails
        likely = if isHeapOrStackCheck cond then 1 else pred_LEH
    CmmCondBranch cond t f Nothing -> (False, sides t f (ohPredicts cond))
    _ -> (False, mapFromList [ (to, 1) | to <- G.successors block ])
  where
    sides t f p = mapFromList [(f, 1 - p), (t, p)]

-- | How likely a branch's condition is to hold, by what it compares. Comparing
-- to a constant is unlikely to be equal. Of the inequalities only one with zero
-- is predicted, which no case on a tag makes (Note [Static prediction of tag
-- tests]), and none of bits under a mask, such as an evaluation test,
-- (x & 7) != 0: predicting those cost nofib 0.28% more instructions at -O2.
ohPredicts :: CmmExpr -> Prob
ohPredicts cond = case cond of
  CmmMachOp MO_Eq{} args | any isLit args     -> 0.3
  CmmMachOp MO_Ne{} [CmmMachOp MO_And{} _, _] -> 0.5
  CmmMachOp MO_Ne{} [_, CmmLit (CmmInt 0 _)]  -> 0.7
  _                                           -> 0.5

-- | What 'staticPredCfg' finds out about the graph of a procedure.
data Estimate = Estimate
  { cfg       :: !CmmGraph
  , blockFreq :: !(BlockId -> Double)
    -- ^ how many times a block runs each time the procedure does, 0 for a block
    -- that is not in the graph
  , edgeFreq  :: !(BlockId -> BlockId -> Maybe Double)
    -- ^ how many times control goes from a block straight to another then,
    -- where there is an edge
  }

-- | 'blockFreq', or Nothing without static prediction.
type BlockFreqs = Maybe (BlockId -> Double)

-- | A block in the search of 'staticPredCfg'.
data Visit
  = New
  | OnPath !Int
    -- ^ on the search's path from the entry block, with its number in the order
    -- in which the search meets the blocks
  | Done
      !Int              -- ^ left by the search: its index
      !(IM.IntMap Prob)
      -- ^ for heads of loops around it, by their numbers: how likely control is
      -- to go back to each before it goes back to another or comes here again
      !Double           -- ^ how often it runs each time it is entered but by
                        -- a back edge
      !(LabelMap Edge)  -- ^ its edges

-- | An edge: its target, 'OnPath' for a back edge, and how likely control is
-- to take it, at first by the source alone ('branches').
data Edge = Edge !Visit !Prob

-- | Static prediction: Note [Static Branch Prediction].
--
-- This is the algorithm of "Static Branch Prediction and Program Profile
-- Analysis" by Y Wu, JR Larus, in two passes over the blocks. The first is
-- a depth-first search from the entry, where an edge to a block on the search's
-- path is a back edge. It leaves a block after the blocks that the other edges
-- lead to, and then predicts the block's branch and finds how likely each
-- loop's head is to run again before the loop is left: an inner loop's before
-- an outer's. The second pass, in reverse post order, adds up the frequencies.
{-# SCC staticPredCfg #-}
staticPredCfg :: CmmGraph -> Estimate
staticPredCfg graph = runST $ do
    let root = g_entry graph
    blocks <- newArray (0, n - 1) New :: ST s (STArray s Int Visit)
    -- how many blocks the search has met, and, by number, which it has left
    met <- newSTRef 0
    left <- newArray (0, n - 1) False :: ST s (STUArray s Int Bool)
    order <- newSTRef []
    let visit b = do
          let !i = at b
          massertPpr (i >= 0) (ppr b)
          found <- unsafeRead blocks i
          case found of
            New -> do
              !k <- readSTRef met
              writeSTRef met (k + 1)
              unsafeWrite blocks i (OnPath k)
              let (stated, LM outs) =
                    branches (expectJust (mapLookup b graphBlocks))
                  follow to p = (`Edge` p) <$> visit (mkHooplLabel to)
              ps <- predictBranch stated . LM <$> WM.traverseWithKey follow outs
              let -- how likely each head, this block too, is to be the next one
                  -- that control goes back to
                  !back = mapFoldl add IM.empty ps
                  add hs (Edge to p) = case to of
                    OnPath h      -> IM.insertWith (+) h p hs
                    Done _ ls r _ -> IM.foldlWithKey'
                      (\ks h q -> IM.insertWith (+) h (p * r * q) ks) hs ls
                    New           -> hs
                  -- One that control all but never goes back to before an inner
                  -- one is left out, for the size of the maps in a deep nest:
                  -- a loop far enough out counts as none.
                  !around = IM.filter (> 1e-20) (IM.delete k back)
                  -- The paper uses 1 - epsilon for the limit, but this works:
                  -- it bounds how large the frequencies in a loop can grow.
                  !again = min (1 - 1/512) (IM.findWithDefault 0 k back)
                  !done = Done i around (1 / (1 - again)) ps
              unsafeWrite blocks i done
              unsafeWrite left k True
              done <$ modifySTRef order (done :)
            Done j ls r ps
              | not (IM.null ls) -> (\hs -> Done j hs r ps) <$> onPath ls
            _ -> return found
        -- Leaves out the heads that the search has left: each is that of an
        -- irreducible region, entered elsewhere, and not around the edge's
        -- source. They are the inner ones, all being on one way from the entry.
        onPath ls = case IM.lookupMax ls of
          Just (h, _) -> do
            gone <- unsafeRead left h
            if gone then onPath (IM.deleteMax ls) else return ls
          Nothing -> return ls
    _ <- visit root
    reached <- readSTRef order

    -- how often each block runs, and before its turn what the edges into it but
    -- the back edges bring in
    runs <- newArray (0, n - 1) 0 :: ST s (STUArray s Int Double)
    unsafeWrite runs (at root) 1
    forM_ [ (i, r, ps) | Done i _ r (LM ps) <- reached ] $ \(i, r, ps) -> do
      f <- (r *) <$> unsafeRead runs i
      unsafeWrite runs i f
      let flow _ (Edge (Done j _ _ _) p) = do
            x <- unsafeRead runs j
            unsafeWrite runs j (x + f * p)
          flow _ _ = return ()
      WM.traverseWithKey_ flow ps

    visits <- unsafeFreeze blocks
    (freqs :: UArray Int Double) <- unsafeFreeze runs
    let freq b = if i >= 0 then unsafeAt freqs i else 0
          where !i = at b
        taken from to
          | i >= 0
          , Done _ _ _ ps <- unsafeAt (visits :: Array Int Visit) i
          , Just (Edge _ p) <- mapLookup to ps = Just (unsafeAt freqs i * p)
          | otherwise = Nothing
          where !i = at from
    return (Estimate graph freq taken)
  where
    graphBlocks@(LM bm) = toBlockMap graph
    -- each block's index in the arrays
    n = mapSize graphBlocks
    indices = snd (WM.mapAccum (\i _ -> let !j = i + 1 in (j, i)) 0 bm)
    at b = WM.findWithDefault (-1) (lblToUnique b) indices

{- Note [Static Branch Prediction]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The work here has been based on the paper
"Static Branch Prediction and Program Profile Analysis" by Y Wu, JR Larus.

The primary differences are that the likely annotation of a branch in Cmm
supersedes the heuristics, and that a heap or stack check with one is taken
never to fail: the way through the garbage collector and back looks like a loop
in the control flow graph, but is seldom taken.

Do NOT rely solely on nofib results for benchmarking this. I recommend at least
comparing megaparsec and container benchmarks. Nofib does not seem to have
many instances of "loopy" Cmm where these make a difference.

TODO:
* Of the paper's heuristics only those on back edges (pred_LBH), loop exits
  (pred_LEH) and comparisons (ohPredicts) are implemented.
* If we turn the likelihood on if/else branches into a probability
  instead of true/false we could implement this as a Cmm pass.
  + potential to use this information in CmmPasses.
  - Requires refactoring of all the code relying on the binary nature of likelihood.
-}

{- Note [Static prediction of tag tests]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A case on a constructor's tag compares it with the tags of the alternatives,
which follow the order in which the type declares its constructors
(Note [Constructor tag allocation] in GHC.Core.TyCon), so which side is likely
depends on the type, which the CFG does not record, and ohPredicts should not
predict it. A tag in a register looks like any other number there, but no such
case compares it with zero: the tags of pointers and of unboxed sums count from
one, and the tag in an info table, which counts from zero, is compared only for
constructors that the pointer's tag does not tell apart (Note [Tagging big
families] in GHC.StgToCmm.Expr). GHC.Cmm.Switch.Implement spells these tests as
inequalities, so ohPredicts predicts only an inequality with zero.

BUG TODO: the control-flow optimisation may turn such a test into an equality
(Note [Invert Cmm conditionals] in GHC.Cmm.ContFlowOpt), whose equal side
ohPredicts calls unlikely. That is wrong for the step down a tree of Data.Map
or Data.Set, whose types declare Bin first. It costs only speed, under
-fcmm-static-pred. Mending it needs the constructors' numbers of arguments, or
which one recurses, carried down to the CFG, which takes many changes.
-}

{- Note [Frequencies before register allocation]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Static prediction (staticPredCfg) estimates block frequencies only under
-fcmm-static-pred, before register allocation. allocateBlocks in
GHC.CmmToAsm.Reg.Linear orders the blocks by the estimate, readsAhead there
weighs the jump targets of a block by it, and layout places the blocks by it.
The rest of the code that depends on how often a block runs, at -O0 all of it,
uses stand-ins. Once the estimate is computed in a Cmm pass, as Note [Static
Branch Prediction] proposes, these could use it instead:

 * GHC.Cmm.LayoutStack's unlikelyOnlyBlocks finds the blocks behind unlikely
   branches alone.

 * The estimate's loops would give allocateBlocks a better order than the SCCs.

 * pushedOut in GHC.CmmToAsm.Reg.Linear takes a block in a cyclic SCC to run
   more often than any outside.

 * Where several blocks give a vreg different destinations, rc_later in
   GHC.CmmToAsm.Reg.Linear.Base has them in the order of the SCCs; an order by
   the allocator's estimate moved benchmarks both ways.

 * regClobbers in GHC.CmmToAsm.Reg.Linear counts every write, those in the
   blocks that follow a failed heap or stack check too; counting a write only
   where its block's estimate is at least half that of the block allocating
   the vreg cost more instructions than it saved.
-}

-- | Loop exit heuristic.
-- The chance to stay in a loop rather than leave it; LLVM has 31/32. It is this
-- high so that each of several jumps back, which share the loop's repeats, still
-- outweighs the loop's entry: block layout then lets one of them fall through
-- into the head, and its iterations take a jump fewer.
pred_LEH :: Fractional a => a
pred_LEH = 0.97

-- | The edges out of a block with their probabilities, given whether Cmm states
-- those that they have. See Note [Static Branch Prediction]
predictBranch :: Bool -> LabelMap Edge -> LabelMap Edge
predictBranch stated outs
  | mapSize outs < 2 = mapMap (\(Edge v _) -> Edge v 1) outs
  | stated = outs
  | !total <- mapFoldl (\p e -> p + part e) 0 outs
  = mapMap (\e@(Edge v _) -> Edge v (part e / total)) outs
  where
    part (Edge v w)
      -- The back edges have pred_LBH between them, superseding every other
      -- heuristic.
      | backs > 0 = case v of OnPath _ -> pred_LBH / backs
                              _        -> (1 - pred_LBH) / (size - backs)
      -- An edge exits a loop where another of the block stays in a deeper one.
      | innermost v < deepest = w * (1 - pred_LEH)
      | otherwise = w * pred_LEH

    size = fromIntegral (mapSize outs)
    backs = fromIntegral (length [ () | Edge (OnPath _) _ <- mapElems outs ])
    -- Chance that loops are taken.
    pred_LBH = 0.875

    deepest = mapFoldl (\m (Edge v _) -> max m (innermost v)) Nothing outs
    -- the innermost loop's head around a target, itself left out
    innermost (Done _ ls _ _) = fst <$> IM.lookupMax ls
    innermost _               = Nothing
