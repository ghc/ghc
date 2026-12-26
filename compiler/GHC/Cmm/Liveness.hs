module GHC.Cmm.Liveness
    ( CmmLocalLive
    , cmmLocalLivenessL
    , cmmGlobalLiveness
    , liveLatticeL
    , gen_killL
    )
where

import GHC.Prelude

import GHC.Platform
import GHC.Cmm.BlockId
import GHC.Cmm
import GHC.Cmm.Dataflow.Block
import GHC.Cmm.Dataflow
import GHC.Cmm.Dataflow.Label
import GHC.Cmm.LRegSet
import GHC.Types.Unique.Set ( isSubsetOfUniqueSet )

import GHC.Data.Maybe
import GHC.Utils.Outputable
import GHC.Utils.Panic

-----------------------------------------------------------------------------
-- Calculating what variables are live on entry to a basic block
-----------------------------------------------------------------------------

-- | The global registers live on entry to each block
cmmGlobalLiveness :: Platform -> CmmGraph -> LabelMap (RegSet GlobalRegUse)
cmmGlobalLiveness platform graph = analyzeCmmBwd lattice xfer graph mapEmpty
  where
    lattice = DataflowLattice emptyRegSet add
    add (OldFact old) (NewFact new) =
        let !join = plusRegSet old new
        in changedIf (sizeRegSet join > sizeRegSet old) join

    xfer :: TransferFun (RegSet GlobalRegUse)
    xfer (BlockCC eNode middle xNode) fBase =
        let joined = gen_kill xNode $! joinOutFacts lattice xNode fBase
            !result = foldNodesBwdOO gen_kill middle joined
        in mapSingleton (entryLabel eNode) result

    gen_kill :: (DefinerOfRegs GlobalRegUse n, UserOfRegs GlobalRegUse n)
             => n -> RegSet GlobalRegUse -> RegSet GlobalRegUse
    gen_kill node set =
        let !afterKill = foldRegsDefd platform deleteFromRegSet set node
        in foldRegsUsed platform extendRegSet afterKill node

-- | The local variables live on entry to a block, by their uniques
type CmmLocalLive = LRegSet

type BlockEntryLivenessL  = LabelMap LRegSet

-- | The dataflow lattice
liveLatticeL :: DataflowLattice LRegSet
liveLatticeL = DataflowLattice emptyLRegSet add
  where
    -- by inclusion, not size, which a Word64Set counts leaf by leaf
    add (OldFact old) (NewFact new)
      | new `isSubsetOfUniqueSet` old = NotChanged old
      | otherwise = Changed $! unionLRegSet old new


-- | The local registers live on entry to each block. The first argument gives
-- those live before a middle node from those live after it, as 'gen_killL'.
cmmLocalLivenessL :: (CmmNode O O -> LRegSet -> LRegSet) -> Platform -> CmmGraph
                  -> BlockEntryLivenessL
{-# INLINE cmmLocalLivenessL #-}
cmmLocalLivenessL step platform graph =
    check $ analyzeCmmBwd liveLatticeL xfer graph mapEmpty
  where
    entry = g_entry graph
    check facts =
        noLiveOnEntryL entry (expectJust $ mapLookup entry facts) facts
    xfer (BlockCC eNode middle xNode) fBase =
      let joined = gen_killL platform xNode $!
                       joinOutFacts liveLatticeL xNode fBase
          !result = foldNodesBwdOO step middle joined
      in mapSingleton (entryLabel eNode) result

-- | On entry to the procedure, there had better not be any LocalReg's live-in.
noLiveOnEntryL :: BlockId -> LRegSet -> a -> a
noLiveOnEntryL bid in_fact x =
  if nullLRegSet in_fact then x
  else pprPanic "LocalReg's live-in to graph" (ppr bid <+> ppr reg_uniques)
    where
        -- We convert the int's to uniques so that the printing matches that
        -- of registers.
        reg_uniques = elemsLRegSet in_fact




gen_killL
    :: (DefinerOfRegs LocalReg n, UserOfRegs LocalReg n)
    => Platform -> n -> LRegSet -> LRegSet
gen_killL platform node set =
    let !afterKill = foldRegsDefd platform deleteFromLRegSet set node
    in foldRegsUsed platform (flip insertLRegSet) afterKill node
{-# INLINE gen_killL #-}
