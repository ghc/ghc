module GHC.CmmToAsm.Reg.Graph.SpillCost (
        SpillCostInfo,
        slurpSpillCostInfo,
        chooseSpill
) where
import GHC.Prelude

import GHC.CmmToAsm.Instr
import GHC.CmmToAsm.Reg.Liveness
import GHC.Platform.Reg.Class
import GHC.Platform.Reg

import GHC.Data.Graph.Base

import GHC.Types.Unique.FM
import GHC.Types.Unique.Set
import GHC.Utils.Misc

import Data.Ord (Down (..), comparing)


-- | What determines the cost of spilling a vreg: its lifetime, the number
--   of the sets of 'liveSets' it is in.
type SpillCostInfo
        = UniqFM VirtualReg Int


-- | Slurp out information used for determining spill costs.
slurpSpillCostInfo
        :: Instruction instr => [LiveCmmDecl statics instr] -> SpillCostInfo
slurpSpillCostInfo code
        = addListToUFM_C (+) emptyUFM
                [ (reg, 1)
                | rs             <- liveSets code
                , RegVirtual reg <- nonDetEltsUniqSet rs ]
                    -- See Note [Unique Determinism and code generation]


-- | Choose a node to spill from this graph: one of the longest live range.
--
-- Not one by Chaitin's cost, that of the loads and stores the spill adds: of
-- nested live ranges it is lowest for the innermost, and to spill that one frees
-- no register outside it. Compiling SHA1, with its very long basic blocks, the
-- allocator then spilled from the inside out and ran out of stack slots.
chooseSpill
        :: SpillCostInfo
        -> Graph VirtualReg RegClass RealReg
        -> VirtualReg

chooseSpill info graph
 = nodeId
 $ minimumBy (comparing (Down . lookupWithDefaultUFM info 0 . nodeId))
 $ expectNonEmpty $ nonDetEltsUFM $ graphMap graph
        -- See Note [Unique Determinism and code generation]
