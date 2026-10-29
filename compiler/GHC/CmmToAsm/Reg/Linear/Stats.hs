module GHC.CmmToAsm.Reg.Linear.Stats (
        pprStats
)

where

import GHC.Prelude

import GHC.CmmToAsm.Reg.Linear.Base
import GHC.CmmToAsm.Instr
import GHC.Types.Unique (Unique)
import GHC.CmmToAsm.Types
import GHC.Cmm (GenCmmDecl (..))

import GHC.Types.Unique.FM

import GHC.Utils.Outputable

-- | Pretty print some RegAllocStats
pprStats
        :: Instruction instr
        => [NatCmmDecl statics instr] -> [RegAllocStats] -> SDoc

pprStats code statss
 = let  spills          = concatMap ra_spillInstrs statss

        -- how many there are for each reason, in the order of the headings
        counts rs       = [ ppr (length (filter (== reason) rs))
                          | reason <- [SpillAlloc ..] ]

        -- count how many reg-reg-moves remain in the code
        moves           = length
            [ () | CmmProc _ _ _ (ListGraph blocks) <- code
                 , BasicBlock _ instrs <- blocks
                 , Just _ <- map takeRegRegMoveInstr instrs ]

        -- the spills of each vreg
        regSpills :: UniqFM Unique [SpillReason]
        regSpills       = listToUFM_C (flip (++))
                                      [ (vreg, [r]) | (vreg, r) <- spills ]

        pprSpill (reg, rs)
                = parens $ (hcat $ punctuate (text ", ")  (doubleQuotes (ppr reg) : counts rs))

   in   (  text "-- spills-added-total"
        $$ text "--    (allocs, clobbers, loads, joinRR, joinRM, reg_reg_moves_remaining)"
        $$ (parens $ (hcat $ punctuate (text ", ")
                                       (counts (map snd spills) ++ [ppr moves])))
        $$ text ""
        $$ text "-- spills-added"
        $$ text "--    (reg_name, allocs, clobbers, loads, joinRR, joinRM)"
        $$ (pprUFMWithKeys regSpills (vcat . map pprSpill))
        $$ text "")

