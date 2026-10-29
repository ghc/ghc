-- -----------------------------------------------------------------------------
--
-- (c) The University of Glasgow 1993-2004
--
--
-- -----------------------------------------------------------------------------

module GHC.Cmm.GenericOpt
   ( cmmToCmm
   )
where

import GHC.Prelude
import GHC.CmmToAsm.PIC
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Types
import GHC.Cmm.BlockId
import GHC.Cmm
import GHC.Cmm.Dataflow.Graph
import GHC.Cmm.Dataflow.Label
import GHC.Cmm.Utils
import GHC.Cmm.Opt           ( cmmMachOpFold )
import GHC.Data.FastString
import GHC.Exts              ( inline )

-- -----------------------------------------------------------------------------
-- Generic Cmm optimiser

{-
Here we do:

  (a) Constant folding, where the sinking pass has not done it
  (b) Position independent code and dynamic linking:
        introduce the appropriate indirections
        and position independent refs
-}

cmmToCmm :: NCGConfig -> RawCmmDecl -> RawCmmDecl
cmmToCmm _ top@(CmmData _ _) = top
cmmToCmm config (CmmProc info lbl live graph)
    | edges folded < edges graph
    = CmmProc (keep info) lbl live $
        ofBlockMap (g_entry graph) (keep (toBlockMap folded))
    | otherwise = CmmProc info lbl live folded
  where
    folded = mapGraphNodes1 cmmStmtConFold graph
    edges = mapFoldl (\n block -> n + length (successors block)) (0 :: Int)
              . toBlockMap

    -- Folding a branch can leave blocks that no jump reaches, and the register
    -- allocators fail on one that reads a register it does not write (#7574).
    -- A block that stores the address of a return point leads there, whichever
    -- way a branch folds: none that stays names one that goes. But the info
    -- table map can: with it, all with an info table stay (#20428).
    keep :: LabelMap a -> LabelMap a
    keep = mapFilterWithKey (\l _ -> l `setMember` reached)
    reached = foldl' reach setEmpty $
      g_entry graph : if ncgInfoTableMap config then mapKeys info else []
    reach seen l
      | not (l `setMember` seen), Just block <- mapLookup l (toBlockMap folded)
      = foldl' reach (setInsert l seen) (successors block)
      | otherwise = seen

    -- Beside changing the expressions, this looks for:
    --  * reg = reg      --> nop
    --  * if 0 then jump --> jump to the false target
    --  * if 1 then jump --> jump
    cmmStmtConFold :: CmmNode e x -> CmmNode e x
    cmmStmtConFold stmt@CmmUnwind{}
      = stmt  -- its labels are for DWARF
    cmmStmtConFold stmt@CmmCall{ cml_target = addr }
      = stmt { cml_target = cmmExprNative config JumpReference addr }
    cmmStmtConFold (CmmUnsafeForeignCall (ForeignTarget e conv) regs args)
      = CmmUnsafeForeignCall
          (ForeignTarget (cmmExprNative config CallReference e) conv) regs
          (map conFoldData args)
    cmmStmtConFold stmt
      -- Inlined, mapExp calls conFoldData directly.
      = case inline mapExp conFoldData stmt of
          CmmAssign reg (CmmReg reg')
            | reg == reg' -> CmmComment (fsLit "nop")
          CmmCondBranch (CmmLit (CmmInt n _)) true false _
            -> CmmBranch (if n == 0 then false else true)
          stmt' -> stmt'

    conFoldData = cmmExprNative config DataReference

-- Folds constants and makes the references to labels, with and without PIC.
cmmExprNative :: NCGConfig -> ReferenceKind -> CmmExpr -> CmmExpr
cmmExprNative config referenceKind expr =
     case expr of
        CmmLoad addr rep align
          -> CmmLoad (cmmExprNative config DataReference addr) rep align

        CmmMachOp mop args
          -> let args' = map (cmmExprNative config DataReference) args
             in if ncgDoConstantFolding config
                  then cmmMachOpFold (ncgPlatform config) mop args'
                  else CmmMachOp mop args'

        CmmLit (CmmBlock id)
          -> cmmMakeDynamicReference config referenceKind (infoTblLbl id)
          -- we must convert block Ids to CLabels here, because we
          -- might have to do the PIC transformation.  Hence we must
          -- not modify BlockIds beyond this point.

        CmmLit (CmmLabel lbl)
          -> cmmMakeDynamicReference config referenceKind lbl
        CmmLit (CmmLabelOff lbl off)
          -- PicBaseReg + label takes the offset in its label
          -> cmmOffset (ncgPlatform config)
                       (cmmMakeDynamicReference config referenceKind lbl) off

        other
           -> other
