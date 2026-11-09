-- | Jumps by a table: what the targets share.
module GHC.CmmToAsm.JumpTable (
        switchEntry,
        relativeSwitch,
        jumpTable,
) where

import GHC.Prelude

import GHC.Cmm
import GHC.Cmm.BlockId
import GHC.Cmm.CLabel
import GHC.Cmm.Dataflow.Block ( O )
import GHC.Cmm.Opt ( constantFoldExpr )
import GHC.Cmm.Switch
import GHC.Cmm.Utils
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Monad
import GHC.CmmToAsm.PIC
import GHC.Platform ( Platform )

{-
Note [Sub-word subtlety during jump-table indexing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Offset the index by the start index of the jump table.
It's important that we do this *before* the widening below. To see
why, consider a switch with a sub-word, signed discriminant such as:

    switch [-5...+2] x::I16 {
        case -5: ...
        ...
        case +2: ...
    }

Consider what happens if we offset *after* widening in the case that
x=-4:

                                         // x == -4 == 0xfffc::I16
    indexWidened = UU_Conv(x);           // == 0xfffc::I64
    indexExpr    = indexWidened - (-5);  // == 0x10000::I64

This index is clearly nonsense given that the jump table only has
eight entries.

By contrast, if we widen *after* we offset then we get the correct
index (1),

                                         // x == -4 == 0xfffc::I16
    indexOffset  = x - (-5);             // == 1::I16
    indexExpr    = UU_Conv(indexOffset); // == 1::I64

See #21186.
-}

-- | A switch's entry, loaded from the table at the address given, and
-- the blocks that the table's entries lead to.
switchEntry :: Platform -> CmmExpr -> SwitchTargets -> CmmExpr
            -> (CmmExpr, [Maybe BlockId])
switchEntry platform expr targets table
  -- folded, a literal, such as the label of the table, goes last, where it can
  -- be the displacement: see Note [Literals last] in GHC.Cmm.Opt
  = ( cmmLoadBWord platform $ constantFoldExpr platform $
        cmmOffsetExprW platform table index
    , ids )
  where
    (offset, ids) = switchTargetsToTable targets
    -- widened, since an address is a word, and that after the offset is taken:
    -- see Note [Sub-word subtlety during jump-table indexing]
    index = cmmToWord platform (cmmOffset platform expr offset)

-- | For a table of offsets from its label: the statement that takes its
-- address, the address to jump to after it, the blocks and the label.
relativeSwitch :: NCGConfig -> CmmExpr -> SwitchTargets
               -> NatM (CmmNode O O, CmmExpr, [Maybe BlockId], CLabel)
relativeSwitch config expr targets = do
  lbl <- getNewLabelNat
  ref <- cmmMakeDynamicReference config DataReference lbl
  (assign, table) <- cmmMkAssign platform ref <$> getUniqueNat
  let (entry, ids) = switchEntry platform expr targets table
  pure (assign, cmmAddWord platform entry table, ids, lbl)
  where platform = ncgPlatform config

-- | A table's entries: the blocks' addresses, or their offsets from a label.
jumpTable :: NCGConfig -> Maybe CLabel -> [Maybe BlockId] -> [CmmStatic]
jumpTable config base = map (CmmStaticLit . entry)
  where
    width = ncgWordWidth config
    entry Nothing   = CmmInt 0 width
    entry (Just id) = case base of
      Nothing  -> CmmLabel (blockLbl id)
      Just lbl -> CmmLabelDiffOff (blockLbl id) lbl 0 width
