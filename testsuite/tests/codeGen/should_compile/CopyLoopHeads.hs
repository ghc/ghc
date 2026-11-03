{-# LANGUAGE MagicHash #-}
module CopyLoopHeads (sumTo) where

import GHC.Exts

-- go is a join point: sumTo's entry and the loop's two back edges lead to the
-- loop's head, which compares i with 1000003 and branches; on Int#, the loop
-- allocates nothing, so that no heap check comes before the comparison. Block
-- layout lets one of the three edges fall through, and the other two blocks end
-- in a copy of the head (Note [Copying small blocks] in GHC.CmmToAsm.BlockLayout):
-- the test counts the comparisons in the assembly, three by default and one
-- under -fno-asm-copy-small-blocks. One of the three ends in a jump to the loop's
-- exit, which multiplies by 5555 and returns, and so in a copy of it instead.
-- Under -g the assembler refuses a copy whose unwinding rules have the labels
-- of the original's.
sumTo :: Int# -> Int#
sumTo n = go 0# 1#
  where
    go :: Int# -> Int# -> Int#
    go acc i
      | isTrue# (i ># 1000003#) = acc *# 5555#
      | isTrue# (acc ># n)      = go (acc -# i) (i +# 1#)
      | True                    = go (acc +# i *# n) (i +# 3#)
