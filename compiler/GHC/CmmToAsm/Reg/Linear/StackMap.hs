
-- | The assignment of virtual registers to stack slots

--      We have lots of stack slots. Memory-to-memory moves are a pain on most
--      architectures. Therefore, we avoid having to generate memory-to-memory moves
--      by simply giving every virtual register its own stack slot.

--      The StackMap stack map keeps track of virtual register - stack slot
--      associations and of which stack slots are still free. Once it has been
--      associated, a stack slot is never "freed" or removed from the StackMap again,
--      it remains associated until we are done with the current CmmProc.
--
module GHC.CmmToAsm.Reg.Linear.StackMap (
        StackSlot,
        StackMap(..),
        emptyStackMap,
        getStackSlotFor,
        getStackUse
)

where

import GHC.Prelude

import GHC.Types.Unique.FM
import GHC.Types.Unique
import GHC.CmmToAsm.Format
import GHC.Utils.Outputable
import GHC.Utils.Panic


-- | Identifier for a stack slot.
type StackSlot = Int

data StackMap
        = StackMap
        { -- | The slots that are still available to be allocated.
          stackMapNextFreeSlot  :: !Int

          -- | Assignment of vregs to stack slots.
          --
          -- We record not just the slot, but also how many stack slots the vreg
          -- takes up, in order to notice a register that has grown but already
          -- had a stack slot (#26668).
        , stackMapAssignment    :: !(UniqFM Unique (StackSlot, Int)) }


-- | An empty stack map, with all slots available.
emptyStackMap :: StackMap
emptyStackMap = StackMap 0 emptyUFM


-- | If this vreg unique already has a stack assignment then return the slot number,
--      otherwise allocate a new slot, and update the map.
--
getStackSlotFor :: StackMap -> Format -> Unique -> (StackMap, Int)

getStackSlotFor fs@(StackMap freeSlot reserved) fmt regUnique
  -- The register already has a stack slot; re-use it.
  | Just (slot, nbSlots) <- lookupUFM reserved regUnique
  = if nbNeededSlots <= nbSlots
      then (fs, slot)
      -- see (RF3) of Note [Allocated register formats] in
      -- GHC.CmmToAsm.Reg.Linear
      else pprPanic "getStackSlotFor: a vreg outgrew its slot"
             (ppr regUnique <+> ppr fmt)
  | otherwise
  = let !fs' = StackMap (freeSlot+nbNeededSlots)
                        (addToUFM reserved regUnique (freeSlot, nbNeededSlots))
    in  (fs', freeSlot)
  where
    !nbNeededSlots = (formatInBytes fmt + 7) `div` 8

-- | Return the number of stack slots that were allocated
getStackUse :: StackMap -> Int
getStackUse (StackMap freeSlot _) = freeSlot

