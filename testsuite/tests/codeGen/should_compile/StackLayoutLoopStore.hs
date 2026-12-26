{-# LANGUAGE MagicHash #-}

-- walk's loop makes a call at every turn, and n, which it does not assign, is
-- live across it.  It comes from the result of the call before the loop, whose
-- frame is as deep as the loop's, so it enters the loop in a register.  It is
-- stored once, on the way into the loop (Note [Frames of loops] in
-- GHC.Cmm.LayoutStack).  The test looks for that store, the only one just ahead
-- of a jump: otherwise each turn would load n and store it to the same slot
-- again ahead of the call.
module StackLayoutLoopStore (weigh) where

import GHC.Exts

data Levels = Level Int# Levels | Done

next :: Levels -> Levels
next (Level i (Level j ls)) = Level (i +# j) ls
next _                      = Done
{-# NOINLINE next #-}

weigh :: Levels -> Int# -> Int# -> Int# -> Int#
weigh ls0 a b c = case next ls0 of
  Done        -> 0#
  Level n ls1 -> walk ls1 n (a -# c)
  where
    walk ls n acc = case next ls of
      Done        -> acc
      Level q ls' -> walk ls' n (acc +# n *# (q -# b))
