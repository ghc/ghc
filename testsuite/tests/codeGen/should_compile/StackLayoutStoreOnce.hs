{-# LANGUAGE MagicHash #-}
module StackLayoutStoreOnce (addHalf) where

import GHC.Exts

-- y is live across the call of half, which follows the tag test of x on either
-- path.  So it is stored once, before the test (Note [Tagged path skips the
-- stores] in GHC.Cmm.LayoutStack).  The test looks for stores of an Int#: stored
-- where each path needs it, y would have two, and a path that evaluates x would
-- run them both.
half :: Int# -> Int#
half i = uncheckedIShiftRL# i 1#
{-# NOINLINE half #-}

addHalf :: Int -> Int# -> Int#
addHalf x y = case x of I# a -> half a +# y
