{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- fetchAndIntArray# compiles to a loop, so that the frame for the call to g is
-- set up in a block that the Cmm does not have. The debug information gives the
-- unwinding rule that holds from there to the Cmm's block before it.
module DebugUnwindNewBlock (f) where

import GHC.Exts

{-# OPAQUE g #-}
g :: Int# -> Int# -> State# s -> (# State# s, Int# #)
g a b s = (# s, a *# b #)

{-# OPAQUE f #-}
f :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
f m i s = case fetchAndIntArray# m 0# i s of
  (# s1, a #) -> case g a i s1 of (# s2, r #) -> (# s2, r +# a #)
