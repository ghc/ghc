{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T28169bA where

-- Small functions copied (and simplified) from GHC.Internal.Bignum.
-- See T28169b.hs

import GHC.Exts

---------------- From GHC.Internal.Bignum.WordArray ---------------
mwaTrimZeroes# :: MutableByteArray# s -> State# s -> State# s
mwaTrimZeroes# mwa s0 = case mwaClz mwa s0 of
   (# s1, c #) -> case c of
      0# -> s1
      _  -> mwaShrink# mwa c s1

mwaShrink# :: MutableByteArray# s -> Int# -> State# s -> State# s
mwaShrink# mwa i s0 = case getSizeofMutableByteArray# mwa s0 of
   (# s1, sz #) -> shrinkMutableByteArray# mwa (sz -# (i *# 8#)) s1

mwaClz :: MutableByteArray# s -> State# s -> (# State# s, Int# #)
mwaClz mwa s0 = case getSizeofMutableByteArray# mwa s0 of
   (# s1, sz #) -> mwaClzAt mwa (uncheckedIShiftRL# sz 3# -# 1#) s1

mwaClzAt :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
mwaClzAt mwa = go 0#
   where
      go c i s
         | isTrue# (i <# 0#) = (# s, c #)
         | True = case readWordArray# mwa i s of
            (# s1, w #) -> case w of
               0## -> go (c +# 1#) (i -# 1#) s1
               _   -> (# s1, c #)

---------------- From GHC.Internal.Bignum.BigNat ---------------
type Bool# = Int#

notB# :: Bool# -> Bool#
notB# x = x `xorI#` 1#

wordArraySize# :: ByteArray# -> Int#
wordArraySize# ba = uncheckedIShiftRL# (sizeofByteArray# ba) 3#

bigNatIsZero# :: ByteArray# -> Bool#
bigNatIsZero# ba = wordArraySize# ba ==# 0#

bigNatIsZero :: ByteArray# -> Bool
bigNatIsZero bn = isTrue# (bigNatIsZero# bn)

bigNatGtWord# :: ByteArray# -> Word# -> Bool#
bigNatGtWord# bn w =
   notB# (bigNatIsZero# bn)
   `andI#` (   (wordArraySize# bn ># 1#)
       `orI#` (indexWordArray# bn 0# `gtWord#` w)
       )

bigNatLeWord# :: ByteArray# -> Word# -> Bool#
bigNatLeWord# bn w = notB# (bigNatGtWord# bn w)
