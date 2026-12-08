{-# OPTIONS_GHC -ddump-simpl -dsuppress-all -dsuppress-uniques -dno-typeable-binds #-}
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T28169b (withNewTrimmed, integerSubW, Integer'(..)) where

-- The calls to mwaTrimZeroes# and bigNatIsZero# below should both be
-- inlined.  At both call sites the argument is evaluated (it has an
-- OtherCon [] unfolding), and the call is in a StrictArgCtxt.  The function
-- gets no argument discount, but the EvaldArg makes the call interesting.
-- See (IA2b) in Note [Interesting arguments], and (CC4) in
-- Note [Call contexts for strict positions], both in GHC.Core.Opt.Simplify.Utils.
--
-- These patterns come from GHC.Internal.Bignum, where failing to inline
-- made bernouilli, rsa and primetest (nofib) 1-5% slower.

import GHC.Exts
import T28169bA

-- Like withNewWordArrayTrimmed# in GHC.Internal.Bignum.WordArray
withNewTrimmed :: Int# -> (MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld)
               -> ByteArray#
withNewTrimmed sz act = case runRW# io of (# _, a #) -> a
  where
    io s0 = case newByteArray# (sz *# 8#) s0 of
      (# s1, mwa #) -> case act mwa s1 of
        s2 -> case mwaTrimZeroes# mwa s2 of
          s3 -> unsafeFreezeByteArray# mwa s3

-- Like integerFromBigNat# in GHC.Internal.Bignum.Integer
data Integer' = IS Int# | IP ByteArray#

integerFromBigNat# :: ByteArray# -> Integer'
integerFromBigNat# !bn
   | bigNatIsZero bn
   = IS 0#
   | isTrue# (bn `bigNatLeWord#` 9223372036854775807##)
   = IS (word2Int# (indexWordArray# bn 0#))
   | True
   = IP bn

-- Like integerSub; here `bn` is a case binder, with an OtherCon [] unfolding.
-- Inlining bigNatIsZero# lets its test be CSE'd with the enclosing one,
-- and then disappear.
subW :: ByteArray# -> Word# -> ByteArray#
subW x w = case w of { 0## -> x; _ -> x }
{-# NOINLINE subW #-}

integerSubW :: ByteArray# -> Word# -> Integer'
integerSubW x w = integerFromBigNat# (subW x w)
