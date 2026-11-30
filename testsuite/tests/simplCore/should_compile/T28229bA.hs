{-# LANGUAGE MagicHash, BangPatterns #-}
module T28229bA where

import GHC.Exts

-- Like Integer: S (cf IS) has an unlifted, unbanged field
data T = S Int# | P Word | N Word

{-# INLINE sgn# #-}
sgn# :: T -> Int#
sgn# (S i) = (i ># 0#) -# (i <# 0#)
sgn# (P _) = 1#
sgn# (N _) = -1#

-- Like integerSignum.  The S has an unlifted field, so
-- we float the case out of it, making a join point
--      join $j a = S a in case j of { S i -> $j ...; P _ -> $j 1#; ... }
-- We must not inline that join point; see the discussion of
-- data constructors in Note [Duplicating join points]
tsignum :: T -> T
tsignum !j = S (sgn# j)

-- Like integerEq and integerEq#
teq :: T -> T -> Bool
teq !x !y = isTrue# (teq# x y)

teq# :: T -> T -> Int#
teq# (S a) (S b) = a ==# b
teq# (P x) (P y) = bigEq x y
teq# (N x) (N y) = bigEq x y
teq# _     _     = 0#

{-# NOINLINE bigEq #-}    -- Like bigNatEq#
bigEq :: Word -> Word -> Int#
bigEq x y = if x == y then 1# else 0#
