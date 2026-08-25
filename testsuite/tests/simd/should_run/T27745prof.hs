{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- Over-saturated slow calls with vector arguments, with profiling enabled.
-- With profiling, such calls push a stg_restore_cccs_* frame; on platforms
-- that do not pass vector arguments in registers (e.g. i386, #27745), the
-- stg_restore_cccs_d variant must be used, as the _v* variants are
-- compiled to a runtime error there.
-- See Note [realArgRegsCover] in GHC.Cmm.CallConv.

import GHC.Exts

{-# NOINLINE vadd #-}
vadd :: FloatX4# -> FloatX4# -> FloatX4#
vadd = plusFloatX4#

{-# NOINLINE apply2 #-}
apply2 :: (FloatX4# -> FloatX4# -> FloatX4#) -> FloatX4# -> FloatX4# -> FloatX4#
apply2 f x y = f x y

main :: IO ()
main = do
  let a = packFloatX4# (# 1.0#, 2.0#, 3.0#, 4.0# #)
      b = packFloatX4# (# 10.0#, 20.0#, 30.0#, 40.0# #)
      (# r0, r1, r2, r3 #) = unpackFloatX4# (apply2 vadd a b)
  print (F# r0, F# r1, F# r2, F# r3)
