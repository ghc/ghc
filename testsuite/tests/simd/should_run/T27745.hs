{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
import GHC.Exts
import T27745NCG
import T27745LLVM

main :: IO ()
main = do
  let a = packFloatX4# (# 1.0#, 2.0#, 3.0#, 4.0# #)
      b = broadcastFloatX4# 1.0#
      c = broadcastFloatX4# 2.0#
      d = broadcastFloatX4# 3.0#
      e = add4 a b c d
      (# e0, e1, e2, e3 #) = unpackFloatX4# e
      f = mul4 a b c d
      (# f0, f1, f2, f3 #) = unpackFloatX4# f
  print ("add4/NCG", F# e0, F# e1, F# e2, F# e3)
  print ("mul4/LLVM", F# f0, F# f1, F# f2, F# f3)
