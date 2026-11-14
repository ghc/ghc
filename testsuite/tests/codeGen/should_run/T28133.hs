{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

{-
Some NCG backends have the invariant to hand truncated / zero-extended operands
and results around. See e.g. Note [Signed arithmetic on RISCV64].

This test asserts this invariant on results of the immediate cases of MO_Add,
MO_Sub and MO_Or by:
  - Adding 1 for MO_Add
  - Subtracting 1 for MO_Sub
  - Or-ing -1 for MO_Or
All with the same sub-word width as the first operand. This would provoke
additional bits if no truncation is in place.
-}
module Main (main) where

import GHC.Exts

foreign import prim "addOne8zh"       addOne8#       :: Word# -> Word#
foreign import prim "addOne16zh"      addOne16#      :: Word# -> Word#
foreign import prim "addOne32zh"      addOne32#      :: Word# -> Word#
foreign import prim "subOne8zh"       subOne8#       :: Word# -> Word#
foreign import prim "subOne16zh"      subOne16#      :: Word# -> Word#
foreign import prim "subOne32zh"      subOne32#      :: Word# -> Word#
foreign import prim "orMinusOne8zh"   orMinusOne8#   :: Word# -> Word#
foreign import prim "orMinusOne16zh"  orMinusOne16#  :: Word# -> Word#
foreign import prim "orMinusOne32zh"  orMinusOne32#  :: Word# -> Word#

main :: IO ()
main = do
  putStrLn ("add W8  255: "        ++ show (W# (addOne8# 255##)))
  putStrLn ("add W16 65535: "      ++ show (W# (addOne16# 65535##)))
  putStrLn ("add W32 4294967295: " ++ show (W# (addOne32# 4294967295##)))
  putStrLn ("sub W8  0: "          ++ show (W# (subOne8# 0##)))
  putStrLn ("sub W16 0: "          ++ show (W# (subOne16# 0##)))
  putStrLn ("sub W32 0: "          ++ show (W# (subOne32# 0##)))
  putStrLn ("or W8  0: "           ++ show (W# (orMinusOne8# 0##)))
  putStrLn ("or W16 0: "           ++ show (W# (orMinusOne16# 0##)))
  putStrLn ("or W32 0: "           ++ show (W# (orMinusOne32# 0##)))
