{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import Control.Monad (forM_, unless)
import Data.Bits ((.&.), (.|.), xor)
import GHC.Exts (Word(W#), Word#)

foreign import prim "T27576_or32" or32# :: Word# -> Word#
foreign import prim "T27576_eor32_2" eor32_2# :: Word# -> Word#
foreign import prim "T27576_and32_4" and32_4# :: Word# -> Word#
foreign import prim "T27576_or32_wrap" or32_wrap# :: Word# -> Word#
foreign import prim "T27576_and64_2" and64_2# :: Word# -> Word#
foreign import prim "T27576_eor64_4" eor64_4# :: Word# -> Word#
foreign import prim "T27576_or64_wrap" or64_wrap# :: Word# -> Word#
foreign import prim "T27576_or8_negative" or8_negative# :: Word# -> Word#
foreign import prim "T27576_eor8_negative" eor8_negative# :: Word# -> Word#
foreign import prim "T27576_and16_negative" and16_negative# :: Word# -> Word#
foreign import prim "T27576_or16_negative" or16_negative# :: Word# -> Word#
foreign import prim "T27576_eor8_ones" eor8_ones# :: Word# -> Word#
foreign import prim "T27576_eor16_ones" eor16_ones# :: Word# -> Word#
foreign import prim "T27576_invalid32" invalid32# :: Word# -> Word#
foreign import prim "T27576_invalid64" invalid64# :: Word# -> Word#
foreign import prim "T27576_zero64" zero64# :: Word# -> Word#
foreign import prim "T27576_ones32" ones32# :: Word# -> Word#
foreign import prim "T27576_ones64" ones64# :: Word# -> Word#

liftPrimitive :: (Word# -> Word#) -> Word -> Word
liftPrimitive f (W# x) = W# (f x)

cases :: [(String, Word -> Word, Word -> Word)]
cases =
    [ ("or32", liftPrimitive or32#, \x -> (x .|. 0x1) .&. 0xffffffff)
    , ("eor32_2", liftPrimitive eor32_2#, \x -> (x `xor` 0x55555555) .&. 0xffffffff)
    , ("and32_4", liftPrimitive and32_4#, \x -> (x .&. 0x33333333) .&. 0xffffffff)
    , ("or32_wrap", liftPrimitive or32_wrap#, \x -> (x .|. 0x80000001) .&. 0xffffffff)
    , ("and64_2", liftPrimitive and64_2#, \x -> (x .&. 0x5555555555555555))
    , ("eor64_4", liftPrimitive eor64_4#, \x -> (x `xor` 0x8888888888888888))
    , ("or64_wrap", liftPrimitive or64_wrap#, \x -> (x .|. 0x8000000000000001))
    , ("or8_negative", liftPrimitive or8_negative#, \x -> (x .|. 0x80) .&. 0xff)
    , ("eor8_negative", liftPrimitive eor8_negative#, \x -> (x `xor` 0xf0) .&. 0xff)
    , ("and16_negative", liftPrimitive and16_negative#, \x -> (x .&. 0xff00) .&. 0xffff)
    , ("or16_negative", liftPrimitive or16_negative#, \x -> (x .|. 0x8000) .&. 0xffff)
    , ("eor8_ones", liftPrimitive eor8_ones#, \x -> (x `xor` 0xff) .&. 0xff)
    , ("eor16_ones", liftPrimitive eor16_ones#, \x -> (x `xor` 0xffff) .&. 0xffff)
    , ("invalid32", liftPrimitive invalid32#, \x -> (x .|. 0x80000005) .&. 0xffffffff)
    , ("invalid64", liftPrimitive invalid64#, \x -> (x .|. 0x8000000000000005))
    , ("zero64", liftPrimitive zero64#, \x -> (x `xor` 0x0))
    , ("ones32", liftPrimitive ones32#, \x -> (x `xor` 0xffffffff) .&. 0xffffffff)
    , ("ones64", liftPrimitive ones64#, \x -> (x `xor` 0xffffffffffffffff))
    ]

main :: IO ()
main = do
    let inputs = [0, 1, 0x80, 0xff, 0x100, 0x8000, 0xffff,
                  0x10000, 0x80000000, 0x5555555555555555,
                  0xaaaaaaaaaaaaaaaa, 0x8000000000000001, maxBound]
    forM_ cases $ \(name, actual, expected) ->
        forM_ inputs $ \input ->
            unless (actual input == expected input) $
                error (show (name, input, actual input, expected input))
    putStrLn "ok"
