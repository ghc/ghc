{-# LANGUAGE CApiFFI #-}
-- Typechecks, but its C stub does not compile: the failure comes after the
-- interface is written.
module Bad (bad) where

import A2

foreign import capi "t910_no_such_header.h t910_f" c_f :: Int -> Int

bad :: Int -> Int
bad x = c_f x + val2
