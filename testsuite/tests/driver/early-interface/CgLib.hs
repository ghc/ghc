{-# LANGUAGE GADTs, DataKinds, UnliftedDatatypes, StandaloneKindSignatures #-}
-- Compiled with -fomit-interface-codegen-info by early-cg-import: its
-- interface has no LambdaFormInfos, tag signatures or CAF information.
module CgLib (NP(..), fieldsSam, S(..), mkS, sumS, plus3, table, big) where

import GHC.Exts (UnliftedType)

-- The unlifted nullary constructor wrapper of #23146: importers must still
-- give $WUNil an LFCon (it comes from the constructor, not the interface).
type NP :: [UnliftedType] -> UnliftedType
data NP xs where
  UNil :: NP '[]

fieldsSam :: NP xs -> NP xs -> Bool
fieldsSam UNil UNil = True
{-# NOINLINE fieldsSam #-}

data S = S !Int !Int

mkS :: Int -> S
mkS n = S n (n * 2)
{-# NOINLINE mkS #-}

sumS :: S -> Int
sumS (S a b) = a + b
{-# NOINLINE sumS #-}

plus3 :: Int -> Int -> Int -> Int
plus3 a b c = a * 100 + b * 10 + c
{-# NOINLINE plus3 #-}

table :: [Int]
table = map (* 3) [1 .. 10 :: Int]
{-# NOINLINE table #-}

big :: Integer
big = product [1 .. 25]
{-# NOINLINE big #-}
