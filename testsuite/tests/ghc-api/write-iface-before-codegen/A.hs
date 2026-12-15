{-# LANGUAGE UnliftedDatatypes #-}
-- Compiled by the driver with its interface written before code generation,
-- so without CAF information, LFInfo and tag signatures. Each binding is a
-- case where an importer must make a conservative assumption. Also compiled
-- with the interface written after CAF analysis, under -fobject-determinism.
module A (U(..), uTag, caf, f, msg, Shape(..)) where

import GHC.Exts (UnliftedType)

type U :: UnliftedType
data U = U1 | U2

uTag :: U -> Int
uTag U1 = 1
uTag U2 = 2
{-# NOINLINE uTag #-}

caf :: [Int]
caf = map (* 2) [1 .. 10]
{-# NOINLINE caf #-}

f :: Int -> Int
f x = x * 3 + sum caf
{-# NOINLINE f #-}

-- At -O a top-level string literal of its own.
msg :: String
msg = "imported string literal"

-- Data types after code: the constructors' descriptions and the derived
-- strings are local symbols made after the code above.
data Shape = Circle Double | Rect Double Double
  deriving Show
