{-# LANGUAGE UnliftedDatatypes #-}
module T28389 where

import Data.Kind
import GHC.Exts

-- An unlifted data type with strict fields: (SP x y) is not
-- ok-for-speculation unless x and y are known to be evaluated.
-- So case-of-known-constructor must not turn
--     case SP x 27 of u -> ...u...
-- into
--     let u = SP x 27 in ...u...
-- which violates the let-can-float invariant, and (in #28389)
-- made the Simplifier loop

type SP :: Type -> Type -> UnliftedType
data SP a b = SP !a !b

f :: SP Int Int -> SP Int Int -> Bool
{-# OPAQUE f #-}
f (SP x _) (SP _ y) = x < y

-- DEFAULT alternative, live case binder
g1 :: Int -> Bool
g1 x = case SP x 27 of u -> f u u

-- Pattern alternative, live case binder
g2 :: Int -> Bool
g2 x = case SP x 27 of u@(SP a b) -> f u u && a < b

-- Pattern alternative, dead case binder
g3 :: Int -> Bool
g3 x = case SP x 27 of SP a b -> a < b

-- Arguments are values
g4 :: Bool
g4 = case SP (3::Int) (4::Int) of u -> f u u
