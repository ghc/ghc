{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}

module T28287d where

-- base
import Data.Kind
import GHC.TypeNats
import GHC.Exts
  ( TYPE, RuntimeRep(..), LiftedRep
  , proxy#
  )

-- Test for #28287: eta-expanding a cast whose two sides differ in
-- representation polymorphism.  See Note [Eta expansion and casts]
-- in GHC.Core.Opt.Arity.
-- Derived from T26072b.

-- Stub for functions in 'primitive' (to avoid dependency)
type PrimArray :: Type -> Type
data PrimArray a = MkPrimArray

indexPrimArray :: PrimArray a -> Int -> a
indexPrimArray _ _ = error "unimplemented"
{-# NOINLINE indexPrimArray #-}

--------------------------------------------------------------------------------

int :: forall n. KnownNat n => Int
int = fromIntegral ( natVal' @n proxy# )

type Fin :: Nat -> Type
newtype Fin n = Fin { getFin :: Int }

-- Vector
type V :: Nat -> Type -> Type
newtype V n a = V ( PrimArray a )

-- Matrix
type M :: Nat -> Type -> Type
newtype M n a = M ( PrimArray a )

type IndexRep :: (Type -> Type) -> RuntimeRep
type family IndexRep f
class Ix f where
  type Index f :: TYPE (IndexRep f)
  (!) :: f a -> Index f -> a
  infixl 9 !

type instance IndexRep ( V n ) = LiftedRep
instance Ix ( V n ) where
  type Index ( V n ) = Fin n
  V v ! Fin !i = indexPrimArray v i
  {-# INLINE (!) #-}

-- After optimisation both of these look like
--     idx = ($c! @3 @Int) |> co
-- where the type of ($c! @3 @Int) has an argument (Index (V 3)), whose kind
-- TYPE (IndexRep (V 3)) is not syntactically fixed, whereas the type of idx
-- does not.  So CorePrep must eta-expand outside the cast, to match the
-- arity (2) of idx; previously it expanded inside, achieving only arity 1,
-- and the arity assertion in CoreToStg failed.

idx :: V 3 Int -> Fin 3 -> Int
idx = (!)

idx2 :: V 3 Int -> Index (V 3) -> Int
idx2 = (!)
