{-# LANGUAGE DataKinds, RoleAnnotations #-}

module T28044a where

import Data.Coerce
import GHC.TypeLits

type role N nominal
newtype N (s :: Symbol) = N String

fromF :: N (ConsSymbol 'a' "bc") -> N "abc"
fromF = coerce
