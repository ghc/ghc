{-# LANGUAGE EmptyCase, TypeFamilies #-}
module T22439c where
import Data.Void

newtype N = MkN Void

f :: N -> a
f (MkN v) = case v of {}

type family F a where
  F Bool = Void

g :: F Bool -> a
g v = case v of {}
