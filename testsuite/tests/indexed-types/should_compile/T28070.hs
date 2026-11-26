{-# LANGUAGE TypeFamilyDependencies, QuantifiedConstraints, UndecidableInstances,
             AllowAmbiguousTypes, PolyKinds, RankNTypes #-}
module T28070 where

import Data.Kind
import Data.Proxy

class P a

-- Homogeneous
type family H a = r | r -> a

f1 :: forall b. (forall x. P x => x ~ Int, P b) => H b -> H Int
f1 x = x   -- [W] H b ~ H Int

-- Kind-polymorphic
type K :: k -> Type
type family K a = r | r -> a

f2 :: forall (b :: Type). (forall x. P x => x ~ Int, P b) => K b -> K Int
f2 x = x   -- [W] K @Type b ~ K @Type Int

-- Heterogeneous
type F :: forall k. k -> k
type family F a = r | r -> a

f3 :: forall k (a :: k). (forall x. P x => x ~ Type, P k)
   => Proxy (F a) -> (forall (b :: Type). Proxy (F b) -> Int) -> Int
f3 x h = h x   -- [W] F @k a ~ F @Type b0

-- As reported in #28070
type family G a
class (G i ~ i) => Fix i

g :: H i -> H (G i)
g = undefined

f4 :: forall e. (forall i. Fix i) => H e -> H e
f4 x = g x   -- [W] H (G e) ~ H e
