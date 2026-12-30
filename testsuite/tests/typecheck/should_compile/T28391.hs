{-# LANGUAGE GADTs, RankNTypes, StandaloneKindSignatures, PolyKinds, DataKinds #-}
{-# OPTIONS_GHC -Wno-overlapping-patterns -Wno-inaccessible-code #-}
module T28391 where

import Data.Kind ( Type )
import Data.Proxy ( Proxy(..) )

type T :: forall k. k -> Type
data T a where
  A :: T Bool
  B :: T Maybe

useT :: forall (x :: Type). Proxy x -> ()
useT _ = ()

apply2 :: (forall s. s -> b) -> Proxy b -> ()
apply2 _ _ = ()

g2 :: forall (a :: Type). T a -> ()
g2 A = ()
g2 B = useT (Proxy :: Proxy Maybe) `seq` apply2 (\_ -> 'c') Proxy
