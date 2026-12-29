{-# LANGUAGE DataKinds, PolyKinds, KindSignatures, RankNTypes #-}
module T28387_fail where

import GHC.Exts

f :: forall vc ve (a :: TYPE (VecRep vc ve)). a -> a
f = undefined
{-# NOINLINE f #-}

g :: forall vc ve (a :: TYPE (VecRep vc ve)). a -> Int
g = undefined
{-# NOINLINE g #-}

k :: Int -> Int
k x = x
{-# NOINLINE k #-}

{-# RULES "vec" forall x. k (g (f x)) = 0 #-}
