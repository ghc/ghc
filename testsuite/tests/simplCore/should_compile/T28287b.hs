{-# LANGUAGE TypeFamilies, MagicHash #-}
module T28287b where

-- doEtaExpansion used to return Just, and rebuildLam to tick EtaExpansion,
-- for the body of (\x. ...) here, without adding any lambdas.  The body is
--    (\y. case y of I# y' -> (\z. blah) |> co1) |> co2
-- where co2 :: (Int -> F Int) ~R# P.  The arity analysis asks for arity 2;
-- the left-hand type of co2 has only one arrow, so doEtaExpansion works from
-- P instead, and makes a binder only for the arrow of the existing \y.
-- So we expect no EtaExpansion tick at all.

import GHC.Exts

type family F a where F Int = Int -> Int

newtype P = MkP (Int -> F Int)

apply :: (Int -> P) -> Int -> P
apply k n = k n
{-# NOINLINE apply #-}

g :: Int -> P
g n = apply (\x -> MkP (\y -> case y of I# y' -> ((\z -> I# y' + x + z + n) :: F Int))) n
