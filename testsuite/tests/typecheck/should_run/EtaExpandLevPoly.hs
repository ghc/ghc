{-# LANGUAGE UnboxedTuples, MagicHash, GADTs,
             DataKinds, PolyKinds, ExplicitForAll #-}

module Main where

import GHC.Exts

data G a where
  MkG :: G (TupleRep [BoxedRep Lifted, IntRep])

-- `foo` tests that we don't eta-expand functions that are representation-polymorphic
-- see GHC.Core.Opt.Arity.mkEtaWW
--
-- foo = /\(a::RuntimeRep) (b::TYPE a).
--       \(g::G a). case g of {
--                     MkG (co :: a ~ TupleRep [..]) ->
--                        (\(x::(b |> TYPE co)::TYPE (TupleRep [..])). x) }
--
-- Here the \x has fixed runtime-rep (namely TupleRep [..]).
-- But we can't eta-expand the lambdas to the top (outside the `case g`), because
-- then the \x would be at the unknown rep `a`
--
-- foo has typeArity 2, but mkEtaWW stops quietly at the b -> b arrow, so foo gets
-- arity 1. See (AIB2) in Note [Arity invariants for bindings] in GHC.Core.Opt.Arity.

foo :: forall a (b :: TYPE a). G a -> b -> b
foo MkG = (\x -> x) :: forall (c :: TYPE (TupleRep [BoxedRep Lifted, IntRep])). c -> c

data H a where
  MkH :: H IntRep

-- `bar` tests that we don't push coercions that make args representation-polymorphic
-- see GHC.Core.Opt.Arity.pushCoValArg
bar :: forall (r :: RuntimeRep) (a :: TYPE r). H r -> (a -> a -> (# a, a #)) -> a -> (# a, a #)
bar MkH = (\f x -> f x x) :: forall (b :: TYPE IntRep). (b -> b -> (# b, b #)) -> b -> (# b, b #)

main :: IO ()
main = do
  let (# b, x #) = foo MkG (# True, 3# #)
  print b
  print (I# x)

  let (# y, z #) = bar MkH (#,#) 8#
  print (I# y)
  print (I# z)
