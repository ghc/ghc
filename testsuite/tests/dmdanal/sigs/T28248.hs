{-# LANGUAGE EmptyCase #-}
-- A variable of empty type is bottom; the demand analyser should
-- say so, agreeing with exprBotStrictness_maybe (#28248).
-- See Note [dmdAnal for variables of empty type] in GHC.Core.Opt.DmdAnal
--
-- Before the fix, f's signature was <1L>, not <1S>b, and a debug compiler
-- printed a "tidyTopIdInfo" warning, hence -ddebug-output.
-- g is the empty-case equivalent; f and g should get the same signature.

module T28248 where

import Data.Void

f :: Void -> Void
f v = v

g :: Void -> Int
g v = case v of {}
