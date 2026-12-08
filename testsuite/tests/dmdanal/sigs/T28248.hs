{-# LANGUAGE EmptyCase #-}
-- No analysis treats a variable of empty type as bottom, so f gets <1L>,
-- while g (an empty case) gets <1S>b.  The demand analyser and
-- exprBotStrictness_maybe must agree on f (#28248): before the fix,
-- exprBotStrictness_maybe said "bottom" for f, and a debug compiler printed
-- a "tidyTopIdInfo" warning; hence -ddebug-output.
-- See Note [Bottoming expressions] in GHC.Core.Opt.Arity

module T28248 where

import Data.Void

f :: Void -> Void
f v = v

g :: Void -> Int
g v = case v of {}
