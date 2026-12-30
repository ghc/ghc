{-# LANGUAGE EmptyCase #-}
-- No analysis treats a variable of empty type as bottom, so f gets <1L>,
-- while g (an empty case) gets <1S>b.  The demand analyser and
-- exprIsDeadEnd_maybe must agree on f (#28248).  If exprIsDeadEnd_maybe
-- says "bottom" for f, Core Lint gives a "Missed bottom" warning, which is
-- printed only with -ddebug-output.
-- See Note [Bottoming expressions] in GHC.Core.Opt.Arity
-- and Note [Checking for missed bottoms] in GHC.Core.Lint

module T28248 where

import Data.Void

f :: Void -> Void
f v = v

g :: Void -> Int
g v = case v of {}
