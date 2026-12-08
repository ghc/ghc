module T22439n where

-- See (NAL4) in Note [No alternatives lint check] in GHC.Core.Lint
--
-- The Simplifier turns (case g m of alts) into (case g m of {}), because
-- g is bottoming; then inlines g, giving
--     case h (\_ -> error "bad") m of {}
-- exprIsDeadEnd can't see that this scrutinee diverges, but it's fine,
-- so Lint must not reject it.

import T22439n_A

f :: Int -> Bool
f m = case g m of { A -> True; B -> False }
