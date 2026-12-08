module T22439n_A where

-- See (NAL4) in Note [No alternatives lint check] in GHC.Core.Lint

data T = A | B

h :: (Int -> Int) -> Int -> T
h k n = if k n > 0 then A else B
{-# NOINLINE h #-}

-- Demand analysis gives g a bottoming signature, because h certainly
-- calls its argument, and the argument diverges.
g :: Int -> T
g y = h (\_ -> error "bad") y
{-# INLINE[1] g #-}
