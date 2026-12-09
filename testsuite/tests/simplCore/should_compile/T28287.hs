module T28287 where

-- #28287: with a DEBUG compiler, rebuildLam's eta-expansion of the body
-- of (\x -> ...) asked mkEtaWW for arity 2 at type Any, giving a warning

import Unsafe.Coerce ( unsafeCoerce )
import GHC.Exts      ( Any )

apply :: (Int -> Any) -> Int -> Any
apply k n = k n
{-# NOINLINE apply #-}

-- The lambda (\x -> ...) is an argument, not an RHS, and mentions the
-- free variable 'n' so it cannot be floated to top level.
g :: Int -> Any
g n = apply (\x -> unsafeCoerce (\y z -> x + y + z + n :: Int)) n
