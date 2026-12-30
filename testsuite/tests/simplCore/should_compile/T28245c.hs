-- A variant of T28245a, with the same symptom:
--    Bottoming function f has arity 2 but demand signature <..>b
--
-- Demand analysis sees that the mutually recursive join points `j1` and `j2`
-- diverge; and `g` is strict, so `f` gets a bottoming signature of depth 1.
-- Then the Simplifier pushes the continuation (g <hole>) into the join
-- points, and `joinPointAdjuster` discards their demand signatures; see
-- Note [Zapping analysis results for join points] in GHC.Core.Opt.Simplify.Utils.
--
-- Arity analysis cannot rediscover the divergence of a /mutually/ recursive
-- group: the fixpoint for `j1` assumes bottom only for `j1` itself, and
-- looks up `j2` with `idArityType`, which now says "does not diverge".  So
-- the RHS of `f` no longer looks like a dead end, and with the call demand
-- from (h f) the Simplifier used to eta-expand `f` to arity 2.  Now
-- `tryEtaExpandRhs` never gives `f` an arity greater than the depth of its
-- bottoming signature, so `f` keeps arity 1.  See (IDA1) in
-- Note [idArity varies independently of dmdTypeDepth] in GHC.Core.Opt.Arity.
-- T28245d shows that eta-expanding `f` is not just pointless, but wrong.
--
-- We need -fno-full-laziness, else `j1` and `j2` float to top level, and
-- are not join points at all.

module T28245c (test) where

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

g :: Int -> Int -> Int       -- Strict in its first argument, arity 1
g x = if expensive x > 0 then \y -> y + 1 else \y -> y - 1
{-# NOINLINE g #-}

h :: ([Int] -> Int -> Int) -> Int
h k = k [] 2
{-# NOINLINE h #-}

f :: [Int] -> Int -> Int
f xs = g (let j1, j2 :: [Int] -> Int
              j1 []     = error "a"
              j1 (_:ys) = j2 ys
              j2 []     = error "b"
              j2 (_:ys) = j1 ys
              {-# NOINLINE j1 #-}
              {-# NOINLINE j2 #-}
          in j1 xs)
{-# NOINLINE f #-}

test :: Int -> Int
test n = h f + h f + n
