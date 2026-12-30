-- A variant of T28245c, in which `f` is recursive.  It should print "a".
--
-- Demand analysis gives `f` a bottoming signature of depth 1, and a call
-- demand that says it is always called with two arguments.  Then, in a single
-- run of the Simplifier:
--   * The recursive call (f ys y) is trimmed to (case f ys of {}), because
--     `f` diverges when applied to one argument.
--   * The continuation (g <hole>) is pushed into the join points `j1` and
--     `j2`, whose demand signatures are discarded.  So arity analysis no
--     longer sees that the RHS of `f` diverges (see T28245c), and the call
--     demand suggests arity 2 for `f`.
-- If we eta-expanded `f` to arity 2, then (f ys) would be a partial
-- application, which returns to the empty alternatives of that case.  In
-- practice `j2` got a PAP when it expected an Int, and we printed "c".
-- So `tryEtaExpandRhs` must never give `f` an arity greater than the depth of
-- its bottoming signature.  See (IDA1) in
-- Note [idArity varies independently of dmdTypeDepth] in GHC.Core.Opt.Arity.
--
-- We need -fno-full-laziness, else `j1` and `j2` float to top level, and
-- are not join points at all.

module Main (main) where

import Control.Exception

expensive :: Int -> Int
expensive x = x * 3
{-# NOINLINE expensive #-}

g :: Int -> Int -> Int       -- Strict in its first argument, arity 1
g x = if expensive x > 0 then \y -> y + 1 else \y -> y - 1
{-# NOINLINE g #-}

h :: ([Int] -> Int -> Int) -> Int
h k = k [1,1,1] 2
{-# NOINLINE h #-}

f :: [Int] -> Int -> Int
f xs = g (let j1, j2 :: [Int] -> Int
              j1 []     = error "a"
              j1 (y:ys) = j2 (f ys y : ys)
              j2 []     = error "b"
              j2 (z:ys) = if z < 0 then j1 ys else error "c"
              {-# NOINLINE j1 #-}
              {-# NOINLINE j2 #-}
          in j1 xs)
{-# NOINLINE f #-}

test :: Int -> Int
test n = h f + h f + n

main :: IO ()
main = do { r <- try (evaluate (test 1))
          ; case r of
              Left (ErrorCall s) -> putStrLn s
              Right n            -> print n }
