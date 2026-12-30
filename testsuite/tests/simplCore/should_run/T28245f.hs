-- A variant of T28245d with no join points: `j1` and `j2` are top-level
-- functions.  It should print "a".
--
-- Demand analysis gives `f` a bottoming signature of depth 1 (because `g` is
-- strict and (j1 xs) diverges), and a call demand that says it is always
-- called with two arguments.  The Simplifier trims the recursive call
-- (f ys y) to (case f ys of {}).  But arity analysis cannot see that the RHS
-- of `f`, namely (g (j1 xs)), diverges; and the call demand suggests arity 2.
-- So `tryEtaExpandRhs` must not give `f` an arity greater than the depth of its
-- bottoming signature, else (f ys) becomes a partial application.  See (IDA1)
-- in Note [idArity varies independently of dmdTypeDepth] in GHC.Core.Opt.Arity.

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
f xs = g (j1 xs)
{-# NOINLINE f #-}

j1, j2 :: [Int] -> Int
j1 []     = error "a"
j1 (y:ys) = j2 (f ys y : ys)
j2 []     = error "b"
j2 (z:ys) = if z < 0 then j1 ys else error "c"
{-# NOINLINE j1 #-}
{-# NOINLINE j2 #-}

test :: Int -> Int
test n = h f + h f + n

main :: IO ()
main = do { r <- try (evaluate (test 1))
          ; case r of
              Left (ErrorCall s) -> putStrLn s
              Right n            -> print n }
