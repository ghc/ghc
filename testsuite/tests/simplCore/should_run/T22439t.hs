{-# LANGUAGE TypeFamilies #-}
module Main where

type family F a
type instance F Int = Int -> Int

-- The type of `go` has one visible arrow, but for a while it has a
-- bottoming demand signature with two demands (it becomes a join point,
-- with the lambda in its body).  Arity analysis must not conclude that
-- (go z) is bottom, and hence that (h x z) is.
-- See (AT3) in Note [Arity trimming] in GHC.Core.Opt.Arity

h :: Int -> [Int] -> F Int
h x z = let go :: [Int] -> F Int
            go []     = \y -> error (show (x + y + length z))
            go (_:ns) = go ns
        in go z
{-# NOINLINE h #-}

k :: Int -> Int
k y = h y [1,2] `seq` (y + 1)
{-# NOINLINE k #-}

main :: IO ()
main = print (k 5)
