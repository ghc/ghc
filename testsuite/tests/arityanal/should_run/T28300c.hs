{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- With -fpedantic-bottoms we must not eta-expand f to arity 2, because
-- the scrutinee (check x) might diverge; so (f undefined) `seq` () must
-- diverge.  The branches are dead ends (woo diverges when given two
-- arguments), which tempted GHC to eta-expand anyway (#28300).
-- See (PB3) in Note [Pedantic bottoms] in GHC.Core.Opt.Arity.

import Control.Exception

woo :: Int -> Int -> a
woo a b = error ("woo" ++ show (a+b))
{-# NOINLINE woo #-}

check :: Int -> Bool
check n = n > 3
{-# NOINLINE check #-}

f :: Int -> Int -> a
f x = case check x of
        True  -> woo x
        False -> woo (x+1)

main :: IO ()
main = do { r <- try (evaluate ((f undefined :: Int -> ()) `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
