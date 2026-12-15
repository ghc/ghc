{-# OPTIONS_GHC -fpedantic-bottoms #-}
module T28300da (f) where

-- See T28300d.hs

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
