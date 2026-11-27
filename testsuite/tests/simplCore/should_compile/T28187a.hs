{-# OPTIONS_GHC -O -fno-cpr-anal #-}

module T28187a where

f :: Int -> Int
f x = error ("boom" ++ show x)
{-# OPAQUE f #-}
