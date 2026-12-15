{-# LANGUAGE MagicHash #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module T28300ha where

import GHC.Exts

woo :: Int# -> Int -> a
woo a b = error ("woo" ++ show (I# a + b))
{-# NOINLINE woo #-}

check# :: Int -> Int#
check# (I# n) = if isTrue# (n ># 3#) then n else error "check"
{-# NOINLINE check# #-}

f :: Int -> Int -> a
f x = woo (check# x)
