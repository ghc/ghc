{-# LANGUAGE CPP #-}
module Main (main) where

import A
import Err

main :: IO ()
main = print (a + err)
