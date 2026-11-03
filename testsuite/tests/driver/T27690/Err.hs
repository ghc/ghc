{-# LANGUAGE CPP #-}
module Err (err) where

import A

err :: Int
err = a + True
