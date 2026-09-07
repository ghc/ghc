{-# LANGUAGE TemplateHaskell #-}

module T27332 where

import T25197_TH
import GHC.Exts (SPEC(..))

-- Forced specialisation at the default argument limit should not warn.
-- T25197 checks that exceeding the limit still produces a warning.
foo :: [a] -> Int
foo = go SPEC
  where
    go :: SPEC -> [a] -> Int
    go s []     = s `seq` 0
    go s (_:xs) = 1 + go s xs

main :: IO ()
main = print $ foo $(gen 1024)
