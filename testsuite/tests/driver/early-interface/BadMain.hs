module Main (main) where

import BadDep

main :: IO ()
main = print (badDep 1)
