-- Bad.hs without the failing stub, same interface as Bad.hs at -O0.
module Bad (bad) where

import A2

c_f :: Int -> Int
c_f = (+ 1)

bad :: Int -> Int
bad x = c_f x + val2
