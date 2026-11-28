-- BadOk1.hs with another body, same interface at -O0.
module Bad (bad) where

import A2

c_f :: Int -> Int
c_f = (+ 2)

bad :: Int -> Int
bad x = c_f x + val2
