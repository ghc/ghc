module T28165 where

data T = A Int | B

f :: T -> Int
f (A n) = n + 1
f B     = 0
