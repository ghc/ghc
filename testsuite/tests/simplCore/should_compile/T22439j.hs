module T22439j where

data T = A | B

loop :: Int -> Int -> Int -> T
loop a b n
  | n > 100   = error (show a ++ show b)
  | otherwise = loop a b (case loop a b (n+1) of { A -> 1; B -> 2 })
