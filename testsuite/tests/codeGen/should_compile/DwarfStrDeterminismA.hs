module DwarfStrDeterminismA (total, count) where

-- Compiled before DwarfStrDeterminismB in the --make half of the test, so
-- that the strings the two modules share (the subprogram name "go", the
-- producer and compilation directory) are first created here.

total :: [Int] -> Int
total = go 0
  where
    go acc []     = acc
    go acc (x:xs) = go (acc + x) xs

count :: [a] -> Int
count = go 0
  where
    go n []     = n
    go n (_:xs) = go (n + 1) xs
