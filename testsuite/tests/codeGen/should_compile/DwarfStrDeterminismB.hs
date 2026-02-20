module DwarfStrDeterminismB (mean, product') where

import DwarfStrDeterminismA

mean :: [Int] -> Int
mean xs = total xs `div` max 1 (count xs)

product' :: [Int] -> Int
product' = go 1
  where
    go acc []     = acc
    go acc (x:xs) = go (acc * x) xs
