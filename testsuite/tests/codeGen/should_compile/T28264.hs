module T28264 (f, g) where

-- Procedures for .debug_frame to have a CIE and FDEs; see the T28264 rule
-- in the Makefile.

f :: Int -> Int
f x = x * x + 1

g :: [Int] -> Int
g = sum . map f
