module Main (main) where

-- Nested lazy filters: the evaluation of the list in the loop of dropKey leads
-- back to that loop, once for each filter, and each level holds the frame of
-- that evaluation.  The loop has a frame as deep as the call of f needs, across
-- which all fields of a record are live, and the evaluation needs one variable:
-- its frame must be trimmed (Note [Frames of loops] in GHC.Cmm.LayoutStack), or
-- the stack grows over four times as deep, beyond the test's limit.

data R = R { key, _1, _2, _3, _4, _5, _6, _7, _8, _9, _10, _11 :: Int }

f :: Int -> Int
f x = x + 1
{-# NOINLINE f #-}

dropKey :: Int -> [R] -> [R]
dropKey n (r@(R a b c d e g h i j k l m) : rs)
  | a == n = dropKey n rs
  | b == 77 = case f a of
      y | y + a + b + c + d + e + g + h + i + j + k + l + m == 5
            -> dropKey (n + y) rs
        | otherwise -> dropKey n rs
  | otherwise = r : dropKey n rs
dropKey _ [] = []
{-# NOINLINE dropKey #-}

nest :: Int -> [R] -> [R]
nest 0 rs = rs
nest n rs = nest (n - 1) (dropKey n rs)
{-# NOINLINE nest #-}

record :: Int -> R
record a = R a 1 2 3 4 5 6 7 8 9 10 11
{-# NOINLINE record #-}

-- Here the evaluation needs all but one word of the loop's frame, and that word
-- must not stay either: a thunk of keep leads back to the evaluation at once.

keep :: (a -> Bool) -> [a] -> [a]
keep p (x : xs)
  | p x = x : keep p xs
  | otherwise = keep p xs
keep _ [] = []
{-# NOINLINE keep #-}

nestKeep :: Int -> [Int] -> [Int]
nestKeep 0 xs = xs
nestKeep n xs = nestKeep (n - 1) (keep (/= n) xs)
{-# NOINLINE nestKeep #-}

main :: IO ()
main = do
  print (sum (map key (nest 40000 (map record [0, 40001, 40002]))))
  print (sum (nestKeep 145000 [0, 1, 145001]))
