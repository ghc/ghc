{-# LANGUAGE TypeData, BangPatterns #-}
module T22439m (g) where

type data T

f :: T -> Int
f !_ = 3
{-# OPAQUE f #-}

g :: T -> Bool
g v = f v == 3
