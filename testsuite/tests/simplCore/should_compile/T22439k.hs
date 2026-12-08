{-# LANGUAGE EmptyCase #-}
module T22439k where
import Data.Void

f :: Bool -> Int
f b = case absurd (if b then error "a" else error "b") of
        (x, y) -> x + y + x * y + x - y + x * x + y * y + x * 2 + y * 3
