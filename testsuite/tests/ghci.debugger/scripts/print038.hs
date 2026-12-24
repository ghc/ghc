{-# LANGUAGE UnboxedTuples #-}
module Print038 where

data T b = MkT (# Bool, b #)

t :: T Char
t = MkT (# True, 'c' #)

f :: a -> Bool
f x = const False x -- const just to bring x into scope
