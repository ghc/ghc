-- Code before data types: the constructors' descriptions (string literals
-- with local symbols) come after the native code generator has worked on
-- the groups before them. See Note [The native code generator's uniques].
module DataLib (Shape(..), Op(..), Expr(..), area, eval, build) where

data Shape = Circle Double | Rect Double Double | Tri Double Double Double
  deriving Show

data Op = Add | Sub | Mul | Neg
  deriving (Show, Eq, Enum, Bounded)

data Expr = Lit Int | Bin Op Expr Expr | Un Op Expr
  deriving Show

area :: Shape -> Double
area (Circle r)  = 3 * r * r
area (Rect w h)  = w * h
area (Tri a b c) = let s = (a + b + c) / 2 in sqrt (s * (s - a) * (s - b) * (s - c))

eval :: Expr -> Int
eval (Lit n)     = n
eval (Bin o a b) = case o of
  Add -> eval a + eval b
  Sub -> eval a - eval b
  Mul -> eval a * eval b
  Neg -> negate (eval a)
eval (Un o a)    = case o of
  Neg -> negate (eval a)
  _   -> eval a

build :: Int -> Expr
build 0 = Lit 1
build n = Bin (toEnum (n `mod` 3)) (build (n - 1)) (Un Neg (Lit n))

data Tree a = Leaf | Node (Tree a) a (Tree a)
  deriving Show
