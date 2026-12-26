{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}
-- A call of an unknown function with more arguments than one generic apply
-- takes is made in two ways, by the function's arity. A heap check after it
-- returns to the call's continuation by the return address on the stack, which
-- has to be where the continuation's frame has it, whichever call left it there.
import Data.List (foldl')
import GHC.Exts

-- each turn calls g, whose return point needs a deeper frame
deeper :: (Int# -> Int -> (# Int, Int #)) -> (Maybe Int -> Int) -> Int# -> Int
       -> Int
deeper _ _ 0# s = s
deeper f g n  s = case f n s of
  (# p, q #) -> case g (Just p) of
    I# r -> deeper f g (n -# 1#) (if isTrue# (r ># 0#) then p else q)
{-# OPAQUE deeper #-}

-- one turn in three goes round without a call of g
skipping :: (Int# -> Maybe Int -> (# Int, Int #)) -> (Maybe Int -> Int) -> Int#
         -> Maybe Int -> Maybe Int
skipping _ _ 0# s = s
skipping f g n  s = case f n s of
  (# p, q #) ->
    let j = Just p
    in if isTrue# (remInt# n 3# ==# 0#) then skipping f g (n -# 1#) j
       else case g j of
         I# r -> skipping f g (n -# 1#) (if isTrue# (r ># 0#) then j
                                                              else Just q)
{-# OPAQUE skipping #-}

data P = P [Int] [Int] [Int]

-- no loop; the constructor and its fields used after the call
fields :: (Int# -> Int -> Maybe Int) -> P -> Int -> (P, [[Int]])
fields f p@(P a b d) n = case f 3# n of
  Nothing -> (p, [a, b, d])
  Just q  -> (p, [q : a, q : b, q : d])
{-# OPAQUE fields #-}

-- These allocate nothing, so that it is the heap checks after the calls of them
-- that fail.
two :: Int# -> Int -> (# Int, Int #)
two 500000# _ = (# 5, 6 #)
two _       s = (# s, 7 #)
{-# OPAQUE two #-}

twoMaybe :: Int# -> Maybe Int -> (# Int, Int #)
twoMaybe n (Just s) = two n s
twoMaybe _ Nothing  = (# 0, 0 #)
{-# OPAQUE twoMaybe #-}

sign :: Maybe Int -> Int
sign (Just 5) = 1
sign _        = 0
{-# OPAQUE sign #-}

plus :: Int -> Int# -> Int -> Maybe Int
plus k = \i n -> if n > 1000000000 then Nothing else Just (I# i + n + k)
{-# OPAQUE plus #-}

main :: IO ()
main = do
  print (deeper two sign 1000000# 1)
  print (skipping twoMaybe sign 1000000# (Just 1))
  print (foldl' turn 0 [1 .. 100000])
  where
    turn !s n = case fields (plus n) (P [n] [s, 1] [2]) n of
      (P x y z, zs) ->
        (s + sum (map sum zs) + length x + length y + length z) `mod` 1000003
