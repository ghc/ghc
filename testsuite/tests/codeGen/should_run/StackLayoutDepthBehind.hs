{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts

-- Recursions behind a loop that has a frame, by a known call (known),
-- an evaluation (thunk) and a call of an unknown function (unknown).  The loop
-- keeps nine invariants in slots and the recursion needs one variable of them,
-- or one beside them: it must have the oldest slot (Note [Frames of loops]
-- in GHC.Cmm.LayoutStack), or every level holds the slots of the dead ones, and
-- the stack grows beyond the test's limit.

step :: Int# -> Int# -> Int#
step a b = (a *# 3#) +# b
{-# NOINLINE step #-}

known :: Int# -> Int# -> Int#
known 0# a = a
known n  a = loop 2# a (n +# 1#) (n +# 2#) (n +# 3#) (n *# 4#) (n *# 5#)
                  (n *# 6#) (n *# 7#) (n +# 8#)
  where
    loop 0# x p q r s t u v w =
      case known (n -# 1#) (x +# p +# q +# r +# s +# t +# u +# v +# w) of
        y -> y +# n
    loop i  x p q r s t u v w =
      case step x (p +# q +# r +# s +# t +# u +# v +# w) of
        x' -> loop (i -# 1#) x' p q r s t u v w
{-# NOINLINE known #-}

unknown :: (Int -> Int) -> Int# -> Int# -> Int
unknown k n a = loop 2# a (n +# 1#) (n +# 2#) (n +# 3#) (n *# 4#) (n *# 5#)
                     (n *# 6#) (n *# 7#) (n +# 8#)
  where
    loop 0# x p q r s t u v w =
      case k (I# (x +# p +# q +# r +# s +# t +# u +# v +# w)) of
        I# y -> I# (y +# n)
    loop i  x p q r s t u v w =
      case step x (p +# q +# r +# s +# t +# u +# v +# w) of
        x' -> loop (i -# 1#) x' p q r s t u v w
{-# NOINLINE unknown #-}

thunk :: [Int] -> Int# -> Int# -> Int
thunk _  0# a = I# a
thunk ys n  a = loop 2# a (n +# 1#) (n +# 2#) (n +# 3#) (n *# 4#) (n *# 5#)
                     (n *# 6#) (n *# 7#) (n +# 8#)
  where
    loop 0# x p q r s t u v w = case ys of
      I# y : _ -> I# (y +# n)
      []       -> I# (x +# p +# q +# r +# s +# t +# u +# v +# w)
    loop i  x p q r s t u v w =
      case step x (p +# q +# r +# s +# t +# u +# v +# w) of
        x' -> loop (i -# 1#) x' p q r s t u v w
{-# NOINLINE thunk #-}

throughUnknown :: Int -> Int -> Int
throughUnknown 0 x        = x
throughUnknown (I# n) (I# x) = unknown (throughUnknown (I# (n -# 1#))) n x
{-# NOINLINE throughUnknown #-}

throughThunk :: Int -> [Int]
throughThunk 0      = []
throughThunk (I# n) = [thunk (throughThunk (I# (n -# 1#))) n 1#]
{-# NOINLINE throughThunk #-}

main :: IO ()
main = do
  print (I# (known 20000# 1#))
  print (throughUnknown 20000 1)
  print (sum (throughThunk 20000))
