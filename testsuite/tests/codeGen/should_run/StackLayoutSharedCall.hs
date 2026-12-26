{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}
-- Common block elimination gives a call that passes no register and returns
-- nothing the shape of an evaluation's: a branch leads to the block of the call
-- and to its continuation, the same code following without the call. But here
-- another branch enters the block of the call too, and its other way leads
-- elsewhere, so that no frame may be set up before the first.
import Control.Monad
import Data.IORef
import GHC.Exts
import GHC.IO (IO(..), unsafePerformIO)
import GHC.IORef (IORef(..))
import GHC.STRef (STRef(..))

ref :: IORef Int
ref = unsafePerformIO (newIORef 0)
{-# NOINLINE ref #-}

bump :: IO ()
bump = modifyIORef' ref (+ 1)
{-# NOINLINE bump #-}

record :: Int -> Int -> IO ()
record a b = modifyIORef' ref (+ (a * 1000 + b))
{-# NOINLINE record #-}

step :: Int -> Int -> Int -> Int -> IO ()
step !z !x !p !q
  | z == 5    = bump >> record p q
  | x == 7    = bump >> record p q
  | otherwise = record p q
{-# NOINLINE step #-}

-- the same with primitive operations, and a result
bump# :: State# RealWorld -> State# RealWorld
bump# s = case ref of
  IORef (STRef v) -> case readMutVar# v s of
    (# s1, I# n #) -> case n +# 1# of
      m -> writeMutVar# v (I# m) s1
{-# NOINLINE bump# #-}

digits :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int #)
digits a b s = (# s, I# (a *# 10# +# b) #)
{-# NOINLINE digits #-}

step# :: Int# -> Int# -> Int# -> Int# -> State# RealWorld
      -> (# State# RealWorld, Int #)
step# z x p q s =
  case z of
    5# -> case bump# s of s1 -> digits p q s1
    _  -> case x of
      7# -> case bump# s of s1 -> digits p q s1
      _  -> digits p q s
{-# NOINLINE step# #-}

main :: IO ()
main = forM_ [(5, 0), (4, 6), (4, 7), (5, 7)] $ \(z@(I# z#), x@(I# x#)) -> do
  step z x 1 2
  r <- IO (step# z# x# 3# 4#)
  n <- readIORef ref
  print (r, n)
