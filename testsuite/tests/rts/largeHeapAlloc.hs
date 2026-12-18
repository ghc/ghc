{-# LANGUAGE GHCForeignImportPrim, MagicHash, UnboxedTuples, UnliftedFFITypes #-}
-- Allocate through ordinary heap checks with nursery chunks (-A16m -n64k)
-- and check that
--  * the allocation counter stays accurate to about 4 kB
--  * a GC happens only when the whole -A area is used.
module Main (main) where

import Control.Monad (when)
import GHC.Conc (getAllocationCounter)
import GHC.Exts
import GHC.IO
import GHC.RTS.Flags
import GHC.Stats

foreign import prim "blockSizezh" blockSize# :: (# #) -> Int#

blockSize :: Int
blockSize = I# (blockSize# (# #))

-- Small objects: an exact fraction of a block, so a whole number of them fills a block.
-- The count is arbitrary; it only has to leave each object larger than a byte array header.
smallsPerBlock :: Int
smallsPerBlock = 16

small :: Int
small = blockSize `div` smallsPerBlock

foreign import prim "allocHeapzh"
  allocHeap# :: Int# -> State# RealWorld -> (# State# RealWorld, ByteArray# #)

allocHeap :: Int -> IO ()
allocHeap (I# n) = IO $ \s -> case allocHeap# n s of (# s', _ #) -> (# s', () #)

-- 20000 times: one object of size big (if non-zero), then k small objects.
run :: String -> Int -> Int -> IO ()
run name big k = do
  s0 <- getRTSStats
  c0 <- getAllocationCounter
  let smalls :: Int -> IO ()
      smalls 0 = pure ()
      smalls j = allocHeap small >> smalls (j - 1)
      loop :: Int -> IO ()
      loop 0 = pure ()
      loop i = do
        when (big > 0) (allocHeap big)
        smalls k
        loop (i - 1)
  loop 20000
  c1 <- getAllocationCounter
  s1 <- getRTSStats
  let allocated = 20000 * (big + small * k)
      excess = fromIntegral (c0 - c1) - allocated
      gcCount = fromIntegral (gcs s1 - gcs s0)
  when (abs excess > 4 * blockSize) $
    putStrLn (name ++ ": allocation counter off by " ++ show excess ++ " bytes")
  -- The number of expected gcs should be in a certain range. We accept fewer GCs
  -- In theory, we *expect* only @allocated `div` (16 * 1024 * 1024)@ GCs (where 16 comes from @-A16m@).
  -- However, there are other legitimate triggers for GC, such as when large objects are allocated.
  area <- (* blockSize) . fromIntegral . minAllocAreaSize <$> getGCFlags
  when (gcCount > 2 * (allocated `div` area)) $
    putStrLn (name ++ ": " ++ show gcCount ++ " GCs")

main :: IO ()
main = do
  -- The two-block object exactly fills the block group added for it, and the
  -- small ones fit in the next block, so every iteration uses one ordinary
  -- block and the end of each chunk is always met by the large allocation.
  run "large" (2 * blockSize) (smallsPerBlock - 1)
  -- Exactly one block per iteration, so the end of each chunk is met by an
  -- ordinary block refill.
  run "small" 0 smallsPerBlock
