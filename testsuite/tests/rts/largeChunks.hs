{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- Going over the large object limit must cause a GC, not take a new nursery chunk.
import Foreign
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Stats
import System.Mem

foreign import ccall "&next_nursery" nextNursery :: Ptr Word

big :: IO ()
big = IO (\s -> case newByteArray# 70000000# s of (# s1, _ #) -> (# s1, () #))
{-# NOINLINE big #-}

deep :: Int# -> Int#          -- needs stack, allocates no heap
deep 0# = 0#
deep n = 1# +# deep (n -# 1#)
{-# NOINLINE deep #-}

main = do
  performMajorGC
  g0 <- gcs <$> getRTSStats
  n0 <- peek nextNursery
  big                          -- now over the limit, not yet noticed
  n1 <- case deep 20000# of 20000# -> peek nextNursery; _ -> error "deep"
  g1 <- gcs <$> getRTSStats
  putStrLn ("chunks taken: " ++ show (toInteger n1 - toInteger n0) ++ "  GCs: " ++ show (g1-g0))
