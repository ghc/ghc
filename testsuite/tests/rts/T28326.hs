{-# LANGUAGE MagicHash, UnboxedTuples #-}
import Control.Exception (evaluate)
import Control.Monad (replicateM)
import Data.Array.Byte (ByteArray (..))
import GHC.Compact (compact)
import GHC.Exts (newByteArray#, unsafeFreezeByteArray#)
import GHC.IO (IO (..))
import GHC.Stats
import System.Mem (performBlockingMajorGC)

main :: IO ()
main = do
     -- Create a large ByteArray (a large object)
     arr <- IO $ \s -> case newByteArray# 800000# s of
       (# s', a #) -> case unsafeFreezeByteArray# a s' of
         (# s'', b #) -> (# s'', ByteArray b #)
     -- Create a compact region
     c <- compact (replicate 100000 (1 :: Int))
     -- Push them into the non-moving generation
     replicateM 100 performBlockingMajorGC
     -- Let's check memory usage
     s <- getRTSStats
     let g = gc s
         live = gcdetails_live_bytes g
         objs = gcdetails_large_objects_bytes g + gcdetails_compact_bytes g
     -- print (live, objs)
     -- we should not double count these!
     putStrLn $ if live > 3 * objs `div` 2 then "BAD" else "GOOD"
     -- Keep the objects alive
     _ <- evaluate arr
     _ <- evaluate c
     pure ()
