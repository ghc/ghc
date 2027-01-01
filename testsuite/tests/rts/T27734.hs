{-# LANGUAGE MagicHash, UnboxedTuples #-}

-- markWeakPtrList should not keep an explicitly finalized weak pointer
-- alive for an extra collection (#27734).
import GHC.Exts (mkWeakNoFinalizer#)
import GHC.IO (IO(..))
import GHC.Weak (Weak(..), deRefWeak, finalize, mkWeak)
import System.Mem (performBlockingMajorGC)

-- Use the Weak# itself as the key. Using mkWeak on the lifted Weak
-- wrapper would only tell us whether the wrapper was collected.
observe :: Weak a -> IO (Weak ())
observe (Weak key) = IO $ \s ->
  case mkWeakNoFinalizer# key () s of
    (# s', w #) -> (# s', Weak w #)

-- Let the last strong reference to the finalized Weak# go out of scope.
{-# NOINLINE observeDropped #-}
observeDropped :: IO (Weak ())
observeDropped = do
  key <- mkWeak () () Nothing
  observer <- observe key
  finalize key
  pure observer

main :: IO ()
main = do
  -- Start with a fresh nursery so that we finalize both keys before
  -- they can reach the non-moving collector's own weak pointer list.
  performBlockingMajorGC
  key <- mkWeak () () Nothing
  kept <- observe key
  finalize key
  dropped <- observeDropped
  performBlockingMajorGC

  -- If markWeakPtrList evacuated both DEAD_WEAKs, both observers would
  -- have live keys in tidyWeakList. Only the key we still hold should live.
  print =<< deRefWeak dropped
  print =<< deRefWeak kept
  print =<< deRefWeak key
