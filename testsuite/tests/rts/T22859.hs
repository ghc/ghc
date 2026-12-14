{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

import Control.Concurrent
import Control.Exception
import Control.Monad
import GHC.Conc
  (TVar, atomically, newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import GHC.Exts
import GHC.IO (IO (..))
import System.Mem
import System.Mem.Experimental

-- The handler runs in its own thread, and nothing says when that thread runs
-- relative to the worker. So only main prints, after it has waited for both.

-- | Allocate 900K and let other threads run.
step :: IO ()
step = do
  IO (\s -> case newByteArray# 900000# s of (# s', _ #) -> (# s', () #))
  yield

-- | Run a worker under an allocation limit of 1M and say how it ended.
runWorker :: IO () -> IO String
runWorker work = do
  result <- newEmptyMVar
  _ <- forkIO $ do
    r <- try $ do
      setAllocationCounter 1_000_000
      enableAllocationLimit
      work
    putMVar result $ case r of
      Left AllocationLimitExceeded -> "killed"
      Right () -> "finished"
  takeMVar result

-- | Count a run of the handler. Returns the new count.
tick :: TVar Int -> IO Int
tick runs = atomically $ do
  n <- (+ 1) <$> readTVar runs
  writeTVar runs n
  pure n

-- | Run a worker, wait for the expected number of handler runs and report.
section :: String -> Int -> (TVar Int -> IO ()) -> (TVar Int -> IO ()) -> IO ()
section name expectedRuns setup work = do
  runs <- newTVarIO 0
  setup runs
  outcome <- runWorker (work runs)
  atomically $ readTVar runs >>= \n -> when (n < expectedRuns) retry
  n <- readTVarIO runs
  putStrLn $ name ++ ": worker " ++ outcome ++ ", handler runs: " ++ show n

main :: IO ()
main = do
  let setHandler kill handler runs =
        setGlobalAllocationLimitHandler kill (Just (handler runs))
      -- Workers that are to be killed run until that happens.
      untilKilled _ = forever step
      -- 30 steps would hit the limit many times over, were it still enabled.
      thirtySteps _ = replicateM_ 30 step

  section "default behaviour" 0 (\_ -> pure ()) untilKilled

  section "just count" 1
    (setHandler DontKillOnAllocationLimit $ \runs _ -> void (tick runs))
    thirtySteps

  -- The handler re-enables the limit after its first two runs.
  section "count and re-enable twice" 3
    (setHandler DontKillOnAllocationLimit $ \runs tid -> do
      n <- tick runs
      when (n < 3) $ do
        setAllocationCounterFor 1_000_000 tid
        enableAllocationLimitFor tid)
    (\runs -> let go = step >> readTVarIO runs >>= \n -> when (n < 3) go in go)

  section "kill from the handler" 1
    (setHandler DontKillOnAllocationLimit $ \runs tid -> do
      throwTo tid AllocationLimitExceeded
      void (tick runs))
    untilKilled

  section "do nothing" 0
    (\_ -> setGlobalAllocationLimitHandler DontKillOnAllocationLimit Nothing)
    thirtySteps

  -- This is possible to handle using an exception handler instead.
  section "kill and count" 1
    (setHandler KillOnAllocationLimit $ \runs _ -> void (tick runs))
    untilKilled
