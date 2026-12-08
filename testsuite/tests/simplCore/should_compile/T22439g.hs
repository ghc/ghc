module T22439g where

-- Exitify must not abstract an exit join point over the dead-end local
-- function `loop`: see (BF5) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels

import Control.Concurrent.MVar
import Data.IORef

f :: IORef Int -> MVar () -> MVar () -> Int -> IO ()
f ref mv1 mv2 = go
  where
    go :: Int -> IO ()
    go n = do
      let loop :: MVar () -> IO ()
          loop v = do { takeMVar v; modifyIORef' ref (+n); loop v }
      case n of
        0 -> loop mv1 >> putStrLn "a"
        1 -> loop mv2 >> putStrLn "b"
        2 -> return ()
        _ -> go (n-3)
