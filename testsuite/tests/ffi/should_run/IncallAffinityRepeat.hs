module IncallAffinityRepeat (capTest) where

import Control.Concurrent

foreign export ccall "capTest" capTest :: IO Int

capTest :: IO Int
capTest = fst <$> (threadCapability =<< myThreadId)
