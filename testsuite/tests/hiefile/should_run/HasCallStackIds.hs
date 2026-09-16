{-# LANGUAGE DataKinds #-}
module Main where

import TestUtils
import GHC.Stack
import GHC.TypeLits
import Data.Proxy

callee :: HasCallStack => Int
callee = length (prettyCallStack callStack)

caller :: HasCallStack => Int
caller = callee
--       ^

sym :: String
sym = symbolVal (Proxy :: Proxy "hello")
--    ^

points :: [(Int, Int)]
points = [(13,10), (17,7)]

main :: IO ()
main = do
  (df, hf) <- readTestHie "HasCallStackIds.hie"
  let refmap = generateReferencesMap $ getAsts $ hie_asts hf
  mapM_ (explainEv df hf refmap) points
