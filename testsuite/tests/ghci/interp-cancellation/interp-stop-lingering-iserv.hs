-- | An external interpreter that does not exit after Shutdown.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import GHCi.Server (defaultServer)

main :: IO ()
main = defaultServer >> forever (threadDelay 1000000)
