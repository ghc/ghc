-- | The external interpreter replies to Shutdown, but does not exit. Then
-- the GHC session must still end: stopInterp stops the interpreter after a
-- time limit. This program is not -threaded, so waitForProcess would block
-- every Haskell thread, and a timeout around it could not stop it.
module Main (main) where

import System.Environment (getArgs)
import System.IO

import GHC
import GHC.Driver.Session (gopt_set)
import GHC.Settings

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  [libdir] <- getArgs
  ok <- runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    _ <- setSessionDynFlags (gopt_set dflags Opt_ExternalInterpreter)
           { ghcLink = LinkInMemory
           , toolSettings = (toolSettings dflags)
               { toolSettings_pgm_i = "./interp-stop-lingering-iserv" } }
    target <- guessTarget "InterpStopLingeringTH.hs" Nothing Nothing
    setTargets [target]
    load LoadAllTargets
  -- runGhc has returned, so stopInterp has returned.
  putStrLn ("load succeeded: " ++ show (succeeded ok))
