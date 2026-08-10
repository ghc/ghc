-- unloadModules must drop the given modules and everything loaded that
-- refers to them.
--
-- The T27606a scenario; after the reload, unloadModules [A] must also
-- drop B, leaving the loaded set (interactive modules aside) empty.
-- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
module Main where

import Common

import GHC
import GHC.Driver.Backend (bytecodeBackend)
import GHC.Driver.Env (hscInterp)
import GHC.Linker.Loader (unloadModules)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))

import Control.Monad.IO.Class (liftIO)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  writeA 1
  runGhc (Just libdir) $ do
    setup ["B.hs"]
    _ <- load LoadAllTargets
    setContext [ IIDecl (simpleImportDecl (mkModuleName "A"))
               , IIDecl (simpleImportDecl (mkModuleName "B")) ]

    evalInt "g" >>= report "g = f + 1, with f = 1"
    printLoaded "loaded modules"

    liftIO $ writeA 3
    hmi <- recompile libdir (setup ["A.hs"]) "A" pure
    updateHug hmi

    evalInt "g" >>= report "g after A is recompiled with f = 3"
    evalInt "f" >>= report "f"

    hsc <- getSession
    liftIO $ unloadModules (hscInterp hsc) hsc [mi_module (hm_iface hmi)]
    printLoaded "loaded modules after unloadModules [A]"
  where
    setup = setupSession $ \df ->
      df { backend = bytecodeBackend, ghcLink = LinkInMemory }
