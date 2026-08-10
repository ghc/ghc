-- Stale bytecode must not survive a change to a dependency.
--
-- Load B (g = f + 1) and evaluate g. Recompile A with f = 3 in a second
-- session and put the result into the home unit graph, while the loader
-- still holds the old A. Evaluating g again must give the new value.
-- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
module Main where

import Common

import GHC
import GHC.Driver.Backend (bytecodeBackend)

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

    liftIO $ writeA 3
    recompile libdir (setup ["A.hs"]) "A" pure >>= updateHug

    evalInt "g" >>= report "g after A is recompiled with f = 3"
    evalInt "f" >>= report "f"
  where
    setup = setupSession $ \df ->
      df { backend = bytecodeBackend, ghcLink = LinkInMemory }
