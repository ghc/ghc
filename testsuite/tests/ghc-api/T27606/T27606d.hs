-- Foreign stubs across a reload.
--
-- The capi import generates a C wrapper, so evaluating use runs Haskell ->
-- stub object -> libm. The module's bytecode carries the compiled stub
-- object. The replacement's stub defines the same C symbol; on a static
-- interpreter this only resolves because the old stub's symbols were
-- purged first. Finally unloadModules [C] drops the module and its stubs.
-- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
module Main where

import Common

import GHC
import GHC.Driver.Backend (bytecodeBackend)
import GHC.Driver.Env (hscInterp)
import GHC.Linker.Loader (unloadModules)
import GHC.Linker.Types
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))

import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import System.Directory (copyFile)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  writeC 1
  runGhc (Just libdir) $ do
    setup ["C.hs"]
    _ <- load LoadAllTargets
    setContext [ IIDecl (simpleImportDecl (mkModuleName "C")) ]

    evalInt "use" >>= report "use = round (cos 0) + 1"

    liftIO $ writeC 2
    hmi <- recompile libdir (setup ["C.hs"]) "C" rescueForeigns
    updateHug hmi

    evalInt "use" >>= report "use after C is recompiled with + 2"

    hsc <- getSession
    liftIO $ unloadModules (hscInterp hsc) hsc [mi_module (hm_iface hmi)]
    printLoaded "loaded modules after unloadModules [C]"
  where
    setup = setupSession $ \df ->
      df { backend = bytecodeBackend, ghcLink = LinkInMemory }

writeC :: Int -> IO ()
writeC n = writeFile "C.hs" $ unlines
  [ "{-# LANGUAGE CApiFFI #-}"
  , "module C where"
  , "import Foreign.C.Types"
  , "foreign import capi \"math.h cos\" c_cos :: CDouble -> CDouble"
  , "use :: Int"
  , "use = round (c_cos 0) + " ++ show n
  ]

-- Stub objects are temp files of the session that compiled them, and the
-- second session deletes its temp files on exit. Copy them next to the
-- test files and point the linkable at the copies.
rescueForeigns :: HomeModInfo -> IO HomeModInfo
rescueForeigns hmi = do
  bc <- traverse (traverse go) (homeMod_bytecode (hm_linkable hmi))
  pure hmi { hm_linkable = (hm_linkable hmi) { homeMod_bytecode = bc } }
  where
    go mbc = do
      fps <- forM (zip [0 :: Int ..] (gbc_foreign_files mbc)) $ \(i, fp) -> do
        let dst = "stub_" ++ show i ++ ".o"
        copyFile fp dst
        pure dst
      pure mbc { gbc_foreign_files = fps }
