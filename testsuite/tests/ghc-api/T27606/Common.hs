{-# LANGUAGE LambdaCase #-}

-- Helpers shared by the T27606 tests.
module Common
  ( writeA
  , setupSession
  , recompile
  , updateHug
  , evalInt
  , report
  , printLoaded
  ) where

import GHC
import GHC.Driver.Env (hscInterp, hsc_HUG, hsc_home_unit, hsc_NC)
import GHC.Linker.Loader (getLoaderState)
import GHC.Linker.Types (LoaderState (..))
import GHC.Unit.Home (mkHomeModule)
import GHC.Unit.Home.Graph (addHomeModInfoToHug, lookupHugByModule)
import GHC.Unit.Home.ModInfo (HomeModInfo)
import GHC.Unit.Module.Env (moduleEnvKeys)
import GHC.Unit.Types (isInteractiveModule)

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Unsafe.Coerce (unsafeCoerce)

writeA :: Int -> IO ()
writeA n = writeFile "A.hs" ("module A where\nf :: Int\nf = " ++ show n ++ "\n")

setupSession :: (DynFlags -> DynFlags) -> [String] -> Ghc ()
setupSession flags targets = do
  df <- getSessionDynFlags
  _ <- setSessionDynFlags (flags df)
  ts <- mapM (\t -> guessTarget t Nothing Nothing) targets
  setTargets ts

-- | Compile a module in a second session and hand back its HomeModInfo. The
-- second session shares our name cache, so the Names in the result are our
-- Names. The last argument runs before the second session exits.
recompile
  :: FilePath -> Ghc () -> String -> (HomeModInfo -> IO HomeModInfo)
  -> Ghc HomeModInfo
recompile libdir setup name post = do
  nc <- hsc_NC <$> getSession
  liftIO $ runGhc (Just libdir) $ do
    getSession >>= \h -> setSession h { hsc_NC = nc }
    setup
    ok <- load LoadAllTargets
    when (failed ok) $ error "recompile: load failed"
    hsc <- getSession
    let m = mkHomeModule (hsc_home_unit hsc) (mkModuleName name)
    liftIO (lookupHugByModule m (hsc_HUG hsc)) >>= \case
      Just hmi -> liftIO (post hmi)
      Nothing -> error "recompile: module not in the home package table"

updateHug :: HomeModInfo -> Ghc ()
updateHug hmi = do
  hsc <- getSession
  liftIO $ addHomeModInfoToHug hmi (hsc_HUG hsc)

evalInt :: String -> Ghc Int
evalInt e = unsafeCoerce <$> compileExpr e

-- | Print a value with a description of what it is.
report :: Show a => String -> a -> Ghc ()
report what x = liftIO $ putStrLn (what ++ ": " ++ show x)

-- | Report the loaded bytecode modules, interactive modules aside.
printLoaded :: String -> Ghc ()
printLoaded what = do
  hsc <- getSession
  st <- liftIO $ getLoaderState (hscInterp hsc) >>= \case
    Nothing -> error "loader not initialised"
    Just st -> pure st
  report what [ moduleNameString (moduleName m)
              | m <- moduleEnvKeys (bcos_loaded st)
              , not (isInteractiveModule m) ]
