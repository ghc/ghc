{-# LANGUAGE GADTs #-}
-- Compile A.hs in one-shot mode with a phase hook that writes the interface
-- after T_HscPostTc, before the code output: with
-- 'GHC.Driver.Main.hscWriteIfaceBeforeCodeGen' (mode "before") or
-- 'GHC.Driver.Main.hscWriteIfaceAfterCafAnalysis' (mode "after"). Check that
-- the interface is there before the object and is not written again. The
-- remaining arguments are ghc flags.
module Main (main) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef
import System.Directory (doesFileExist)
import System.Environment (getArgs)

import GHC
import GHC.Driver.Env (HscEnv, hsc_hooks)
import GHC.Driver.Hooks (Hooks(..))
import GHC.Driver.Main (hscWriteIfaceAfterCafAnalysis, hscWriteIfaceBeforeCodeGen)
import GHC.Driver.Phases (StopPhase(..))
import GHC.Driver.Pipeline (TPhase(..), oneShot, runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook(..))
import GHC.Unit.Module.Status (HscBackendAction)

main :: IO ()
main = do
  libdir : mode : flags <- getArgs
  let write = case mode of
        "before" -> hscWriteIfaceBeforeCodeGen
        _        -> hscWriteIfaceAfterCafAnalysis
  early <- newIORef Nothing
  runGhc (Just libdir) $ do
    dflags0 <- getSessionDynFlags
    logger <- getLogger
    (dflags, _, _) <- parseDynamicFlags logger dflags0 (map noLoc flags)
    _ <- setSessionDynFlags dflags { ghcMode = OneShot, ghcLink = NoLink }
    hsc_env <- getSession
    let hooks = (hsc_hooks hsc_env) { runPhaseHook = Just (hook write early) }
    liftIO $ oneShot hsc_env { hsc_hooks = hooks } NoStop [("A.hs", Nothing)]
  hi <- BS.readFile "A.hi"
  o <- doesFileExist "A.o"
  written <- readIORef early
  putStrLn ("object after the compile: " ++ show o)
  -- A second write would differ in mode "before": the backend's interface at
  -- -O has LFInfo.
  putStrLn ("interface unchanged since the early write: " ++ show (written == Just hi))

hook :: (HscEnv -> HscBackendAction -> IO HscBackendAction)
     -> IORef (Maybe BS.ByteString) -> PhaseHook
hook write early = PhaseHook $ \phase -> case phase of
  T_HscPostTc hsc_env _ _ _ _ -> do
    action <- runPhase phase >>= write hsc_env
    hi <- doesFileExist "A.hi"
    o <- doesFileExist "A.o"
    putStrLn ("before the code output: interface " ++ show hi ++ ", object " ++ show o)
    if hi then BS.readFile "A.hi" >>= writeIORef early . Just else return ()
    return action
  _ -> runPhase phase
