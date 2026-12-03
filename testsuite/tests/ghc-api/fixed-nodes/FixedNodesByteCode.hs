-- | A fixed node (a module that only has build products, no source) whose
-- bytecode is only available as a .gbc file, not as Core in its interface.
-- In make mode the fixed node's linkable must come from the .gbc file:
-- FixedBCA.o is corrupted, so linking the object file would fail.
module Main where

import GHC
import GHC.Driver.Session
import GHC.Driver.Monad (liftIO)
import GHC.Driver.Make (load', summariseSourceFile, defaultSourceFileOptions, SummariseResult(..))
import GHC.Driver.Messager (batchMsg)
import GHC.Driver.Env (hscSetActiveUnitId)
import GHC.Data.OsPath (unsafeEncodeUtf)
import GHC.Types.Error (mkUnknownDiagnostic)
import GHC.Unit.Home (GenHomeUnit(..))
import GHC.Unit.Module.Graph
import GHC.Unit.Module.ModNodeKey
import GHC.Unit.Module.ModSummary
import GHC.Unit.Types
import System.Environment

main :: IO ()
main = do
  [libdir] <- getArgs
  runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    _ <- setSessionDynFlags (gopt_set dflags Opt_UseBytecodeRatherThanObjects)
    hsc_env <- getSession
    setSession (hscSetActiveUnitId mainUnitId hsc_env)

    msA <- summarise "FixedBCA.hs"
    msB <- summarise "FixedBCB.hs"
    let fixedA = ModuleNodeFixed (msKey msA) (ms_location msA) { ml_hs_file_ospath = Nothing }
        graph = mkModuleGraph
          [ ModuleNode [] fixedA
          , ModuleNode [mkNormalEdge (NodeKey_Module (msKey msA))] (ModuleNodeCompile msB)
          ]
    res <- load' Nothing LoadAllTargets mkUnknownDiagnostic (Just batchMsg) graph
    liftIO $ putStrLn $ case res of
      Succeeded -> "Compilation succeeded!"
      Failed    -> "Compilation failed!"
  where
    summarise :: FilePath -> Ghc ModSummary
    summarise file = do
      hsc_env <- getSession
      SummariseFound ms <- liftIO $
        summariseSourceFile hsc_env (DefiniteHomeUnit mainUnitId Nothing)
          defaultSourceFileOptions (unsafeEncodeUtf file)
      return ms
