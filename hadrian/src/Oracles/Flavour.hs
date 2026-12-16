{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE TypeFamilies #-}

module Oracles.Flavour
  ( oracles
  , askDynGhcPrograms
  , askGhcProfiled
  , askCompileMode
  ) where

import Data.Version (Version, parseVersion, showVersion)
import System.Exit (ExitCode (..))
import Text.ParserCombinators.ReadP (readP_to_S)
import qualified Development.Shake as Shake

import Base
import Builder
import CommandLine (CompileMode (..), compileModeString)
import Flavour
import Hadrian.Semaphore (jobServerCompatible)
import Settings (flavour, getCompileMode)
import Oracles.Setting

newtype DynGhcPrograms =
  DynGhcPrograms Stage deriving (Show, Eq, Hashable, Binary, NFData, Typeable)

type instance RuleResult DynGhcPrograms = Bool

newtype GhcProfiled =
  GhcProfiled Stage deriving (Show, Eq, Hashable, Binary, NFData)
type instance RuleResult GhcProfiled = Bool

-- | How to compile Haskell modules with the compiler of the given stage.
-- See Note [GHC make mode] in "Rules.Compile".
newtype StageCompileMode =
  StageCompileMode Stage deriving (Show, Eq, Hashable, Binary, NFData)
type instance RuleResult StageCompileMode = CompileMode

-- | The version(s) of @semaphore-compat@ in the boot compiler's global package
-- database. This is the library its @-jsem@ implementation is built against.
newtype BootSemaphoreCompat =
  BootSemaphoreCompat () deriving (Show, Eq, Hashable, Binary, NFData)
type instance RuleResult BootSemaphoreCompat = [Version]

oracles :: Rules ()
oracles = do
  void $ addOracle $ \(DynGhcPrograms stage) -> do
    cross <- crossStage stage
    from_flavour <- flip dynamicGhcPrograms stage =<< flavour
    return (from_flavour && not cross)
  void $ addOracle $ \(GhcProfiled stage) ->
    ghcProfiled <$> flavour <*> pure (succStage stage)
  void $ addOracle $ \(BootSemaphoreCompat ()) -> do
    ghcPkg <- builderPath (GhcPkg Dependencies stage0Boot)
    (Exit code, Stdout out, Stderr (_ :: String)) <- Shake.cmd ghcPkg
        ["--global", "--simple-output", "field", "semaphore-compat", "version"]
    return $ if code /= ExitSuccess then [] else
        [ v | w <- words out, (v, "") <- readP_to_S parseVersion w ]
  void $ addOracle $ \(StageCompileMode stage) -> do
    wanted <- getCompileMode
    if wanted == CompileOneShot then return CompileOneShot else case stage of
      -- Compilers built in-tree use the same @semaphore-compat@ as Hadrian.
      Stage0 {} -> do
        vs <- askOracle (BootSemaphoreCompat ())
        let ok = not (null vs) && jobServerCompatible (maximum vs)
        unless ok $ putInfo $ unwords
          [ "| Note: --compile-mode=" ++ compileModeString wanted
          , "is not used for", show stage, "because the"
          , "boot compiler's -jsem protocol (semaphore-compat"
          , intercalate "," (map showVersion vs) ++ ") is incompatible with"
          , "Hadrian's jobserver. Falling back to one-shot mode." ]
        return $ if ok then wanted else CompileOneShot
      _ -> return wanted

askDynGhcPrograms :: Stage -> Action Bool
askDynGhcPrograms s = askOracle $ DynGhcPrograms s

askGhcProfiled :: Stage -> Action Bool
askGhcProfiled s = askOracle $ GhcProfiled s

-- | How should Haskell modules be compiled in this stage? This is the mode
-- requested by the user, unless the compiler of the stage doesn't support it.
-- See Note [GHC make mode] in "Rules.Compile".
askCompileMode :: Stage -> Action CompileMode
askCompileMode s = askOracle $ StageCompileMode s
