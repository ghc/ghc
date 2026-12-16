{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeFamilies  #-}

module Settings (
    getExtraArgs, getArgs, getLibraryWays, getRtsWays, flavour, knownPackages,
    findPackageByName, unsafeFindPackageByName, unsafeFindPackageByPath,
    isLibrary, stagePackages, getBignumBackend, completeSetting,
    queryBuildTarget, queryHostTarget,
    queryBuild, queryHost,
    queryArch, queryOS, queryVendor,
    flavourFileRules, getCompileMode, ghcMakeTarget,
    ghcMultiUnitTarget
    ) where

import CommandLine
import Expression
import Flavour
import Packages
import Settings.Parser
import UserSettings (userFlavours, userPackages, userDefaultFlavour)

import {-# SOURCE #-} Settings.Default
import Settings.Flavours.Development
import Settings.Flavours.GhcInGhci
import Settings.Flavours.Performance
import Settings.Flavours.Quick
import Settings.Flavours.QuickCross
import Settings.Flavours.Validate
import Settings.Flavours.Release

import Hadrian.Oracles.TextFile
import GHC.Toolchain.Target
import GHC.Platform.ArchOS
import Oracles.Setting (isJsTarget)
import System.Directory (createDirectoryIfMissing)
import qualified System.Directory as IO

getExtraArgs :: Args
getExtraArgs = expr flavour >>= extraArgs

getArgs :: Args
getArgs = mconcat [ defaultBuilderArgs, defaultPackageArgs, getExtraArgs
                  , ghcMakeInterfacePragmas ]

-- | Is the current target a package compiled with @ghc --make@, i.e. does it
-- produce a make stamp, or the arguments for a unit of a multiple home unit
-- session? See Note [GHC make mode] in "Rules.Compile".
--
-- N.B. We can't decide this from the stage alone: assembly and JavaScript
-- sources are compiled with the @Ghc CompileHs@ builder too.
ghcMakeTarget :: Predicate
ghcMakeTarget = builder (Ghc CompileHs) &&^
    (output ("**/" ++ makeStampPrefix ++ "*") ||^ ghcMultiUnitTarget)

-- | Are we computing the arguments for a unit of a multiple home unit session?
-- See Note [Multiple home unit sessions] in "Rules.Compile".
ghcMultiUnitTarget :: Predicate
ghcMultiUnitTarget =
    builder (Ghc CompileHs) &&^ output ("**/" ++ multiUnitPrefix ++ "*")

-- | See Note [Interface pragmas in make mode].
ghcMakeInterfacePragmas :: Args
ghcMakeInterfacePragmas = ghcMakeTarget ? arg "-fno-ignore-interface-pragmas"

{-
Note [Interface pragmas in make mode]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With -fignore-interface-pragmas (implied by -O0) GHC drops the unfoldings, rules
etc. of the interfaces it loads. In `ghc --make`, interfaces of other packages
are loaded once and then shared by all modules of the session (they live in the
External Package State), so the flags of whichever module happens to load an
interface first decide whether *all* modules get to see its unfoldings.

This matters for packages which are built with -O0 but have performance critical
modules with an `OPTIONS_GHC -O2` pragma, such as GHC.Data.StringBuffer in the
`compiler` package of the `quick` flavour: these modules were compiled without
any cross-package inlining, or with it, depending on the order in which modules
were scheduled.

So we pass -fno-ignore-interface-pragmas to every `ghc --make` invocation. It has
to come after the arguments of the flavour, since a later -O0 would undo it. For
the same reason a module with an `OPTIONS_GHC -O0` pragma must repeat the flag
there (see GHC.Hs.Instances).
-}

getLibraryWays :: Ways
getLibraryWays = expr flavour >>= libraryWays

getRtsWays :: Ways
getRtsWays = expr flavour >>= rtsWays

getBignumBackend :: Expr String
getBignumBackend = bignumBackend <$> expr flavour

stagePackages :: Stage -> Action [Package]
stagePackages stage = do
    f <- flavour
    packages f stage

hadrianFlavours :: [Flavour]
hadrianFlavours =
    [ defaultFlavour, developmentFlavour Stage1
    , developmentFlavour Stage2, performanceFlavour
    , releaseFlavour
    , quickFlavour, quickValidateFlavour, quickDebugFlavour
    , quickCrossFlavour
    , ghcInGhciFlavour, validateFlavour, slowValidateFlavour
    ]

{-
Note [Persisting the flavour]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Passing the flavour on the command-line means the user must consistently pass
the same --flavour flag to all Hadrian invocations on a particular build root.
Forgetting even once can result in a full rebuild of the tree.

To avoid this we persist the flavour name in the build root itself
(specifically, in `<build root>/flavour`). We refer to this file when looking
up the active flavour, defaulting to it if the user does not specify a flavour
name explicitly.

The same applies to --compile-mode, which is persisted in `<build root>/compile-mode`.
-}

-- | Oracle query type for the active flavour name.
-- See Note [Persisting the flavour].
newtype FlavourName = FlavourName ()
    deriving (Binary, Eq, Hashable, NFData, Show)
type instance RuleResult FlavourName = String

-- | Oracle query type for the requested compile mode.
-- See Note [Persisting the flavour].
newtype CompileModeKey = CompileModeKey ()
    deriving (Binary, Eq, Hashable, NFData, Show)
type instance RuleResult CompileModeKey = CompileMode

flavourFileRules :: Rules ()
flavourFileRules = do
    root <- buildRootRules

    -- Cache the flavour name lookup for the whole Shake run.
    -- alwaysRerun ensures the oracle re-executes on every new invocation so
    -- that a changed --flavour flag is never ignored due to a stale cross-run
    -- cache entry (CLI args are not tracked as Shake dependencies).
    -- See Note [Persisting the flavour].
    void $ addOracleCache $ \(FlavourName _) -> do
        alwaysRerun
        let flavourFile = root -/- "flavour"
        cmdFlavour >>= \case
          Just nm -> do
            putBuild $ "Flavour: " ++ nm
            liftIO $ writeFile flavourFile nm
            return nm
          Nothing -> do
            exists <- doesFileExist flavourFile
            if exists
              then do nm <- liftIO $ readFile flavourFile
                      putBuild $ "Flavour: " ++ nm ++ " (cached from last build, override by passing --flavour=... explicitly)"
                      return nm
              else return userDefaultFlavour

    -- The same for --compile-mode.
    void $ addOracleCache $ \(CompileModeKey _) -> do
        alwaysRerun
        let modeFile = root -/- "compile-mode"
        cmdCompileMode >>= \case
          Just mode -> do
            liftIO $ createDirectoryIfMissing True root
            liftIO $ writeFile modeFile (compileModeString mode)
            return mode
          Nothing -> do
            exists <- liftIO $ IO.doesFileExist modeFile
            if not exists then return CompileOneShot else do
              s <- liftIO $ readFile modeFile
              case parseCompileMode s of
                Nothing   -> fail $ "Unknown compile mode " ++ show s ++ " in " ++ modeFile
                Just mode -> do
                  putBuild $ "Compile mode: " ++ s ++ " (cached from last build, override by passing --compile-mode=... explicitly)"
                  return mode

-- | The requested 'CompileMode', persisted in the build root just like the
-- flavour. See Note [Persisting the flavour].
--
-- N.B. This is only what the user asked for, rules should use
-- 'Oracles.Flavour.askCompileMode'.
getCompileMode :: Action CompileMode
getCompileMode = askOracle (CompileModeKey ())

-- | Lookup the requested flavour name, referring to the persistent flavour
-- file saved from the previous Hadrian execution if not specified.
-- The result is cached for the whole Shake run via the 'FlavourName' oracle.
getFlavourName :: Action String
getFlavourName = askOracle (FlavourName ())

-- | This action looks up a flavour with the name given on the
--   command line with @--flavour@, defaulting to 'userDefaultFlavour'
--   when no explicit @--flavour@ is passed. It then applies any
--   potential setting update specified on the command line or in a
--   <build root>/hadrian.settings file, using @k = v@ or @k += v@ style
--   syntax. See Note [Hadrian settings] at the bottom of this file.
flavour :: Action Flavour
flavour = do
    flavourName <- getFlavourName
    when ("quickest" `isPrefixOf` flavourName) $
      fail $ "The `quickest` flavour has been deprecated. Use `quick` instead.\n"
          ++ "Skip building dynamic libraries with `quick+no_dynamic_libs`\n"
          ++ "to get closer to the old quickest behaviour."
    kvs <- userSetting ([] :: [KeyVal])
    let flavours = hadrianFlavours ++ userFlavours
        (settingErrs, tweak) = applySettings kvs

    -- This used to be a command line argument, and is now a flavour transformer.
    uid_hash_cmd <- cmdUnitIdHash
    let flagsTweak = if uid_hash_cmd then enableHashUnitIds else id

    when (not $ null settingErrs) $ fail
      $ "failed to apply key-value settings:\n\t" ++ unlines (map (" - " ++) settingErrs) ++
        "\t   Entries should look something like \"stage1.containers.ghc.hs.opts += -Werror\""

    -- Handle --bignum (deprecated) and JS auto-detection
    bignumTweak <- cmdBignum >>= \case
        Just "native"  -> return useNativeBignum
        Just b         -> return $ \f -> f { bignumBackend = b }
        Nothing        -> do
          js <- isJsTarget Stage2
          return $ if js then useNativeBignum else id

    case parseFlavour flavours flavourTransformers flavourName of
      Left err -> fail err
      Right f -> return $ bignumTweak (flagsTweak (tweak f))

-- TODO: switch to Set Package as the order of packages should not matter?
-- Otherwise we have to keep remembering to sort packages from time to time.
knownPackages :: [Package]
knownPackages = sort $ ghcPackages ++ userPackages

-- TODO: Speed up? Switch to Set?
-- Note: this is slow but we keep it simple as there are just ~50 packages
findPackageByName :: PackageName -> Maybe Package
findPackageByName name = find (\pkg -> pkgName pkg == name) knownPackages

unsafeFindPackageByName :: PackageName -> Package
unsafeFindPackageByName name = fromMaybe (error msg) $ findPackageByName name
  where
    msg = "unsafeFindPackageByName: No package with name " ++ name

unsafeFindPackageByPath :: FilePath -> Package
unsafeFindPackageByPath path = err $ find (\pkg -> pkgPath pkg == path) knownPackages
  where
    err = fromMaybe $ error ("findPackageByPath: No package for path " ++ path)

-- * Combinators for querying configuration defined in the toolchain
--
-- Be careful querying values from the HOST and BUILD targets until the targets
-- are only generated by ghc-toolchain:
-- See Note [The dummy values in the HOST target description]
queryBuild, queryHost :: (Target -> a) -> Expr a
queryBuild f = expr $ queryBuildTarget f
queryHost  f = expr $ queryHostTarget f

queryArch, queryOS, queryVendor :: Target -> String
queryArch = stringEncodeArch . archOS_arch . tgtArchOs
queryOS   = stringEncodeOS . archOS_OS . tgtArchOs
queryVendor = fromMaybe "" . tgtVendor
