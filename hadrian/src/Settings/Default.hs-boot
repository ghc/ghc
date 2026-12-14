module Settings.Default (
    SourceArgs (..), sourceArgs, defaultBuilderArgs, defaultPackageArgs,
    defaultExtraArgs, defaultHaddockExtraArgs, defaultLibraryWays, defaultRtsWays,
    defaultFlavour, defaultBignumBackend
    ) where

import Data.Set (Set)
import Flavour.Type
import Expression

data SourceArgs = SourceArgs
    { hsDefault  :: Args
    , hsLibrary  :: Args
    , hsCompiler :: Args
    , hsGhc      :: Args }

sourceArgs :: SourceArgs -> Args

defaultBuilderArgs, defaultPackageArgs, defaultExtraArgs, defaultHaddockExtraArgs :: Args
defaultLibraryWays :: Stage -> Action (Set Way)
defaultRtsWays :: Stage -> Action (Set Way)
defaultFlavour :: Flavour
defaultBignumBackend :: String
