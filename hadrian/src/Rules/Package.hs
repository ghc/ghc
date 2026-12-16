module Rules.Package (getPackageWays, packageWays) where


import Base
import Packages
import Settings
import Settings.Program (programWay)
import qualified Data.Set as Set
import Data.Set (Set)
import Flavour
import Context (getStage, getPackage)
import Expression (Expr, expr)

-- | Get the ways in which this package will be built.
-- Note that the way in the current `Context` is ignored.
getPackageWays :: Expr (Set Way)
getPackageWays = do
    stage <- getStage
    pkg <- getPackage
    expr $ packageWays stage pkg

-- | Get the ways in which a package will be built
packageWays :: Stage -> Package -> Action (Set Way)
packageWays stage pkg = do
  f <- flavour
  if isLibrary pkg
  then if pkg `elem` [rts, libffi]
    then rtsWays f stage
    else libraryWays f stage
  else Set.singleton <$> programWay stage pkg
