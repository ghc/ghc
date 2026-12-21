

module GHC where

import GHC.Driver.Monad (GhcMonad)
import GHC.Unit (ModuleName, Module)

import GHC.Data.Maybe
import GHC.Data.FastString

lookupModule :: GhcMonad m => ModuleName -> Maybe FastString -> m Module
