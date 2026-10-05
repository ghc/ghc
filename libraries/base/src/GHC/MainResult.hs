{-# LANGUAGE NamedDefaults #-}

module GHC.MainResult (
    MainResult(handleMainResult)
  , default MainResult
) where

import GHC.Internal.Base (IO, returnIO)
import Data.Void (Void)
import GHC.IO.Exception (ExitCode, exitWith)
import qualified GHC.Internal.Num as Rebindable (Num)

import qualified GHC.Internal.Types as Rebindable

class MainResult a where
  handleMainResult :: a -> IO ()

instance MainResult () where
  handleMainResult _ = returnIO ()

instance MainResult Void where
  handleMainResult _ = returnIO ()

instance MainResult ExitCode where
  handleMainResult = exitWith

default MainResult ((), Void, ExitCode)
