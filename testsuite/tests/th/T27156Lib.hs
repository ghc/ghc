{-# LANGUAGE RebindableSyntax, TemplateHaskell #-}
module T27156Lib where

import Prelude
import Language.Haskell.TH.Syntax
import T27156LibImports

intQuoteString :: Code Q String
intQuoteString = [|| if True then 10 else 15 ||]
