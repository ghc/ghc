{-# LANGUAGE TypeFamilies #-}
module M where

import Fam
import A ()
import B ()

data T = MkT Int

instance Show T where
  show (MkT n) = "MkT " ++ show n

onlyInM :: F T
onlyInM = 42
