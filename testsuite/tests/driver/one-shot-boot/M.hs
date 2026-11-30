{-# LANGUAGE TypeFamilies #-}
module M where

import Fam
import A ()
import B ()

data T = MkT Int

-- Also declared in M.hs-boot: loading M.hi-boot while compiling M must not
-- cause a duplicate instance error.
instance Show T where
  show (MkT n) = "MkT " ++ show n

-- Not part of M.hs-boot. Needs A's instance of 'F' to typecheck.
onlyInM :: F T
onlyInM = 42
