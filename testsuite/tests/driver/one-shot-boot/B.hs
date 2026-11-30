{-# LANGUAGE TypeFamilies #-}
module B where

import Fam

-- A second family-instance module for 'F', so that compiling M has to check
-- the consistency of A's and B's instances. That check forces 'T', which
-- makes GHC load M.hi-boot while compiling M itself.
-- See Note [Loading your own hi-boot file] in GHC.Iface.Load.
type instance F Bool = Char
