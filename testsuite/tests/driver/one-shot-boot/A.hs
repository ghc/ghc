{-# LANGUAGE TypeFamilies #-}
module A where

import Fam
import {-# SOURCE #-} M (T)

type instance F T = Int
