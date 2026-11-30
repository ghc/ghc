{-# LANGUAGE TypeFamilies #-}
module A where

import Fam
import {-# SOURCE #-} M (T)

-- This instance mentions 'T' from M's boot file.
type instance F T = Int
