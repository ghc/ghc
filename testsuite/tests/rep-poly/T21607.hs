{-# LANGUAGE DataKinds, MagicHash, TypeFamilies, UnliftedNewtypes #-}
module T21607 where

import GHC.Exts

-- All newtypes should show the same warning about useless UNPACK
newtype T (a :: TYPE r) = MkT {-# UNPACK #-} a

data family D (r :: RuntimeRep) (a :: TYPE r) :: TYPE r
newtype instance D r a = MkD {-# UNPACK #-} a

newtype L = MkL {-# UNPACK #-} Int
newtype U = MkU {-# UNPACK #-} Int#
