{-# LANGUAGE MagicHash #-}

-- P's fields are loaded from it after the call to g, in a block that starts
-- with a heap check, and used past the check only, where sinking moves the
-- loads.
module SinkHeapCheck (P (..), Q (..), f) where

import GHC.Exts

data P = P Int# Int#
data Q = Q Int Int#

{-# OPAQUE g #-}
g :: Int -> Int
g x = x

{-# OPAQUE f #-}
f :: P -> Int -> Q
f (P a b) x = case g x of y@(I# _) -> Q y (a +# b)
