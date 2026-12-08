{-# LANGUAGE MagicHash #-}
module T22439i where
import GHC.Exts

{-# NOINLINE f #-}
f :: Int -> Int#
f x = error ("urk" ++ show x)

g :: Bool -> Bool
g y = case f 3 of { 0# -> not y; _ -> y }
