{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T22439l where
import GHC.Exts
import Control.Exception

boom :: Int -> Bool
boom n = runRW# (\s -> case raiseIO# (toException (ErrorCall (show n))) s of
                         (# _, r #) -> r)
{-# INLINE boom #-}

foo :: Bool -> Int
foo b = let g :: Int -> Int
            g n = if boom n then 1 else 2
        in if b then g 3 else g 4
