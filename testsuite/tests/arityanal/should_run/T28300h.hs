{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- With -fpedantic-bottoms we must not eta-expand f (in T28300ha) to arity 2,
-- because the argument (check# x) has unlifted type, so it is evaluated
-- before the call to `woo`, and it might diverge; so (f 0) `seq` () must
-- diverge.  But (woo (check# x)) is a dead end (woo diverges when given
-- two arguments), which tempted GHC to eta-expand anyway (#28300).
-- See (PB3) in Note [Pedantic bottoms] in GHC.Core.Opt.Arity.
--
-- Like T28300c, but with an unlifted argument instead of a case.
-- `f` is in a separate module so that it is not inlined here.

import Control.Exception
import T28300ha

main :: IO ()
main = do { r <- try (evaluate ((f 0 :: Int -> ()) `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
