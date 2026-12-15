{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fpedantic-bottoms #-}
module Main where

-- Like T28300c, but with f in another module, so that we see the
-- arity that f gets in the interface file.  GHC used to give f arity 2
-- (#28300).  See (PB3) in Note [Pedantic bottoms] in GHC.Core.Opt.Arity.

import Control.Exception
import T28300da

main :: IO ()
main = do { r <- try (evaluate ((f undefined :: Int -> ()) `seq` ()))
          ; putStrLn (case r of
                        Left (_ :: SomeException) -> "diverged"
                        Right ()                  -> "converged") }
