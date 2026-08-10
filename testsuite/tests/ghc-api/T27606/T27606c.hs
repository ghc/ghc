-- The T27606a scenario compiled to object code, with an extra module C that
-- does not depend on A.
--
-- After A changes, B must be reloaded with it: B's object resolved its
-- references to A's old addresses when it was loaded. C must be left alone:
-- it appends to c.log each time a fresh copy computes its value, and the
-- count must stay at one.
-- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
module Main where

import Common

import GHC

import Control.Monad.IO.Class (liftIO)
import System.Environment (getArgs)

main :: IO ()
main = do
  libdir:rest <- getArgs
  let strat = case rest of
        []         -> Nothing
        ["purge"]  -> Just UnloadStrategyPurge
        ["unload"] -> Just UnloadStrategyUnload
        _          -> error "usage: T27606c <libdir> [purge|unload]"
      setup s = setupSession $ \df ->
        df { ghcLink = LinkInMemory, unloadStrategy = s }
  writeA 1
  writeC
  runGhc (Just libdir) $ do
    setup strat ["B.hs", "C.hs"]
    _ <- load LoadAllTargets
    setContext [ IIDecl (simpleImportDecl (mkModuleName "Prelude"))
               , IIDecl (simpleImportDecl (mkModuleName "A"))
               , IIDecl (simpleImportDecl (mkModuleName "B"))
               , IIDecl (simpleImportDecl (mkModuleName "C")) ]

    evalInt "g + c" >>= report "g + c, with f = 1 and c = 100"
    evalInt "g + c" >>= report "g + c again"

    liftIO $ writeA 3
    recompile libdir (setup Nothing ["A.hs"]) "A" pure >>= updateHug

    evalInt "g + c" >>= report "g + c after A is recompiled with f = 3"
    evalInt "g + c" >>= report "g + c again"

    -- Bytes in c.log = times a fresh copy of C computed its value.
    liftIO (readFile "c.log") >>=
      report "times C computed c (C must not be reloaded)" . length

writeC :: IO ()
writeC = writeFile "C.hs" $ unlines
  [ "module C where"
  , "import System.IO.Unsafe (unsafePerformIO)"
  , "c :: Int"
  , "{-# NOINLINE c #-}"
  , "c = unsafePerformIO (appendFile \"c.log\" \"x\" >> pure 100)"
  ]
