-- The T27606a scenario under the object suffix substitution: this program is
-- dynamically linked, and its session builds static objects with dynamic-too
-- without linking in memory, so the interpreter loads the .dyn_o files while
-- the home unit graph has the .o hashes.
--
-- B appends to g.log each time a fresh copy computes g. The count must be
-- exactly two: the initial load, and one reload after A changes. If the
-- dyn_o hash were used as the identity, the count would grow with every
-- evaluation.
-- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
module Main where

import Common

import GHC
import GHC.Driver.Env (hscInterp)
import GHC.Driver.Session (gopt_set, GeneralFlag (..))
import GHC.Runtime.Interpreter (Interp (..), SafeInterp (..))

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isJust)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  writeA 1
  writeB
  runGhc (Just libdir) $ do
    setup ["B.hs"]
    _ <- load LoadAllTargets
    setContext [ IIDecl (simpleImportDecl (mkModuleName "A"))
               , IIDecl (simpleImportDecl (mkModuleName "B")) ]

    SafeInterp interp <- hscInterp <$> getSession
    report "object suffixes swapped" (isJust (interpObjSuffix interp))

    evalInt "g" >>= report "g = f + 1, with f = 1"
    evalInt "g" >>= report "g again"

    liftIO $ writeA 3
    recompile libdir (setup ["A.hs"]) "A" pure >>= updateHug

    evalInt "g" >>= report "g after A is recompiled with f = 3"
    evalInt "g" >>= report "g again"

    -- Bytes in g.log = times a fresh copy of B computed g.
    liftIO (readFile "g.log") >>=
      report "times B computed g (the first load and one reload)" . length
  where
    setup = setupSession $ \df ->
      (gopt_set df Opt_BuildDynamicToo) { ghcLink = NoLink }

writeB :: IO ()
writeB = writeFile "B.hs" $ unlines
  [ "module B where"
  , "import A"
  , "import System.IO.Unsafe (unsafePerformIO)"
  , "g :: Int"
  , "{-# NOINLINE g #-}"
  , "g = unsafePerformIO (appendFile \"g.log\" \"x\" >> pure (f + 1))"
  ]
