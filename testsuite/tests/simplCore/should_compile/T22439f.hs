module T22439f where

import Control.Concurrent.MVar
import Control.Exception
import Data.IORef

-- `loop` never returns, so it gets a bottoming signature; but it is
-- recursive and has free variables (ref), so it is not floated.
-- The (try (loop ...)) argument is bottoming and used to be floated
-- to top level, abstracting over `loop`.  See (BF5) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels.
f :: IORef Int -> MVar () -> IO (Either SomeException ())
f ref mv = do
  let loop :: MVar () -> Maybe () -> IO ()
      loop v m = do { takeMVar v; modifyIORef' ref (+1); loop v (Just ()) }
  try (loop mv Nothing)
