module UserSignalDuringExit where

import System.Posix.Signals

foreign export ccall installHandlerForSigUSR1 :: IO ()

installHandlerForSigUSR1 :: IO ()
installHandlerForSigUSR1 = () <$ installHandler sigUSR1 (Catch (return ())) Nothing
