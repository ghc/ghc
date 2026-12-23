-- hSetEcho, hGetEcho and hSetBuffering call tcsetattr when the handle is a
-- terminal. They must work in every RTS way, also the non-threaded ones.
import System.IO
import System.Posix.IO (fdToHandle)
import System.Posix.Terminal (openPseudoTerminal)

main :: IO ()
main = do
  (_, slave) <- openPseudoTerminal
  h <- fdToHandle slave
  hSetEcho h False
  hGetEcho h >>= print
  hSetEcho h True
  hGetEcho h >>= print
  hSetBuffering h NoBuffering
  hGetBuffering h >>= print
