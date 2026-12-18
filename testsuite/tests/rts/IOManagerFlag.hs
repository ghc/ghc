-- The I/O manager in the RTS flags must be the one given with
-- +RTS --io-manager.

import Data.Char (toLower)
import Data.List (stripPrefix)
import Data.Maybe (mapMaybe)
import GHC.Environment (getFullArgs)
import GHC.Internal.RTS.Flags (getMiscFlags, ioManager)

main :: IO ()
main = do
  args <- getFullArgs
  flag <- ioManager <$> getMiscFlags
  let given = case mapMaybe (stripPrefix "--io-manager=") args of
                []    -> "auto"
                names -> last names
      shown = map toLower (drop (length "IoManagerFlag") (show flag))
  if filter (/= '-') given == shown
    then putStrLn "ok"
    else putStrLn (given ++ ": " ++ show flag)
