{-# LANGUAGE StringInterpolation #-}

import Data.Maybe (fromMaybe)

test :: String
test = example
  where
    example = s"a ${fromMaybe
  False (Just True)} b"
