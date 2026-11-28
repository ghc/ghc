module BadDep (badDep) where

import Bad

badDep :: Int -> Int
badDep x = bad x + 1
