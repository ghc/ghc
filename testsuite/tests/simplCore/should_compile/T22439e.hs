module T22439e where

data T = A | B

f :: Bool -> Bool
f b = let x :: T
          x = let j :: Int -> T
                  j n = error ("urk" ++ show n)
                  {-# NOINLINE j #-}
              in if b then j 1 else j 2
      in case (case x of { A -> True; B -> False }) of
           True  -> case x of { A -> False; B -> True }
           False -> True
