{-# LANGUAGE TypeFamilies, TypeFamilyDependencies #-}
module T28287a where

type N =  (Int -> Int)

class IsD d where
  type Ln d = r | r -> d
  app :: Ln d -> Ln d -> Ln d
  mk  :: Ln d -> d

instance IsD N where
  type Ln N = N
  app f g = \v -> f (g v)
  mk x = x

pw :: IsD d => Bool -> Ln d -> d
pw b s = mk (case b of { True -> app s s })
{-# SPECIALIZE pw :: Bool -> N -> N #-}
