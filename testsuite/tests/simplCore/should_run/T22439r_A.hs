{-# LANGUAGE TypeFamilies #-}
module T22439r_A where

type family F a
type instance F Int = Int -> Int

-- `f` has arity zero, because its type has no visible arrows;
-- but demand analysis may give it the signature <L>b
f :: F Int
f = \y -> error ("urk" ++ show y)
{-# OPAQUE f #-}
