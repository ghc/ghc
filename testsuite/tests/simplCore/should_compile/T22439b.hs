{-# LANGUAGE TypeFamilies, TypeApplications #-}
module T22439b where

import Data.Void

type family F a where
  F Bool = Void

toF :: Void -> F Bool
toF v = v

f :: (Bool -> Bool) -> (F Bool -> Int) -> Bool -> Void -> Void -> (Int, Int)
f g k b v1 v2 =
  let x = if g b then toF v1 else toF v2
      y = k x
  in seq @(F Bool) x (y, y)
