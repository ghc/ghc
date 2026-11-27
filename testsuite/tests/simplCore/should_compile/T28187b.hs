{-# OPTIONS_GHC -O -fno-strictness -fworker-wrapper #-}

module T28187b where

ext :: Int -> Int -> Int
ext a b = a * 31 + b
{-# OPAQUE ext #-}

foo :: Int -> Int -> Int -> Int
foo b x y =
  case (case b of { 0 -> ext x 2; 1 -> ext y 3; _ -> ext x y }) of
    r | r > 0     -> ext (ext r r) (ext (ext r x) (ext (ext y r) (ext r (ext x (ext y r)))))
      | otherwise -> ext (ext x r) (ext (ext y x) (ext (ext r r) (ext x (ext r (ext r y)))))
