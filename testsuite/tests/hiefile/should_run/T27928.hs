{-# LANGUAGE LazyFieldAnnotations #-}

module Main where

import TestUtils
import Data.Foldable
import Data.Maybe (fromMaybe)

data P = P !Int ~Int {-# UNPACK #-} !Int {-# NOUNPACK #-} Int Int
data I = !Int :+: Int
data R = R { r1 :: !Int, r2 :: Int }
data G where
  G1 :: !Int -> Int -> G
  G2 :: { g1 :: !Int, g2 :: Int } -> G
data D = D
  -- | doc
  {-# UNPACK #-} !Int
  !Int -- ^ doc
data DR = DR
  { -- | doc
    dr :: !Int }

-- Where each pragma, bang, field type or doc comment starts
points :: [(Int,Int)]
points = [(9,col) | col <- [12,13,17,18,22,37,38,42,59,63]] -- P
      ++ [(10,col) | col <- [10,11,19]]                     -- I
      ++ [(11,col) | col <- [20,21,32]]                     -- R
      ++ [(13,col) | col <- [9,10,17]]                      -- G1
      ++ [(14,col) | col <- [17,18,29]]                     -- G2
      ++ [(16,3)] ++ [(17,col) | col <- [3,18,19]]
      ++ [(18,col) | col <- [3,4,8]]                        -- D
      ++ [(20,5),(21,11),(21,12)]                           -- DR

main :: IO ()
main = do
  (df, hf) <- readTestHie "T27928.hie"
  forM_ points $ \point -> do
    let ast = fromMaybe (error "point not found") $ selectPoint hf point
        annots = foldMap nodeAnnotations $ getSourcedNodeInfo $ sourcedNodeInfo ast
    putStrLn $ "At " ++ show point ++ ": " ++ render df (nodeSpan ast, annots)
