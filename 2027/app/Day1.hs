module Main where

import qualified Data.Map as M
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)

main :: IO ()
main = do
  contents <- fmap read <$> lines <$> readFile "res/day1"
  print (p1 contents)

p1 :: [Int] -> Int
p1 =
  product . 
  map fst . take 3 . sortBy (comparing (Down . snd)) .
  M.toList . M.fromListWith (+) . map (,1 :: Int)
