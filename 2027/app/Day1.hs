module Main where

import qualified Data.Map as M
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)

main :: IO ()
main = do
  contents <- fmap read <$> lines <$> readFile "res/day1"
  let f = frequencies contents
  print (p1 f)
  print (p2 f)

frequencies :: [Int] -> [(Int, Int)]
frequencies =  M.toList . M.fromListWith (+) . map (,1 :: Int)

p1 :: [(Int, Int)] -> Int
p1 = product . map fst . take 3 . sortBy (comparing (Down . snd))

p2 :: [(Int, Int)] -> Int
p2 = product .  map fst . take 3 . sortBy (comparing snd)
