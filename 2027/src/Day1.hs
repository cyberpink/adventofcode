module Day1 where

import qualified Data.Map as M
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)

main :: String -> IO ()
main input = do
  let parsed = fmap read $ lines input
  print (p1 parsed)
  print (p2 parsed)

frequencies :: [Int] -> [(Int, Int)]
frequencies =  M.toList . M.fromListWith (+) . map (,1 :: Int)

p1 :: [Int] -> Int
p1 = product . map fst . take 3 . sortBy (comparing (Down . snd)) . frequencies

p2 :: [Int] -> Int
p2 = product .  map fst . take 3 . sortBy (comparing snd) . frequencies
