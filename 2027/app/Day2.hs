module Main where

import qualified Data.Map as M

parse :: Char -> Int
parse 'r' = 0
parse 'o' = 1
parse 'y' = 2
parse 'g' = 3
parse 'b' = 4
parse 'v' = 5
parse c = error $ "bad input: " ++ [c]

main :: IO ()
main = do
  contents <- fmap parse <$> readFile "res/day2"
  print (p1 contents)
  print (p2 contents)

dist :: Int -> Int -> Int
dist from to = ((to - from - 1) `mod` 6) + 1

move :: Int -> Int -> Int
move pos c = pos + dist (pos `mod` 6) c

p1 :: [Int] -> Int
p1 = foldl' move 0

frequencies :: [Int] -> M.Map Int Int
frequencies =  M.fromListWith (+) . map (,1 :: Int)

p2 :: [Int] -> Int
p2 = go 0 . frequencies
  where
    go pos f =
      let c = pos `mod` 6 in
        case M.splitLookup c f of
          (l, Just n, r) -> go (pos + (n * 6)) (M.union l r)
          (l, Nothing, r) ->
            case M.maxViewWithKey l of
              Just ((c, n), l) -> go (move pos c + ((n - 1) * 6)) (M.union l r)
              Nothing ->
                case M.maxViewWithKey r of
                  Just ((c, n), r) -> go (move pos c + ((n - 1) * 6)) (M.union l r)
                  Nothing -> pos
