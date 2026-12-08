module Day2 where

import qualified Data.Map as M

parseC :: Char -> Int
parseC = \case
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  'v' -> 5
  char -> error $ "bad input: " ++ [char]

main :: String -> IO ()
main input = do
  let parsed = map parseC input
  print (p1 parsed)
  print (p2 parsed)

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
