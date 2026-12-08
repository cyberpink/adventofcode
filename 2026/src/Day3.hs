module Day3 where
import qualified Data.Map as M

data Cell = Tree | Ground deriving (Eq)
type Grid = M.Map (Int, Int) Cell

parseChar :: Char -> Cell
parseChar '#' = Tree
parseChar '.' = Ground
parseChar _ = error "bad input"

main :: String -> IO ()
main input = do
  print (p1 w h grid)
  print (p2 w h grid)
  where
    h = length rows
    w = length (head rows)
    rows = lines input
    grid :: Grid = M.fromList $
      [ ((x, y), parseChar char)
      | (y, line) <- zip [0..] rows
      , (x, char) <- zip [0..] line
      ]

p1 :: Int -> Int -> Grid -> Int
p1 w h grid = sum [ go x y | x <- [0..w-2], y <- [0..h-2] ]
  where
    tree i = grid M.! i == Tree
    go x y = sum $ 
      [ 1
      | size <- [1 .. size_max]
      , all tree [(x, y), (x + size, y), (x + size, y + size), (x, y + size)] ]
      where
        x_max = w - 1 - x
        y_max = h - 1 - y
        size_max = min x_max y_max


addV2 :: (Int, Int) -> (Int, Int) -> (Int, Int)
addV2 (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)


-- for every square window
--   for every point in x .. x + size - 1 (don't repeat corner)
--     you can check the 4 90 degree rotations that lie on the border
-- just done as a delta applied to the existing square formula here
p2 :: Int -> Int -> Grid -> Int
p2 w h grid = sum [ go x y | x <- [0..w-2], y <- [0..h-2] ]
  where
    tree i = grid M.! i == Tree
    go x y = sum $ 
      [ 1
      | size <- [1 .. size_max]
      , p <- [0.. size - 1]
      , all tree $
        zipWith addV2
        [(x, y), (x + size, y), (x + size, y + size), (x, y + size)]
        [(p, 0), (0, p), (-p, 0), (0, -p)]
      ]
      where
        x_max = w - 1 - x
        y_max = h - 1 - y
        size_max = min x_max y_max
