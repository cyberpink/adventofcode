module Day6 where
import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Foldable (maximumBy)
import Data.Ord (comparing)

main :: String -> IO ()
main input =
  case parse (sepEndBy1 line newline) "" input of
    Left e -> print e
    Right parsed -> do
      print (p1 parsed)
      print (p2 parsed)

-- Populate initial ranks (distance from side) for corners and sides
-- Start by notifying all neighbors of initial ranks, and run
-- in to fixpoint using a queue.
-- The queue is a rank map itself so updates are subsumptive.
-- Highest rank at the end is the center.
p1 :: [(Int, [Int])] -> Int
p1 input = fst $ maximumBy (comparing snd) $ M.toList ranks
  where
    ranks = propagate neighbors $ M.map initRank neighbors
    neighbors = foldl' (flip addEdges) M.empty input
    initRank s = if S.size s < 4 then 0 else 100000

-- Rank by distance from target node, then try to
-- match distances of nodes 1, 2, 3 by brute force.
-- Returns 2 answers so just tried both...
p2 :: [(Int, [Int])] -> [(Int, Int)]
p2 input =
  [ (x, y)
  | x <- [0..100]
  , y <- [0..100]
  , target2026 == map (dist (x, y)) [(47, 30), (29, 59), (56, 35)]
  ]
  where
    target2026 = map (r2026 M.!) [1,2,3]
    r2026 = propagate neighbors $ M.insert 2026 0 $ M.map (const 100000) neighbors
    neighbors = foldl' (flip addEdges) M.empty input

int :: Parser Int
int = read <$> many1 digit

line :: Parser (Int, [Int])
line = do
  id <- int
  _ <- char '-'
  neighbors <- sepBy1 int (char ',')
  pure (id, neighbors)

fromMaybe :: Maybe (S.Set a) -> S.Set a
fromMaybe (Nothing) = S.empty
fromMaybe (Just s) = s

toMaybe :: S.Set a -> Maybe (S.Set a)
toMaybe s | S.null s = Nothing
toMaybe s = Just s

type Edges = M.Map Int (S.Set Int)
type Ranks = M.Map Int Int
type Queue = M.Map Int Int

insert :: Int -> Int -> Edges -> Edges
insert x y = M.alter (toMaybe . (S.insert y) . fromMaybe) x

addEdges :: (Int, [Int]) -> Edges -> Edges
addEdges (x, ys) m = foldr (\y -> insert y x . insert x y) m ys

-- neighbors are 1 hop away, so tell them they are rank + 1
tellNeighbors :: Queue -> Int -> S.Set Int -> Queue
tellNeighbors q r = M.unionWith min q . M.fromSet (const $ r + 1)

propagate :: Edges -> Ranks -> Ranks
propagate neighbors ranks = go ranks queue
  where
    queue = M.foldlWithKey'
            (\q id r -> tellNeighbors q r $ neighbors M.! id)
            M.empty ranks
    go ranks q =
      case M.minViewWithKey q of
        Nothing -> ranks
        Just ((id, r), q) ->
          if r >= ranks M.! id
          then go ranks q
          else go (M.insert id r ranks) (tellNeighbors q r $ neighbors M.! id)

dist :: (Int, Int) -> (Int, Int) -> Int
dist (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)
