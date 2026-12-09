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
      -- print (p2 parsed)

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

initRank :: S.Set Int -> Int
initRank s =
  case S.size s of
    0 -> 0
    1 -> 1
    2 -> 2
    3 -> 3
    _ -> 1000000

-- Populate initial ranks for corners and sides
-- Start by notifying all neighbors of initial ranks, and run
-- in to fixpoint using a queue.
-- The queue is a rank map itself so updates are subsumptive.
p1 :: [(Int, [Int])] -> Int
p1 input = fst $ maximumBy (comparing snd) $
           M.toList $ p1' neighbors ranks queue
  where
    queue = M.foldlWithKey'
      (\q id r -> tellNeighbors q r $ neighbors M.! id)
      M.empty ranks
    ranks = M.map initRank neighbors
    neighbors = foldl' (flip addEdges) M.empty input

p1' :: Edges -> Ranks -> Queue -> Ranks
p1' neighbors ranks q =
  case M.minViewWithKey q of
    Nothing -> ranks
    Just ((id, r), q) ->
      if r < ranks M.! id
      then
        p1'
        neighbors
        (M.insert id r ranks)
        (tellNeighbors q r $ neighbors M.! id)
      else
        p1' neighbors ranks q
