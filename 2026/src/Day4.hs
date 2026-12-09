module Day4 where
import qualified Data.Map as M

main :: String -> IO ()
main input = do
  print (p1 input)
  print (p2 input)

p1 :: String -> Int
p1 = foldl' (+) 0 . map (length . findProg) . lines

p2 :: String -> Int
p2 = length . findProg . concat . lines

write :: Int -> Char -> M.Map Int Char -> Maybe (M.Map Int Char)
write v c' ctx =
  case M.lookup v ctx of
    Nothing -> Just (M.insert v c' ctx)
    Just c | c == c' -> Just ctx
    _ -> Nothing

matches :: String -> [Int] -> Maybe (M.Map Int Char)
matches str prog = go str prog M.empty
  where
    go [] _ ctx = Just ctx
    go s [] ctx = go s prog ctx
    go ('?' : sr) (_ : pr) ctx = go sr pr ctx
    go (sf : sr) (pf : pr) ctx =
      case write pf sf ctx of
        Nothing -> Nothing
        Just ctx -> go sr pr ctx

findProg :: String -> String
findProg str = go 1
  where
    go len =
      case matches str prog of
        Nothing -> go (succ len)
        Just ctx -> map (ctx M.!) prog
      where
        prog = [0 .. len - 1]


