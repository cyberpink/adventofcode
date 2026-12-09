module Day5 where
import qualified Data.Set as S
import Numeric (showOct)

main :: String -> IO ()
main "[9] [bksp] [oct] [1->9] [4] [/3] [*7] [*9] [0->7]" = do
  print p1
  print p2
main _ = error "input didn't match"

data Button = Lit Integer | Mul Integer | Div Integer | RW Integer Integer | Bksp | Oct
  deriving (Eq, Ord)

buttons :: [Button]
buttons = [Lit 9, Bksp, Oct, RW 1 9, Lit 4, Div 3, Mul 7, Mul 9, RW 0 7]

digitsRev :: Integer -> [Integer]
digitsRev 0 = []
digitsRev x = x `mod` 10 : digitsRev (x `div` 10)

unDigitsRev :: [Integer] -> Integer
unDigitsRev = foldr (\d acc -> d + 10 * acc) 0

step :: Button -> Integer -> Integer
step (Lit d) 0 = d
step (Lit d) n = (n * 10) + d
step (Mul d) n = n * d
step (Div _) 0 = 0
step (Div d) n = n `div` d
step (RW 0 b) 0 = b
step (RW a b) n = unDigitsRev $ map (\d -> if d == a then b else d) $ digitsRev n
step Oct n = read (showOct n "")
step Bksp n =
  case digitsRev n of
    [] -> 0
    _ : r -> unDigitsRev r

p1 :: Integer
p1 = S.foldr (+) 0 $ S.fromList $ p1' 0 3

p1' ::Integer -> Integer -> [Integer]
p1' _ 0 = []
p1'  n l = do
  b <- buttons
  let n' = step b n
  n' : p1' n' (pred l)

stepSafe ::  Integer -> Button -> Integer
stepSafe n b =
  case step b n of
    n' | n' > 9999 -> n
    n' -> n'

p2 :: Integer
p2 = S.foldr (+) 0 $ p2' S.empty (S.singleton 0)

-- run frontier of new numbers against all instructions until fixpoint
p2' :: S.Set Integer -> S.Set Integer -> S.Set Integer
p2' memo ns =
  case go ns `S.difference` memo of
    ns' | null ns' -> memo
    ns' -> p2' (S.union memo ns') ns'
  where
    go = S.fromList . concatMap (\n -> map (stepSafe n) buttons)
