module Main where

import qualified Day1
import qualified Day2
import qualified Day3

import System.Environment (getArgs)
import Text.Read (readMaybe)

parseArgs :: [String] -> Either String Integer
parseArgs [] = Left "no day given"
parseArgs (raw : _) =
  case readMaybe raw of
    Nothing -> Left "invalid day"
    Just day -> Right day

readInput :: Integer -> IO String
readInput day = readFile $ "res/day" ++ show day

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left e -> putStrLn $ "error: " ++ e
    Right day ->
      case day of
        1 -> Day1.main =<< readInput 1
        2 -> Day2.main =<< readInput 2
        3 -> Day3.main =<< readInput 3
        day -> putStrLn $ "no solver for day " ++ show day
