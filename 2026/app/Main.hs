module Main where

import qualified Day1
import qualified Day2

import System.Environment (getArgs)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  let day :: Either String Integer =
        case args of
          [] -> Left $ "no day given" ++ show args
          raw : _ ->
            case readMaybe raw of
              Nothing -> Left "invalid day"
              Just day -> Right day
  case day of
    Left e -> putStrLn $ "error: " ++ e
    Right day ->
      case day of        
        1 -> go Day1.main 1
        2 -> go Day2.main 2
        day -> putStrLn $ "no solver for day " ++ show day

go :: (String -> IO ()) -> Int -> IO ()
go main day = main =<< readFile ("res/day" ++ show day)
