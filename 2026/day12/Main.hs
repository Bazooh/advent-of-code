module Main where

import System.Directory (doesFileExist)

day :: Int
day = 12

-- Switch to "day12.txt" for the real input
inputFile :: FilePath
inputFile = "temp.txt"

main :: IO ()
main = do
  input <- readInput inputFile
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

-- Works whether you run from 2026/ or from inside day12/
readInput :: FilePath -> IO String
readInput file = do
  let inDayDir = "day" ++ show day ++ "/" ++ file
  exists <- doesFileExist inDayDir
  readFile (if exists then inDayDir else file)

part1 :: String -> Int
part1 = length . lines

part2 :: String -> Int
part2 _ = 0
