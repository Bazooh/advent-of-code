module Main where

import qualified Data.Map as Map
import Data.List (sortOn)

day :: Int
day = 2

inputFile :: FilePath
inputFile = "day2.txt"

main :: IO ()
main = do
  content <- readFile inputFile
  putStrLn (show (part2 content))
  -- input <- map read (lines content)
  -- putStrLn $ "Part 1: " ++ show (part1 input)
  -- putStrLn $ "Part 2: " ++ show (part2 input)

part1 :: [Char] -> Int -> Int
part1 [] last_id = 0
part1 (x:xs) last_id = let x_id = colorId x in (x_id - last_id - 1) `mod` 6 + 1 + part1 xs x_id

part2 :: [Char] -> Int
part2 x =
  let counter = countChar x
      r = counter 'r'
      o = counter 'o'
      g = counter 'g'
      b = counter 'b'
      v = counter 'v'
  in
    6 * (r+o+g+b+v) - 1 - 2 - 1 - 1

colorId :: Char -> Int
colorId 'r' = 0
colorId 'o' = 1
colorId 'y' = 2
colorId 'g' = 3
colorId 'b' = 4
colorId 'v' = 5
colorId _ = error "Not a color"

countChar :: [Char] -> Char -> Int
countChar [] _ = 0
countChar (x:xs) c = (if x == c then 1 else 0) + countChar xs c