module Main where

import qualified Data.Map as Map
import Data.List (sortOn)

day :: Int
day = 1

inputFile :: FilePath
inputFile = "day1.txt"

main :: IO ()
main = do
  content <- readFile inputFile
  let values = map read (lines content) :: [Int]
  let result = sortOn snd (Map.toList (parse values))
  putStrLn (show (computeResult result))
  -- input <- map read (lines content)
  -- putStrLn $ "Part 1: " ++ show (part1 input)
  -- putStrLn $ "Part 2: " ++ show (part2 input)

part1 :: [Int] -> Int
part1 x = length x

part2 :: [Int] -> Int
part2 _ = 0

computeResult :: [(Int, Int)] -> Int
computeResult a = productList (takeList 3 (map fst a))

takeList :: Int -> [Int] -> [Int]
takeList 0 _ = []
takeList _ [] = []
takeList n (x:xs) = x : takeList (n - 1) xs

productList :: Num a => [a] -> a
productList [] = 1
productList (x:xs) = x * productList xs

parse :: [Int] -> Map.Map Int Int
parse a = parseInner a Map.empty
parseInner :: [Int] -> Map.Map Int Int -> Map.Map Int Int
parseInner [] a = a
parseInner (x:xs) a = parseInner xs (Map.insertWith (+) x 1 a)

printList :: Show a => [a] -> String
printList [] = ""
printList (x:xs) = show x ++ " " ++ printList xs