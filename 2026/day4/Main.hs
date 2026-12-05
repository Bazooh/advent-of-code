module Main where

import qualified Data.Set as Set
import Data.List (sortOn)
import Data.Maybe (fromMaybe)

day :: Int
day = 4

inputFile :: FilePath
inputFile = "day4.txt"

main :: IO ()
main = do
  content <- readFile inputFile
  putStrLn (show (part2 (lines content)))

part1 :: [[Char]] -> Int
part1 input = sum (map (\line -> findResult (map (solve line) [1..])) input)

part2 :: [[Char]] -> Int
part2 input = findResult (map (solve (concat input)) [1..]) 

findResult :: [Maybe a] -> a
findResult [] = error "could not find just"
findResult ((Just x):_) = x
findResult (_:xs) = findResult xs

solve :: [Char] -> Int -> Maybe Int
solve input len = case (solveInner input len (replicate len Nothing) 0) of
  Nothing -> Nothing
  Just result -> Just (length result)

solveInner :: [Char] -> Int -> [Maybe Char] -> Int -> Maybe [Maybe Char]
solveInner input len result i
  | i >= length input = Just result
  | (input !! i) == '?' = solveInner input len result (i + 1)
  | otherwise = case (result !! (i `mod` len)) of
    Just x
      | x == (input !! i) -> solveInner input len result (i + 1)
      | otherwise -> Nothing
    Nothing -> solveInner input len (replaceAt (i `mod` len) (Just (input !! i)) result) (i + 1)

replaceAt :: Int -> a -> [a] -> [a]
replaceAt i value xs = take i xs ++ [value] ++ drop (i + 1) xs