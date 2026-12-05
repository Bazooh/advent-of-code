module Main where

import qualified Data.Set as Set
import Data.List (sortOn)

day :: Int
day = 3

inputFile :: FilePath
inputFile = "day3.txt"

main :: IO ()
main = do
  content <- readFile inputFile
  putStrLn (show (part2 (lines content)))

part1 :: [[Char]] -> Int
part1 input = 0

part2 :: [[Char]] -> Int
part2 input = countSquares (toBools input)

toBools :: [[Char]] -> [[Bool]]
toBools input = map (map (\x -> x == '#')) input

countSquares :: [[Bool]] -> Int
countSquares grid = countSquaresInner grid (length grid)

countSquaresInner :: [[Bool]] -> Int -> Int
countSquaresInner _ l | l <= 1 = 0
countSquaresInner grid l = sum (map countBorder (enumerateSquares l grid)) + countSquaresInner grid (l - 1)

enumerateSquares :: Int -> [[Bool]] -> [[[Bool]]]
enumerateSquares l grid = enumerateSquaresInner l grid 0 0

enumerateSquaresInner :: Int -> [[Bool]] -> Int -> Int -> [[[Bool]]]
enumerateSquaresInner l grid i j
  | j + l == length grid + 1 = []
  | i + l == length grid + 1 = enumerateSquaresInner l grid 0 (j + 1)
  | otherwise = slice grid i j l l : enumerateSquaresInner l grid (i + 1) j

countBorder :: [[Bool]] -> Int
countBorder x = countBorderInner x 0

countBorderInner :: [[Bool]] -> Int -> Int
countBorderInner grid i
  | i == length grid - 1 = 0
  | otherwise = (if (grid !! 0 !! i) && (grid !! z !! (z - i)) && (grid !! i !! z) && (grid !! (z - i) !! 0) then 1 else 0)
              + countBorderInner grid (i + 1)
              where z = length grid - 1

slice :: [[a]] -> Int -> Int -> Int -> Int -> [[a]]
slice grid x y width heigth = 
  map (take width . drop x) ((take heigth . drop y) grid)