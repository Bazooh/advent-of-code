module Main where

import Numeric (showOct)
import Data.List.Split (splitOn)
import Data.List (find)
import Data.Maybe (fromJust)
import qualified Data.Set as Set

day :: Int
day = 5

inputFile :: FilePath
inputFile = "day5.txt"

main :: IO ()
main = do
  content <- readFile inputFile
  let buttons = parse content in
    putStrLn (show (part2 buttons))

part1 :: [Button] -> Int
part1 buttons = sum (iterate (statesAfterApply buttons) (Set.singleton 0) !! 3)

part2 :: [Button] -> Int
part2 buttons = sumUntilEmpty (newStatesAfterApply buttons <$> (iterate (statesAfterApply buttons) (Set.singleton 0)))

sumUntilEmpty :: [Set.Set Int] -> Int
sumUntilEmpty = sum . map sum . takeWhile (not . Set.null)

data Button
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Char Char
  | Octale
  | Backspace
  deriving (Show)

newStatesAfterApply :: [Button] -> Set.Set Int -> Set.Set Int
newStatesAfterApply buttons states = Set.difference (statesAfterApply buttons states) states

statesAfterApply :: [Button] -> Set.Set Int -> Set.Set Int
statesAfterApply buttons states = Set.unions (applyButtonOnEach states <$> buttons)

applyButtonOnEach :: Set.Set Int -> Button -> Set.Set Int
applyButtonOnEach xs button = Set.map (applyButton button) xs

applyButton :: Button -> Int -> Int
applyButton button x =
  let value = case button of
          Append n -> 10 * x + n
          Multiply n -> n * x
          Divide n -> x `div` n
          Replace a b -> read [if char == a then b else char | char <- show x]
          Octale -> read (showOct x "")
          Backspace -> x `div` 10
  in if value > 9999 then x else value

parse :: String -> [Button]
parse input = parseButton <$> (words input)

parseButton :: String -> Button
parseButton "[oct]" = Octale
parseButton "[bksp]" = Backspace
parseButton input = case (drop 1 input) of
  '*':input -> Multiply (read (dropLastChar input))
  '/':input -> Divide (read (dropLastChar input))
  input -> case (splitOn "->" (dropLastChar input)) of
    [a] -> Append (read a)
    [a, b] -> Replace (head a) (head b)

dropLastChar :: String -> String
dropLastChar input = take (length input - 1) input

permutation :: Int -> [a] -> [[a]]
permutation 0 _ = [[]]
permutation n xs | n > length xs = []
permutation n xs = [x:ys | x <- xs, ys <- permutation (n - 1) xs]

select :: [a] -> [(a, [a])]
select [] = []
select (x:xs) = (x, xs) : [(y, x:ys) | (y, ys) <- select xs]