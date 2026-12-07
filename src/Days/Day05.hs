{- HLINT ignore "Redundant bracket" -}
module Days.Day05
  ( part1
  , part2
  ) where

import Numeric (showOct)
import Data.List (nub)
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe)

data Button = Append Int
            | Multiply Int
            | Divide Int
            | Replace Int Int
            | Octal
            | Backspace
    deriving (Show, Eq)

parseActions :: String -> [String]
parseActions input = words $ filter (\x -> x /= '[' && x /= ']') input

parseButton :: String -> Button
parseButton ('*' : a) = Multiply (read a)
parseButton ('/' : a) = Divide (read a)
parseButton (a : '-' : '>' : b) = Replace (read [a]) (read b)
parseButton "oct" = Octal
parseButton "bksp" = Backspace
parseButton a = Append (read a)

parseInput :: String -> [Button]
parseInput input = map parseButton (parseActions input)

clickButton :: Int -> Button -> Int
clickButton 0 (Append x) = x
clickButton y (Append x) = read (show y ++ show x)
clickButton y (Multiply x) = x * y
clickButton y (Divide x) = y `div` x
clickButton z (Replace x y) = read $ replaceFunc (show z) x y
clickButton x (Backspace) = fromMaybe 0 (readMaybe (init $ show x))
clickButton x (Octal) = read $ showOct x ""

replaceFunc :: String -> Int -> Int -> String
replaceFunc input x y = map (\z -> if z == cX then cY else z) input
    where cX = head $ show x
          cY = head $ show y

evaluate :: [Button] -> Int
evaluate = foldl' clickButton 0

allActionCombinations :: [Button] -> Int -> [[Button]]
allActionCombinations xs 0 = map ((: [])) xs
allActionCombinations xs i = [x : y | x <- xs, y <- smallerSteps]
    where smallerSteps = allActionCombinations xs (i-1)

part1 :: String -> String
part1 input = show $ sum $ nub $ map evaluate (allActionCombinations (parseInput input) 2)

part2 :: String -> String
part2 _ = "not implemented"