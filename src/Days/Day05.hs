{- HLINT ignore "Redundant bracket" -}
module Days.Day05
  ( part1
  , part2
  ) where

import Numeric (showOct)
import Data.List (nub)
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe, mapMaybe)
import Debug.Trace (trace)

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

clickButtonSafe :: Maybe Int -> Button -> Maybe Int
clickButtonSafe Nothing _ = Nothing
clickButtonSafe (Just x) b = let result = clickButton x b
                             in if result > 9999 then Nothing else Just result

replaceFunc :: String -> Int -> Int -> String
replaceFunc input x y = map (\z -> if z == cX then cY else z) input
    where cX = head $ show x
          cY = head $ show y

evaluate :: [Button] -> Int
evaluate = foldl' clickButton 0

evaluateSafe :: [Button] -> Maybe Int
evaluateSafe = foldl' clickButtonSafe (Just 0)

allActionCombinations :: [Button] -> Int -> [[Button]]
allActionCombinations xs 0 = map ((: [])) xs
allActionCombinations xs i = [x : y | x <- xs, y <- smallerSteps]
    where smallerSteps = allActionCombinations xs (i-1)

-- Pseudocode:
--   Start with every button, evaluate the outcome
--   If we have seen the result before, discard
--   If the result is Nothing, discard
--   All leftover results get evaluated with every button until no new results are generated
allSafeCombinations :: [Button] -> [[Button]]
allSafeCombinations actions = fst $ recursiveStep (map ((: [])) actions) [0]
    where
        recursiveStep :: [[Button]] -> [Int] -> ([[Button]], [Int])
        recursiveStep  [] r = ([], r)
        recursiveStep  a r = let
                                (newA, newR) = recursiveStep (nextActions a r) (nub (r ++ (newResults a r)))
                             in
                                trace (show (length a))
                                ((newActions a r) ++ newA, r ++ newR)

        actionWithResult r = zip (map evaluateSafe r) r
        filterStep     a r = filter (maybe False (`notElem` r) . fst) (actionWithResult a)
        newResults     a r = mapMaybe fst (filterStep a r)
        newActions     a r = map snd (filterStep a r)
        nextActions    a r = [y ++ [x] | x <- actions, y <- newActions a r]

part1 :: String -> String
part1 input = show $ sum $ nub $ map evaluate (allActionCombinations (parseInput input) 2)

part2 :: String -> String
part2 input = show $ sum $ nub $ map evaluate (allSafeCombinations (parseInput input))