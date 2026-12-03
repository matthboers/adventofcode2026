-- | Day 1: example solution.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day01
  ( part1
  , part2
  ) where

import qualified Data.Map as Dictionary
import qualified Data.Map.Strict as Dictionary'
import Data.List ( sortOn )
import qualified Data.Ord

type Counter = Dictionary.Map Int Int

part1 :: String -> String
part1 input = show $ product $ getTopItems $ doFold input

getTopItems :: Counter -> [Int]
getTopItems items = take 3 (map fst sorted)
  where sorted = sortOn (Data.Ord.Down . snd) (Dictionary.toList items)

doFold :: String -> Counter
doFold input = foldl foldStep Dictionary.empty (parseInput input)

foldStep :: Counter -> Int -> Counter
foldStep m k = Dictionary'.insertWith (+) k 1 m

part2 :: String -> String
part2 _ = "not implemented"

parseInput :: String -> [Int]
parseInput x = map read (lines x)

