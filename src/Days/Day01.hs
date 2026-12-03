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

part2 :: String -> String
part2 input = show $ product $ getBottomItems $ doFold input

-- | Sorts the map from highest to lowest, and takes the top three keys
getTopItems :: Counter -> [Int]
getTopItems items = take 3 (map fst sorted)
  where sorted = sortOn (Data.Ord.Down . snd) (Dictionary.toList items)

-- | Sorts the map from lowest to highest, and takes the top three keys
getBottomItems :: Counter -> [Int]
getBottomItems items = take 3 (map fst sorted)
  where sorted = sortOn snd (Dictionary.toList items)

-- | Parses input in the shape of "1\n2\n3\n3" to a Map with the shape [(1,1), (2,1), (3,2)]
doFold :: String -> Counter
doFold input = foldl foldStep Dictionary.empty (parseInput input)
  where foldStep m k = Dictionary'.insertWith (+) k 1 m

parseInput :: String -> [Int]
parseInput x = map read (lines x)

