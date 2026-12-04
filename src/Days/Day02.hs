-- | Day 2.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day02
  ( part1
  , part2
  ) where

import Data.List.HT (mapAdjacent)
import Data.List (delete)

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Enum, Eq, Ord)

parseWaypoint :: Char -> Waypoint
parseWaypoint 'r' = Red
parseWaypoint 'o' = Orange
parseWaypoint 'y' = Yellow
parseWaypoint 'g' = Green
parseWaypoint 'b' = Blue
parseWaypoint 'v' = Violet
parseWaypoint _ = undefined

parseInput :: String -> [Waypoint]
parseInput = map parseWaypoint

-- | When the next waypoint is in front, do from w2 - w1. When it is behind us, add 6 (number of waypoints)
getDistance :: Waypoint -> Waypoint -> Int
getDistance w1 w2 | w1 < w2 = fromEnum w2 - fromEnum w1
                  | otherwise = 6 + fromEnum w2 - fromEnum w1

-- | mapAdjacent is like running zip on the list first
totalDistances :: [Waypoint] -> [Int]
totalDistances = mapAdjacent getDistance

-- | Find the maximum distance waypoint from current. Do not run on empty list, will always return Red (fix with Maybe?)
getFurthestDistance :: Waypoint -> [Waypoint] -> Waypoint
getFurthestDistance origin xs = fst $ foldl foldStep (Red, 0) xs
  where foldStep (oldWpt, maxDist) dest = if getDistance origin dest > maxDist
                                          then (dest, getDistance origin dest)
                                          else (oldWpt, maxDist)

-- | Recursive function which finds the next item with the furthest distance
reorderList :: [Waypoint] -> [Waypoint]
reorderList [] = []
reorderList [x] = [x]
reorderList (x:xs) = x : reorderList (next : delete next xs)
  where next = getFurthestDistance x xs

part1 :: String -> String
part1 input = show $ sum $ totalDistances (Red : parseInput input)

part2 :: String -> String
part2 input = show $ sum $ totalDistances $ reorderList $ Red : parseInput input
