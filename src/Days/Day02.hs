-- | Day 2.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day02
  ( part1
  , part2
  ) where

import Data.List.HT (mapAdjacent)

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
parseInput input = Red : map parseWaypoint input

getDistance :: Waypoint -> Waypoint -> Int
getDistance w1 w2 | w1 < w2 = fromEnum w2 - fromEnum w1
                  | otherwise = 6 + fromEnum w2 - fromEnum w1

part1Step :: [Waypoint] -> [Int]
part1Step = mapAdjacent getDistance

part1 :: String -> String
part1 input = show $ sum $ part1Step (parseInput input)

part2 :: String -> String
part2 _ = "not implemented"
