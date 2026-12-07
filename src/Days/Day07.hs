module Days.Day07
  ( part1
  , part2
  ) where

import           Data.Map   (Map, fromList)
import           Data.Map   as Map (lookup)
import           Data.Maybe (fromMaybe)

type Coordinate = (Int, Int)

data Waypoint = At Coordinate | Between Waypoint Waypoint | From Coordinate Waypoint
  deriving (Show)

data IncompleteWaypoint = BetweenFunc String String (Waypoint -> Waypoint -> Waypoint) | FromFunc String (Waypoint -> Waypoint)

instance Show IncompleteWaypoint where
  show (BetweenFunc t1 t2 _) = "Between " ++ t1 ++ ", " ++ t2
  show (FromFunc t f)        = "From " ++ t ++ show (getCoordinate (f (At (0,0))))

getCoordinate :: Waypoint -> Coordinate
getCoordinate (At xy) = xy
getCoordinate (Between c1 c2) = let (cx1, cy1) = getCoordinate c1
                                    (cx2, cy2) = getCoordinate c2
                                in ((cx1 + cx2) `div` 2, (cy1 + cy2) `div` 2)
getCoordinate (From (x, y) c) = let (cx, cy) = getCoordinate c
                                in (cx + x, cy + y)

-- | Can be in the following shapes:
--     A is at 123,456
--     B is +15,-10 from A
--     C is between A and B
parseLine :: String -> (String, Either Waypoint IncompleteWaypoint)
parseLine input = case words input of
                    [name, _, "at", coords] -> (name, Left $ At (parseCoord coords) )
                    [name, _, coords, "from", target] -> (name, Right $ FromFunc target (From (parseCoord coords)) )
                    [name, _, "between", target1, "and", target2] -> (name, Right $ BetweenFunc target1 target2 Between )
                    _ -> undefined

parseCoord :: String -> Coordinate
parseCoord s = let (x, y) = break (== ',') s
               in (readNum x, readNum (tail y))
  where
    readNum ('+':rest) = read rest
    readNum str        = read str

parseInput :: String -> Map String (Either Waypoint IncompleteWaypoint)
parseInput input = fromList $ map parseLine (lines input)


solveForWaypoint :: String -> Map String (Either Waypoint IncompleteWaypoint) -> Waypoint
solveForWaypoint name points = doWorkWithItemFromMap $ fromMaybe undefined (Map.lookup name points)
  where
    doWorkWithItemFromMap (Left c) = c
    doWorkWithItemFromMap (Right (BetweenFunc t1 t2 f)) = f (solveForWaypoint t1 points) (solveForWaypoint t2 points)
    doWorkWithItemFromMap (Right (FromFunc t f)) = f (solveForWaypoint t points)

part1 :: String -> String
part1 input = show $ getCoordinate $ solveForWaypoint "SHOVEL" (parseInput input)

part2 :: String -> String
part2 _ = "not implemented"
