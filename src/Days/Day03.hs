-- | Day 3.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day03
  ( part1
  , part2
  ) where

import Data.Set (Set, fromList, member)
import qualified Data.Set as Set

type Tree = (Int, Int)

parseInput :: String -> Set Tree
parseInput input = fromList $ map (\(_, x, y) -> (x, y)) onlyHashtag
  where allCharacters = columns (rows input)
        onlyHashtag = filter (\(c, _, _) -> c == '#') allCharacters

-- | "#.#" becomes [('#', 0), ('.', 1), ('#', 2)]
rows :: String -> [[(Char, Int)]]
rows input = map (`zip` [0..]) (lines input)

-- | [('#', 0), ('.', 1), ('#', 2)] becomes [('#', 0, 0), ('.', 1, 0), ('#', 2, 0)]
columns :: [[(Char, Int)]] -> [(Char, Int, Int)]
columns xs = concatMap indexInside columnsIndexed
  where columnsIndexed = xs `zip` [0..]
        indexInside (ys, i) = map (\(c, x) -> (c, x, i)) ys

-- | For all other trees on the same row, return a bool if a square can be made from the coordinate list
checkForSquare :: Tree -> Set Tree -> [Bool]
checkForSquare x xs = map (check x) (Set.toList (Set.filter (\(_, t2y) -> snd x == t2y) xs))
  where bottomLeft  (tx, ty)  d       = member (tx, ty + d)     xs
        bottomRight (tx, ty)  d       = member (tx + d, ty + d) xs
        distance    (t1x, _) (t2x, _) = t2x - t1x
        check t1 t2 = let d = distance t1 t2
                      in bottomLeft t1 d && bottomRight t1 d

-- | Check all squares above and to the right of the current tree. With the way the list is traversed this guarantees all squares are checked.
checkRotatedSquares :: Tree -> Set Tree -> [Bool]
checkRotatedSquares t xs = map (check t) (possiblePoints t)
  where possiblePoints (t2x, t2y) = [p | x <- [1 .. 143], y <- [-143..0],
                                    let p = (t2x + x, t2y + y),
                                    member p xs]
        distance (t1x, t1y) (t2x, t2y) = (t2x - t1x, t2y - t1y)
        bottomLeft  (tx, ty) (dx, dy)  = member (tx - dy, ty + dx) xs
        bottomRight (tx, ty) (dx, dy)  = member (tx + dx - dy, ty + dx + dy) xs
        check t1 t2 = let d = distance t1 t2
                      in bottomLeft t1 d && bottomRight t1 d

-- | Giant bool array of all squares tried and their result
checkAllSquares :: Set Tree -> [Bool]
checkAllSquares xs = Set.foldr (\x acc -> checkForSquare x (Set.delete x xs) ++ acc) [] xs

checkAllRotatedSquares :: Set Tree -> [Bool]
checkAllRotatedSquares xs = Set.foldr (\x acc -> checkRotatedSquares x (Set.delete x xs) ++ acc) [] xs

part1 :: String -> String
part1 input = show $ sum $ map fromEnum $ checkAllSquares $ parseInput input

part2 :: String -> String
part2 input = show $ sum $ map fromEnum $ checkAllRotatedSquares $ parseInput input
