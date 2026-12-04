-- | Day 3.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day03
  ( part1
  , part2
  ) where

type Tree = (Int, Int)

parseInput :: String -> [Tree]
parseInput input = map (\(_, x, y) -> (x, y)) onlyHashtag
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
checkForSquare :: Tree -> [Tree] -> [Bool]
checkForSquare x xs = map (check x) (filter (\(_, t2y) -> snd x == t2y) xs)
  where bottomLeft  (tx, ty)  d       = (tx, ty + d)     `elem` xs
        bottomRight (tx, ty)  d       = (tx + d, ty + d) `elem` xs
        distance    (t1x, _) (t2x, _) = t2x - t1x
        check t1 t2 = bottomLeft  t1 (distance t1 t2) &&
                      bottomRight t1 (distance t1 t2)

-- | Giant bool array of all squares tried and their result
checkAllSquares :: [Tree] -> [Bool]
checkAllSquares []     = []
checkAllSquares (x:xs) = checkForSquare x xs ++ checkAllSquares xs

part1 :: String -> String
part1 input = show $ sum $ map fromEnum $ checkAllSquares $ parseInput input

part2 :: String -> String
part2 _ = "not implemented"
