-- | Day 4.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day04
  ( part1
  , part2
  ) where

import           Data.Foldable (minimumBy)
import           Data.Function (on)
import           Data.List     (mapAccumL)
import           GHC.List      (unsnoc)

data Barcode = Red | Orange | Yellow | Green | Blue | Violet | Wildcard
  deriving (Show, Eq)

normalBarcodes :: [Barcode]
normalBarcodes = [Red, Orange, Yellow, Green, Blue, Violet]

parseBarcode :: Char -> Barcode
parseBarcode 'r' = Red
parseBarcode 'o' = Orange
parseBarcode 'y' = Yellow
parseBarcode 'g' = Green
parseBarcode 'b' = Blue
parseBarcode 'v' = Violet
parseBarcode '?' = Wildcard
parseBarcode _   = undefined

parseLine :: String -> [Barcode]
parseLine = map parseBarcode

parseInput :: String -> [[Barcode]]
parseInput input = map parseLine (lines input)

-- | Walk through barcode list, and loop through instruction list.
--   If an instruction does not match, return False
--   If they do match, recurse until we hit the end of the barcode list.
isInstructionValid :: [Barcode] -> [Barcode] -> Bool
isInstructionValid [] _          = True
isInstructionValid _ []          = False
isInstructionValid (x:xs) (y:ys) = x `matches` y && isInstructionValid xs (ys ++ [y])
  where matches Wildcard _ = True
        matches _ Wildcard = error "Geen wildcard in instruction"
        matches a b        = a == b

-- | Brute-force solution. Create an instruction by picking a non-wildcard letter if it's in the string
--   If we do encounter a Wildcard, take the shortest instruction list that is valid
generateInstruction :: [Barcode] -> [Barcode]
generateInstruction [] = []
generateInstruction xs = recurse xs []
  where
    recurse []     instr = instr
    recurse (y:ys) instr | isInstructionValid xs instr = instr
                         | y == Wildcard = minimumBy (compare `on` length) (map (\x -> recurse ys (instr ++ [x])) normalBarcodes)
                         | otherwise = recurse ys (instr ++ [y])

-- | Less brute-forcy solution. The accumFunc tries whether an instruction of length `i` can be valid,
--   By looping through all items and seeing if the current instruction has already been assigned
--   If yes, check if it matches and continue, if no, replace Wildcard with Colour.
--   When something does not match, stop early and return false
findCollisions :: [Barcode] -> Int -> [Barcode]
findCollisions xs i = moveBack $ fst $ mapAccumL accumFunc (replicate i Wildcard) xs
  where moveBack ys = case unsnoc ys of
                         Just (front, tailElem) -> tailElem : front
                         Nothing                -> []
        accumFunc [] _                     = ([], False)
        accumFunc (Wildcard:zs) y          = (zs ++ [y], True)
        accumFunc (z:zs) y | y == Wildcard = (zs ++ [z], True)
                           | z == y        = (zs ++ [y], True)
                           | otherwise     = ([], False)

part1 :: String -> String
part1 input = show $ sum $ map (length . generateInstruction) (parseInput input)

part2 :: String -> String
part2 input = show $ until (not . null . findCollisions (concat (parseInput input))) (+1) 1
