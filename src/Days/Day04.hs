-- | Day 4.
-- Replace the bodies of 'part1' and 'part2' with the real puzzle logic.
module Days.Day04
  ( part1
  , part2
  ) where

import Data.Foldable (minimumBy)
import Data.Function (on)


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
parseBarcode _ = undefined

parseLine :: String -> [Barcode]
parseLine = map parseBarcode

parseInput :: String -> [[Barcode]]
parseInput input = map parseLine (lines input)

isInstructionValid :: [Barcode] -> [Barcode] -> Bool
isInstructionValid [] _          = True
isInstructionValid _ []          = False
isInstructionValid (x:xs) (y:ys) = x `matches` y && isInstructionValid xs (ys ++ [y])
  where matches Wildcard _ = True
        matches _ Wildcard = error "Geen wildcard in instruction"
        matches a b = a == b

generateInstruction :: [Barcode] -> [Barcode]
generateInstruction [] = []
generateInstruction xs = recurse xs []
  where
    recurse []     instr = instr
    recurse (y:ys) instr | isInstructionValid xs instr = instr
                         | y == Wildcard = minimumBy (compare `on` length) (map (\x -> recurse ys (instr ++ [x])) normalBarcodes)
                         | otherwise = recurse ys (instr ++ [y])

part1 :: String -> String
part1 input = show $ sum $ map (length . generateInstruction) (parseInput input)

part2 :: String -> String
part2 _ = "not implemented"
