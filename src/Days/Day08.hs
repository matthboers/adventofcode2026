module Days.Day08
  ( part1
  , part2
  ) where

type InputParams = (String, Int, Int)

parseInput :: String -> (String, Int, Int)
parseInput input = case map words $ lines input of
                   [
                    ["Seed:", seed],
                    ["Password", "start:", start],
                    ["Password", "length:", pwLength]
                    ] -> (seed, read start, read pwLength)
                   _ -> error $ "Could not parse" ++ input

generateFromSeed :: String -> Int -> String
generateFromSeed seed n = recursiveStep seed 0
  where
    -- | First arg should be a cy
    recursiveStep :: String -> Int -> String
    recursiveStep accum i | length accum >= n = accum
                          | i == 0            = recursiveStep seed (i+1)
                          | otherwise         = recursiveStep (accum ++ reverse (take i (drop (i - 1) (cycle accum)))) (i + 1)

generatePassword :: InputParams -> String
generatePassword (seed, start, pwLength) = take pwLength $ drop (start - 1) $ generateFromSeed seed (start + pwLength)

part1 :: String -> String
part1 input = generatePassword $ parseInput input

part2 :: String -> String
part2 input = let (seed, start, pwLength) = parseInput input
               in generatePassword (seed, start + 100000000000000, pwLength)
