module Main (main) where

import Data.List (intercalate)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Days (solutions)

-- | Usage:
--   adventofcode2026 <day> [part] [input-file]
--   adventofcode2026 <day>            -- reads inputs/dayNN.txt, runs both parts
--   adventofcode2026 <day> <1|2>      -- runs one part
--   adventofcode2026 list             -- lists implemented days
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"] -> putStrLn (intercalate ", " (map (show . fst) solutions))
    (dayArg : rest) -> case reads dayArg of
      [(day, "")] -> runDay day rest
      _ -> usage
    [] -> usage

runDay :: Int -> [String] -> IO ()
runDay day args = do
  case lookup day solutions of
    Nothing -> do
      hPutStrLn stderr ("Day " ++ show day ++ " is not implemented yet.")
      exitFailure
    Just (part1, part2) -> do
      let (partSel, fileArgs) = case args of
            (p : rest) | p == "1" || p == "2" -> (Just p, rest)
            _ -> (Nothing, args)
          inputFile = case fileArgs of
            (f : _) -> f
            [] -> "inputs/day" ++ pad day ++ ".txt"
          pad n = let s = show n in if length s < 2 then '0' : s else s
      input <- readFile inputFile
      case partSel of
        Just "1" -> putStrLn (part1 input)
        Just "2" -> putStrLn (part2 input)
        _ -> do
          putStrLn ("Part 1: " ++ part1 input)
          putStrLn ("Part 2: " ++ part2 input)

usage :: IO ()
usage = do
  hPutStrLn stderr "Usage: adventofcode2026 <day> [1|2] [input-file] | list"
  exitFailure
