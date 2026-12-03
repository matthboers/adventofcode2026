module Days
  ( Day
  , solutions
  ) where

import qualified Days.Day01 as Day01

-- | A day's two parts, both taking the raw puzzle input as text.
type Day = (String -> String, String -> String)

-- | Registry of all implemented days, keyed by day number (1-25).
solutions :: [(Int, Day)]
solutions =
  [ (1, (Day01.part1, Day01.part2))
  ]
