module Days
  ( Day
  , solutions
  ) where

import qualified Days.Day01 as Day01
import qualified Days.Day02 as Day02
import qualified Days.Day03 as Day03
import qualified Days.Day04 as Day04
import qualified Days.Day05 as Day05
import qualified Days.Day07 as Day07
import qualified Days.Day08 as Day08

-- | A day's two parts, both taking the raw puzzle input as text.
type Day = (String -> String, String -> String)

-- | Registry of all implemented days, keyed by day number (1-25).
solutions :: [(Int, Day)]
solutions =
  [ (1, (Day01.part1, Day01.part2))
  , (2, (Day02.part1, Day02.part2))
  , (3, (Day03.part1, Day03.part2))
  , (4, (Day04.part1, Day04.part2))
  , (5, (Day05.part1, Day05.part2))
  , (7, (Day07.part1, Day07.part2))
  , (8, (Day08.part1, Day08.part2))
  ]
