# Advent of Code 2026 — Haskell

Solutions in Haskell, built with Cabal and Nix.

## Setup

Enter the development shell (provides GHC, cabal-install, and the Haskell language server):

```sh
nix develop
```

## Running a solution

Drop the puzzle input in `inputs/dayNN.txt` (zero-padded, e.g. `inputs/day01.txt`), then:

```sh
# Run both parts for a day (reads inputs/dayNN.txt)
cabal run adventofcode2026 -- 1

# Run a single part
cabal run adventofcode2026 -- 1 1
cabal run adventofcode2026 -- 1 2

# Use an explicit input file
cabal run adventofcode2026 -- 1 1 path/to/input.txt

# List implemented days
cabal run adventofcode2026 -- list
```

Without `nix develop`, you can also run the prebuilt package directly:

```sh
nix run .#default -- 1
```

## Adding a new day

1. Create `src/Days/DayNN.hs` exporting:

   ```haskell
   module Days.DayNN (part1, part2) where

   part1 :: String -> String
   part1 = undefined

   part2 :: String -> String
   part2 = undefined
   ```

2. Register it in `src/Days.hs`:

   ```haskell
   import qualified Days.DayNN as DayNN

   solutions =
     [ (1, (Day01.part1, Day01.part2))
     , (NN, (DayNN.part1, DayNN.part2))
     ]
   ```

3. Add `Days.DayNN` to `exposed-modules` in `adventofcode2026.cabal`.

## Building and testing

```sh
nix build .#default     # build the package
cabal test              # run the test suite (inside nix develop)
```
