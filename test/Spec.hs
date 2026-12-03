module Main (main) where

import Days (solutions)

main :: IO ()
main = do
  putStrLn ("Implemented days: " ++ show (map fst solutions))
