module Main where

import Sols.DayOne
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["1"] -> solveDayOne
    _ -> putStrLn "Incorrect AoC day"
