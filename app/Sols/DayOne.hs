module Sols.DayOne where

import Data.List as List
import Data.Map as Map

makeSortedFreqMap :: String -> [(String, Int)]
makeSortedFreqMap d =
  let dLines = lines d
      -- perform some function on the values of all pairs with identical keys
      -- we are adding up their counts here which were initially set to 1
      freqCountMap = Map.fromListWith (+) [(w, 1) | w <- dLines]
      
      -- sorting on maps can only be done on comparison of the keys
      -- we need to convert the map to list of pairs first and compare the second values
      listFromMap = Map.toList freqCountMap
      
      -- sort the list based on the second value of the pair
      sortedList = List.sortOn snd listFromMap
   in sortedList

getTopThreeProd :: [(String, Int)] -> Int
getTopThreeProd freqList =
  -- reverse the ascending list to make it descending
  -- take the first 3 elements and take the first value from the pair
  -- convert the 3 values into Int from String and get their product
  let prod = product . List.map ((read :: String -> Int) . fst) . List.take 3 . reverse $ freqList
   in prod

getBottomThreeProd :: [(String, Int)] -> Int
getBottomThreeProd freqList =
  -- do the same as getTopThreeProd except the reversing part because we want the
  -- lowest 3 counts
  let prod = product . List.map ((read :: String -> Int) . fst) . List.take 3 $ freqList
   in prod
   
solveDayOne :: IO ()
solveDayOne = do
    inputData <- readFile "./inputs/day1.txt"
    let freqMap = makeSortedFreqMap inputData
    let part1Ans = getTopThreeProd freqMap
    let part2Ans = getBottomThreeProd freqMap
    putStrLn $ "day 1 part 1: " ++ show part1Ans
    putStrLn $ "day 1 part 2: " ++ show part2Ans
    