module Sols.DayOne where

import Data.List as List
import Data.Map as Map

makeSortedFreqMap :: String -> [(String, Int)]
makeSortedFreqMap d =
  let dLines = lines d
      freqCountMap = Map.fromListWith (+) [(w, 1) | w <- dLines]
      listFromMap = Map.toList freqCountMap
      sortedList = List.sortOn snd listFromMap
   in sortedList

getTopThreeProd :: [(String, Int)] -> Int
getTopThreeProd freqList =
  let prod = product . List.map ((read :: String -> Int) . fst) . List.take 3 . reverse $ freqList
   in prod

getBottomThreeProd :: [(String, Int)] -> Int
getBottomThreeProd freqList =
  let prod = product . List.map ((read :: String -> Int) . fst) . List.take 3 $ freqList
   in prod
   
solveDayOne :: IO ()
solveDayOne = do
    inputData <- readFile "./inputs/day1.txt"
    let freqMap = makeSortedFreqMap inputData
    let part1Ans = getTopThreeProd freqMap
    let part2Ans = getBottomThreeProd freqMap
    print part1Ans
    print part2Ans
    