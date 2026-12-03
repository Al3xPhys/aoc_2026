import Data.List (elemIndex, findIndex, sortBy, sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Ord
import Distribution.Compat.CharParsing (CharParsing(char))

import Criterion.Main
import Control.DeepSeq (force)
import Control.Exception (evaluate)


main :: IO ()
main = do
    content <- readFile "input.txt"
    instructions <- evaluate (force (filter (/= '\n') content))
    defaultMain [bench "Day 2 Part 1" $ nf calculateAnswer instructions]


calculateAnswer :: String -> Int
calculateAnswer instructions = sum (process 'r' instructions)

sortingIndex :: Char -> Maybe Int
sortingIndex target = (elemIndex target "rvbgyo")

process :: Char -> String -> [Int]
process current [] = []
process current (x:xs) = distance current x : process x xs

distance :: Char -> Char -> Int
distance current target = if current == target then 6 else (targetIndex - currentIndex) `mod` 6
  where
    currentIndex = fromMaybe (-1) (waypointIndex current)
    targetIndex = fromMaybe (-1) (waypointIndex target)

waypointIndex :: Char -> Maybe Int
waypointIndex target = elemIndex target "roygbv"

