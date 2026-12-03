import Data.List (elemIndex, findIndex, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Ord
import Distribution.Compat.CharParsing (CharParsing(char))

main :: IO ()

main = do
    instructionString <- readFile "input.txt"
    let filteredString = filter (/= '\n') instructionString
    print (sum (process 'r' filteredString))

process :: Char -> String -> [Int]
process current [] = []
process current (x:xs) = distance current x : process x xs

waypointIndex :: Char -> Maybe Int
waypointIndex target = elemIndex target "roygbv"

distance :: Char -> Char -> Int
distance current target = if current == target then 6 else (targetIndex - currentIndex) `mod` 6
  where
    currentIndex = fromMaybe (-1) (waypointIndex current)
    targetIndex = fromMaybe (-1) (waypointIndex target)
