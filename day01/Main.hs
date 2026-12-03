import Data.List (nub, sortOn)
import qualified Data.Ord

main :: IO ()

main = do
    content <- readFile "input.txt"
    let input = lines content
    let numbers = map read input :: [Int]
    let answer = calculateAnswer numbers
    print answer

frequencies :: [Int] -> [(Int, Int)]
frequencies xs = map (\x -> (x, countOccurrences x xs)) (nub xs)

topThree :: [(Int, Int)] -> [(Int, Int)]
topThree = take 3 . sortOn (Data.Ord.Down . snd)

bottomThree :: [(Int, Int)] -> [(Int, Int)]
bottomThree = take 3 . sortOn snd

countOccurrences :: Int -> [Int] -> Int
countOccurrences n = length . filter (== n)

calculateAnswer :: [Int] -> (Int, Int)
calculateAnswer numbers = (top_freq, bottom_freq)
  where
    top_freq = product . map fst . topThree $ frequencies numbers
    bottom_freq = product . map fst . bottomThree $ frequencies numbers