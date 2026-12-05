import Numeric (showOct)
import Data.List (nub)

main :: IO()
main = do
    content <- readFile "input.txt"
    let buttons = parseInput content
    let buttonFunctions = map parseButton buttons
    print(sum (reachableStates buttonFunctions))

parseInput :: String -> [String]
parseInput content =
    let buttons = words content
        cleanButtons = map (filter (\c -> c /= '[' && c /= ']')) buttons
    in cleanButtons

parseButton :: String -> (Integer -> Integer)
parseButton "oct" = octal
parseButton "bksp" = backspace
parseButton ('*':xs) = multiply (read xs)
parseButton ('/':xs) = divide (read xs)
parseButton [a, '-', '>', b] = replace a b
parseButton xs = append (read xs)

multiply :: Integer -> Integer -> Integer
multiply x y = x * y

divide :: Integer -> Integer -> Integer
divide x y = y `div` x

backspace :: Integer -> Integer
backspace x = x `div` 10

append :: Integer -> Integer -> Integer
append a x =
    let digits = show a
        multiplier = 10 ^ length digits
    in x * multiplier + a

replace :: Char -> Char -> Integer -> Integer
replace a b x = 
    let digits = show x
        replacedDigits = map (\c -> if c == a then b else c) digits
    in read replacedDigits

octal :: Integer -> Integer
octal x = 
    let octalString = showOct x ""
    in read octalString

nextStates :: [Integer -> Integer] -> [Integer] -> [Integer]
nextStates buttonFunctions currentStates = 
    let newStates = [f state | f <- buttonFunctions, state <- currentStates]
    in nub newStates

reachableStates :: [Integer -> Integer] -> [Integer]
reachableStates buttons =
    let s0 = [0]
        s1 = nextStates buttons s0
        s2 = nextStates buttons s1
        s3 = nextStates buttons s2
        allStates = (s0 ++ s1 ++ s2 ++ s3)
    in nub allStates