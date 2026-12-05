import Numeric (showOct)
import Data.List (nub)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)

main :: IO()
main = do
    content <- readFile "input.txt"
    let buttons = parseInput content
        buttonFunctions = map parseButton buttons
    print (searchStates buttonFunctions)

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

safePress :: (Integer -> Integer) -> Integer -> Integer 
safePress button x =
    let result = button x
    in if result > 9999 then x else result

searchStates :: [Integer -> Integer] -> Integer
searchStates buttons = runST $ do
    visited <- newArray (0, 9999) False
    writeArray visited 0 True
    explore buttons visited [0] 0

explore :: [Integer -> Integer] -> STUArray s Int Bool -> [Integer] -> Integer -> ST s Integer
explore buttons visited [] count = return count
explore buttons visited (state:states) count = do
    (pendingStates, newCount) <- processButtons buttons visited state states count
    newCount `seq` explore buttons visited pendingStates newCount

processButtons :: [Integer -> Integer] -> STUArray s Int Bool -> Integer -> [Integer] -> Integer -> ST s ([Integer], Integer)
processButtons [] visited state pending count = return (pending, count)
processButtons (button:buttons) visited state pending count = do
    let result = safePress button state
        index = fromIntegral result
    alreadyVisited <- readArray visited index
    if alreadyVisited
        then processButtons buttons visited state pending count
        else do
            writeArray visited index True
            let newPending = result : pending
                newCount = count + result
            newCount `seq` processButtons buttons visited state newPending newCount