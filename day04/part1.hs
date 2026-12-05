import Data.List (nub)

main :: IO()
main = do
    content <- readFile "input.txt"
    let barcodes = lines content
    -- print(totalInstructions barcodes)
    print(totalInstructions barcodes)

getGroup :: String -> Int -> Int -> String
-- this should start at start index and return every character at the step index until the end of the string
getGroup str start step = 
    if start >= length str then ""
    else (str !! start) : getGroup str (start + step) step

isValidGroup :: String -> Bool
isValidGroup group = 
    let knownColors = filter (/= '?') group
    in length (nub knownColors) <= 1 -- after removing ?, check if all remaining chars are the same

isValidLength :: String -> Int -> Bool
-- checks if the repeating pattern of length "step" can reproduce the barcode without conflicting colours 
isValidLength barcode step =
    let start = [0 .. step - 1]
        groups = map (\i -> getGroup barcode i step) start
    in all isValidGroup groups

minimumInstuctions :: String -> Int
-- returns the minimum number of instructions needed to reproduce the barcode, or -1 if impossible
minimumInstuctions barcode = 
    let steps = [1 .. length barcode]
        validSteps = filter (isValidLength barcode) steps
    in if null validSteps then -1 else head validSteps

totalInstructions :: [String] -> Int
-- returns the total number of instructions needed to produce all barcodes, or -1 if any barcode is impossible
totalInstructions barcodes = sum (map minimumInstuctions barcodes)