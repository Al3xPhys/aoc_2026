import Data.List (nub)
import Data.Array.Unboxed (UArray, listArray, (!), bounds)

type Barcode = UArray Int Char

main :: IO()
main = do
    content <- readFile "input.txt"
    let barcodes = lines content
    -- remove new lines and make one long string
    let combinedBarcodes = concat (filter (/= "\n") (barcodes))
    print(minimumInstuctions combinedBarcodes)

toBarcode :: String -> Barcode
toBarcode str =
    let n = length str
    in listArray (0, n - 1) str

getGroup :: Barcode -> Int -> Int -> String
-- this should start at start index and return every character at the step index until the end of the string
getGroup barcode start step = 
    if start > snd (bounds barcode) then ""
    else (barcode ! start) : getGroup barcode (start + step) step
    
isValidGroup :: String -> Bool
isValidGroup group = 
    let knownColors = filter (/= '?') group
    in length (nub knownColors) <= 1

isValidLength :: Barcode -> Int -> Bool
isValidLength barcode step =
    let start = [0 .. step - 1]
        groups = map (\i -> getGroup barcode i step) start
    in all isValidGroup groups

minimumInstuctions :: String -> Int
minimumInstuctions barcode = 
    let steps = [1 .. length barcode]
        validSteps = filter (isValidLength (toBarcode barcode)) steps
    in if null validSteps then -1 else head validSteps
