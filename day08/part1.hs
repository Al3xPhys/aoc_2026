main :: IO ()
main = do
    content <- readFile "input.txt"
    let (seed, start, pswLength) = parseInput (lines content)
    print (seed, start, pswLength)
    print(step seed 1 start pswLength)

parseInput :: [String] -> (String, Int, Int)
parseInput line = case map words line of
    [["Seed:", seed], 
     ["Password", "start:", start], 
     ["Password", "length:", length]] -> 
        (seed, read start, read length)

step :: String -> Int -> Int -> Int -> String
step str n start pswLength = 
    let appendedStr = reverse (take n (drop (n - 1) str))
        newStr = str ++ appendedStr
    in if length newStr >= start + pswLength
        then take pswLength (drop (start - 1) newStr)
        else step newStr (n + 1) start pswLength

