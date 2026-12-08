main :: IO ()
main = do
    content <- readFile "input.txt"
    let (seed, start, pswLength) = parseInput (lines content)
    print (solvePsw seed (start + 100000000000000) pswLength)

parseInput :: [String] -> (String, Int, Int)
parseInput line = case map words line of
    [["Seed:", seed], 
     ["Password", "start:", start], 
     ["Password", "length:", length]] -> 
        (seed, read start, read length)

getStepFromPosition :: Int -> Int -> Int
getStepFromPosition position seedLength = ceiling ((sqrt (fromIntegral (1 + 8 * (position - seedLength))) - 1) / 2) :: Int

getLengthFromStep :: Int -> Int -> Int
getLengthFromStep step seedLength = (step * (step + 1)) `div` 2 + seedLength

getPositionInPrevBlock :: Int -> Int -> Int
getPositionInPrevBlock position prevStrLength = position - prevStrLength

getOriginalPosition :: Int -> Int -> Int
getOriginalPosition step positionInPrevBlock = (2 * step) - positionInPrevBlock

solvePswChar :: String -> Int -> Char
solvePswChar seed start 
    | start <= length seed = seed !! (start - 1)
    | otherwise = 
        let step = getStepFromPosition start (length seed)
            prevStrLength = getLengthFromStep (step - 1) (length seed)
            positionInPrevBlock = getPositionInPrevBlock start prevStrLength
            originalPosition = getOriginalPosition step positionInPrevBlock
            -- check if originalPosition is within the bounds of the seed
            in solvePswChar seed originalPosition

solvePsw :: String -> Int -> Int -> String
solvePsw seed start pswLength = map (\i -> solvePswChar seed (start + i)) [0..(pswLength - 1)]