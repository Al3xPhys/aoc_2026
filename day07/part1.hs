import qualified Data.HashMap.Strict as HM
import GHC.Clock (getMonotonicTimeNSec)
import Control.Exception (evaluate)
import Control.DeepSeq (force)

type Coordinate = (Rational, Rational)
type Location = String
type InstructionMap = HM.HashMap Location Instruction
type CoordinateMap = HM.HashMap Location Coordinate

data Instruction = Absolute Coordinate | Offset Coordinate Location | Between Location Location deriving (Show)

main :: IO ()
main = do
    start <- getMonotonicTimeNSec
    content <- readFile "input.txt"
    let instructionMap = HM.fromList (map parseLine (lines content))
    -- print instructionMap
    let (coord, _) = resolve instructionMap "SHOVEL" HM.empty
    evaluate (force coord)  -- Force evaluation to avoid lazy evaluation affecting timing
    print coord
    end <- getMonotonicTimeNSec
    print $ (fromIntegral (end - start)) / 1e6

parseLine :: String -> (Location, Instruction)
parseLine line = case words line of
    [a, "is", "at", coords] -> (a, Absolute (parseCoordinate coords))
    [a, "is", coords, "from", d] -> (a, (Offset (parseCoordinate coords) d))
    [a, "is", "between", b, "and", c] -> (a, (Between b c))

parseCoordinate :: String -> Coordinate
parseCoordinate str = let (x, y) = break (== ',') str in (parseInt x, parseInt (tail y))

parseInt :: String -> Rational
parseInt ('+':xs) = fromIntegral (read xs :: Integer)
parseInt xs = fromIntegral (read xs :: Integer)

resolve :: InstructionMap -> Location -> CoordinateMap -> (Coordinate, CoordinateMap)
resolve instructions name cache = case HM.lookup name cache of
    Just coord -> (coord, cache)
    Nothing -> case HM.lookup name instructions of
        Just (Absolute coord) -> (coord, HM.insert name coord cache)
        Just (Offset (dx, dy) refName) -> 
            let (refCoord, newCache) = resolve instructions refName cache
                newCoord = (fst refCoord + dx, snd refCoord + dy)
            in (newCoord, HM.insert name newCoord newCache)
        Just (Between loc1 loc2) -> 
            let (coord1, cache1) = resolve instructions loc1 cache
                (coord2, cache2) = resolve instructions loc2 cache1
                newCoord = ((fst coord1 + fst coord2) / 2, (snd coord1 + snd coord2) / 2)
            in (newCoord, HM.insert name newCoord cache2)
        Nothing -> error $ "Location " ++ name ++ " not found in instructions."
