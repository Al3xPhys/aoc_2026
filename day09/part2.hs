{-# LANGUAGE FlexibleContexts #-}

import qualified Data.Sequence as Seq
import qualified Data.Array.Unboxed as UA
import qualified Data.Set as S
import Data.Array.ST
import Data.Ix (inRange)
import Control.Monad.ST
import Control.Monad (foldM, forM_)
import Data.Bits
import Data.Word (Word8)

type Coordinate = (Int, Int)
data Direction = North | East | South | West deriving (Eq, Show, Enum, Bounded)
data Shape = Vertical | Horizontal | CornerF | Corner7 | CornerL | CornerJ | Obstruction deriving (Eq, Show, Enum)
type Queue = Seq.Seq Coordinate
type ShapeMask = Word8
type BitGrid = UA.UArray Coordinate ShapeMask
type MutableBitGrid s = STUArray s Coordinate ShapeMask
type ComponentMap = UA.UArray Coordinate Int
type MutableComponentMap s = STUArray s Coordinate Int

directions :: [Direction]
directions = [minBound .. maxBound]

directionMask :: Direction -> ShapeMask
directionMask North = shapeToMask [Vertical, CornerL, CornerJ]
directionMask East = shapeToMask [Horizontal, CornerF, CornerL]
directionMask South = shapeToMask [Vertical, CornerF, Corner7]
directionMask West = shapeToMask [Horizontal, Corner7, CornerJ]


getNeighbours :: Coordinate -> Direction -> Coordinate
getNeighbours (x, y) North = (x-1, y)
getNeighbours (x, y) East = (x, y+1)
getNeighbours (x, y) South = (x+1, y)
getNeighbours (x, y) West = (x, y-1)

opposite :: Direction -> Direction
opposite North = South
opposite East = West
opposite South = North
opposite West = East


baseCost :: Shape -> Int
baseCost Vertical = 2
baseCost Horizontal = 3
baseCost CornerF = 5
baseCost Corner7 = 7
baseCost CornerL = 11
baseCost CornerJ = 13
baseCost Obstruction = 0


parseTile :: Char -> [Shape]
parseTile '|' = [Vertical]
parseTile '-' = [Horizontal]
parseTile 'F' = [CornerF]
parseTile '7' = [Corner7]
parseTile 'L' = [CornerL]
parseTile 'J' = [CornerJ]
parseTile '#' = [Obstruction]
parseTile '.' = [Vertical, Horizontal, CornerF, Corner7, CornerL, CornerJ]


main :: IO ()
main = do
    content <- readFile "input.txt"
    let grid = parseBitGrid (lines content)
        solvedGrid = solve grid
        compMap = getComponents solvedGrid

    putStrLn $ "Unresolved: " ++ show (countUnresolved solvedGrid)
    putStrLn $ "Contradictions: " ++ show (countContradictions solvedGrid)
    putStrLn $ "Components: " ++ show (componentCount compMap)
    putStrLn $ "Total cost: " ++ show (totalCostMask solvedGrid)

shapeMask :: Shape -> ShapeMask
shapeMask shape = bit (fromEnum shape)

shapeToMask :: [Shape] -> ShapeMask
shapeToMask shapes = foldr ((.|.) . shapeMask) 0 shapes

parseBitGrid :: [String] -> BitGrid
parseBitGrid rows =
    let height = length rows
        width = length (head rows)
        gridBounds = ((0, 0), (height - 1, width - 1))
        assocList = [ ((i, j), shapeToMask (parseTile tile)) | (i, row) <- zip [0..] rows, (j, tile) <- zip [0..] row ]
    in UA.array gridBounds assocList



canConnect :: ShapeMask  -> Direction -> Bool
canConnect mask dir = (mask .&. directionMask dir) /= 0

canDisconnect :: ShapeMask -> Direction -> Bool
canDisconnect mask dir = (mask .&. complement (directionMask dir)) /= 0

mustConnect :: ShapeMask -> Direction -> Bool
mustConnect mask dir = canConnect mask dir && not (canDisconnect mask dir)

connectedComponent :: BitGrid -> Coordinate -> S.Set Coordinate
connectedComponent grid start = go S.empty [start]
    where
        go visited [] = visited
        go visited (coord:rest)
            | coord `S.member` visited = go visited rest
            | otherwise =
                let newVisited = S.insert coord visited
                    neighbours = connectedNeighbours grid coord
                    newQueue = neighbours ++ rest
                in go newVisited newQueue

connectedNeighbours :: BitGrid -> Coordinate -> [Coordinate]
connectedNeighbours grid coord =
    let mask = grid UA.! coord
        guardedNeighbours = [(getNeighbours coord dir, dir) | dir <- directions]
    in [neighbourCoord | (neighbourCoord, dir) <- guardedNeighbours, mustConnect mask dir, inRange (UA.bounds grid) neighbourCoord]

getComponents :: BitGrid -> ComponentMap
getComponents grid = runSTUArray $ do
    let bounds = UA.bounds grid
    mcompMap <- newArray bounds (-1) :: ST s (MutableComponentMap s)
    let coords = UA.indices grid
    let go _ [] = return ()
        go compId (coord:rest) = do
            compVal <- readArray mcompMap coord
            if compVal /= (-1) || grid UA.! coord == shapeMask Obstruction
                then go compId rest
                else do
                    let componentCoords = S.toList (connectedComponent grid coord)
                    mapM_ (\c -> writeArray mcompMap c compId) componentCoords
                    go (compId + 1) rest
    go 0 coords
    return mcompMap

componentCount :: ComponentMap -> Int
componentCount compMap = 1 + maximum (-1 : UA.elems compMap)

wouldCloseLoop :: BitGrid -> ComponentMap -> Coordinate -> Direction -> Bool
wouldCloseLoop grid compMap coord dir =
    let neighbourCoord = getNeighbours coord dir
        gridBounds = UA.bounds grid
        mask = grid UA.! coord
    in if inRange gridBounds neighbourCoord
        then let comp1 = compMap UA.! coord
                 comp2 = compMap UA.! neighbourCoord
             in comp1 /= (-1) && comp2 /= (-1) && comp1 == comp2 && canConnect mask dir && not (mustConnect mask dir)
        else False

reduceLoopTile :: BitGrid -> ComponentMap -> Coordinate -> ShapeMask
reduceLoopTile grid compMap coord =
    let mask = grid UA.! coord
        forbiddenDirections = filter (wouldCloseLoop grid compMap coord) directions
    in foldl (\acc dir -> acc .&. complement (directionMask dir)) mask forbiddenDirections

eliminateLoops :: BitGrid -> BitGrid
eliminateLoops grid =
    let compMap = getComponents grid
        numComponents = componentCount compMap
    in if numComponents == 1
        then grid
        else runSTUArray $ do
            mgrid <- thaw grid
            let coords = UA.indices grid
            forM_ coords $ \coord -> do
                let newMask = reduceLoopTile grid compMap coord
                writeArray mgrid coord newMask
            return mgrid
        
solve :: BitGrid -> BitGrid
solve grid =
    let propagatedGrid = solveBitGrid grid
        reducedGrid = eliminateLoops propagatedGrid
    in if reducedGrid == propagatedGrid
        then reducedGrid
        else solve reducedGrid

countUnresolved :: BitGrid -> Int
countUnresolved grid = length (filter (\mask -> popCount mask > 1) (UA.elems grid))

countContradictions :: BitGrid -> Int
countContradictions grid = length (filter (== 0) (UA.elems grid))

reduceDirection :: ShapeMask -> ShapeMask -> Direction -> ShapeMask
reduceDirection mask neighbourMask dir =
    let connects = canConnect neighbourMask (opposite dir)
        disconnects = canDisconnect neighbourMask (opposite dir)
    in case (connects, disconnects) of
        (True, True)   -> mask
        (True, False)  -> mask .&. directionMask dir
        (False, True)  -> mask .&. complement (directionMask dir)
        (False, False) -> 0

getNeighbourMask :: MutableBitGrid s -> Coordinate -> Direction -> ST s ShapeMask
getNeighbourMask mgrid coord dir = do
    let neighbourCoord = getNeighbours coord dir
    gridBounds <- getBounds mgrid
    if inRange gridBounds neighbourCoord
        then readArray mgrid neighbourCoord
        else return (shapeMask Obstruction)


reduceTileMask :: MutableBitGrid s -> Coordinate -> ShapeMask -> ST s ShapeMask
reduceTileMask mgrid coord mask = foldM (\acc dir -> do { neighbourMask <- getNeighbourMask mgrid coord dir; return $ reduceDirection acc neighbourMask dir }) mask directions

propagateMask :: MutableBitGrid s -> Queue -> ST s ()
propagateMask mgrid queue =
    case Seq.viewl queue of
        Seq.EmptyL -> return ()
        coord Seq.:< restQueue -> do
            oldShapes <- readArray mgrid coord
            newShapes <- reduceTileMask mgrid coord oldShapes
            if oldShapes == newShapes
                then propagateMask mgrid restQueue
                else do
                    writeArray mgrid coord newShapes
                    gridBounds <- getBounds mgrid
                    let neighbourCoords = map (getNeighbours coord) directions
                        validNeighbours = filter (inRange gridBounds) neighbourCoords
                        newQueue = restQueue Seq.>< Seq.fromList validNeighbours
                    propagateMask mgrid newQueue

solveBitGrid:: BitGrid -> BitGrid
solveBitGrid grid = runSTUArray $ do
    mgrid <- thaw grid
    propagateMask mgrid (initialBitQueue grid)
    return mgrid

initialBitQueue :: BitGrid -> Queue
initialBitQueue grid = Seq.fromList (UA.indices grid)


tileCostMask :: Coordinate -> ShapeMask -> Int
tileCostMask (r, c) mask | popCount mask == 1 =
        let shapeIndex = countTrailingZeros mask
            shape = toEnum shapeIndex :: Shape
        in baseCost shape * (1 + r + 1000 * c) | otherwise = 0

totalCostMask :: BitGrid -> Int
totalCostMask grid = sum [tileCostMask coord mask | (coord, mask) <- UA.assocs grid]