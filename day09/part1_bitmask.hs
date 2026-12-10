import Data.Array
import qualified Data.Sequence as Seq
import Data.Array.ST
import Control.Monad.ST
import Control.Monad (filterM)
import Data.Bits
import Data.Word (Word8)
import Data.Array.Unboxed (UArray)
import qualified Data.Array.Unboxed as UA
import Control.Monad (filterM, foldM)

type Coordinate = (Int, Int)
data Direction = North | East | South | West deriving (Eq, Show)
data Shape = Vertical | Horizontal | CornerF | Corner7 | CornerL | CornerJ | Obstruction deriving (Eq, Show, Enum)
type Grid = Array Coordinate [Shape]
type MutableGrid s = STArray s Coordinate [Shape]
type Queue = Seq.Seq Coordinate
type ShapeMask = Word8
type BitGrid = UA.UArray Coordinate ShapeMask
type MutableBitGrid s = STUArray s Coordinate ShapeMask

main :: IO ()
main = do
    content <- readFile "input.txt"
    let grid = parseBitGrid (lines content)
        solvedGrid = solveBitGrid grid
        result = totalCostMask solvedGrid
    print result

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

directionMask :: Direction -> ShapeMask
directionMask North = shapeToMask [Vertical, CornerL, CornerJ]
directionMask East = shapeToMask [Horizontal, CornerF, CornerL]
directionMask South = shapeToMask [Vertical, CornerF, Corner7]
directionMask West = shapeToMask [Horizontal, Corner7, CornerJ]

canConnect :: ShapeMask  -> Direction -> Bool
canConnect mask dir = (mask .&. directionMask dir) /= 0

canDisconnect :: ShapeMask -> Direction -> Bool
canDisconnect mask dir = (mask .&. complement (directionMask dir)) /= 0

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


reduceTileMask :: MutableBitGrid s -> Coordinate -> ST s ShapeMask
reduceTileMask mgrid coord = do
    mask <- readArray mgrid coord
    let directions = [North, East, South, West]
    foldM (\acc dir -> do
        neighbourMask <- getNeighbourMask mgrid coord dir
        return $ reduceDirection acc neighbourMask dir) mask directions

propagateMask :: MutableBitGrid s -> Queue -> ST s ()
propagateMask mgrid queue =
    case Seq.viewl queue of
        Seq.EmptyL -> return ()
        coord Seq.:< restQueue -> do
            oldShapes <- readArray mgrid coord
            newShapes <- reduceTileMask mgrid coord
            if oldShapes == newShapes
                then propagateMask mgrid restQueue
                else do
                    writeArray mgrid coord newShapes
                    gridBounds <- getBounds mgrid
                    let directions = [North, East, South, West]
                        neighbourCoords = map (getNeighbours coord) directions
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