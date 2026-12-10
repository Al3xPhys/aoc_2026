import Data.Array
import qualified Data.Sequence as Seq
import Data.Array.ST
import Control.Monad.ST
import Control.Monad (filterM)

type Coordinate = (Int, Int)
data Direction = North | East | South | West deriving (Eq, Show)
data Shape = Vertical | Horizontal | CornerF | Corner7 | CornerL | CornerJ | Obstruction deriving (Eq, Show, Enum)
type Grid = Array Coordinate [Shape]
type MutableGrid s = STArray s Coordinate [Shape]
type Queue = Seq.Seq Coordinate



main :: IO ()
main = do
    content <- readFile "input.txt"
    let grid = parseGrid (lines content)
        solvedGrid = solveGrid grid
        result = totalCost solvedGrid
    print result

solveGrid :: Grid -> Grid
solveGrid grid = runSTArray $ do
    mgrid <- thaw grid
    propagate mgrid (initialQueue grid)
    return mgrid

parseGrid :: [String] -> Grid
parseGrid rows =
    let height = length rows
        width = length (head rows)
        gridBounds = ((0, 0), (height - 1, width - 1))
        assocList = [ ((i, j), parseTile tile) | (i, row) <- zip [0..] rows, (j, tile) <- zip [0..] row ]
    in array gridBounds assocList

initialQueue :: Grid -> Queue
initialQueue grid = Seq.fromList (indices grid)

baseCost :: Shape -> Int
baseCost Vertical = 2
baseCost Horizontal = 3
baseCost CornerF = 5
baseCost Corner7 = 7
baseCost CornerL = 11
baseCost CornerJ = 13
baseCost Obstruction = 0

tileCost :: Coordinate -> [Shape] -> Int
 -- f(x,y) = 1 + x + 1000 * y
tileCost (x, y) [shape] = baseCost shape * (1 + x + 1000 * y)
tileCost _ _ = 0

totalCost :: Grid -> Int
totalCost grid = sum [tileCost coord shapes | (coord, shapes) <- assocs grid]

parseTile :: Char -> [Shape]
parseTile '|' = [Vertical]
parseTile '-' = [Horizontal]
parseTile 'F' = [CornerF]
parseTile '7' = [Corner7]
parseTile 'L' = [CornerL]
parseTile 'J' = [CornerJ]
parseTile '#' = [Obstruction]
parseTile '.' = [Vertical, Horizontal, CornerF, Corner7, CornerL, CornerJ]

getDirections :: Shape -> [Direction]
getDirections Vertical = [North, South]
getDirections Horizontal = [East, West]
getDirections CornerF = [South, East]
getDirections Corner7 = [South, West]
getDirections CornerL = [North, East]
getDirections CornerJ = [North, West]
getDirections Obstruction = []

opposite :: Direction -> Direction
opposite North = South
opposite East = West
opposite South = North
opposite West = East

compatibleShapes :: Shape -> Shape -> Direction -> Bool
compatibleShapes s1 s2 dir =
    let connects1 = dir `elem` getDirections s1
        connects2 = opposite dir `elem` getDirections s2
    in connects1 == connects2

getNeighbours :: Coordinate -> Direction -> Coordinate
getNeighbours (x, y) North = (x-1, y)
getNeighbours (x, y) East = (x, y+1)
getNeighbours (x, y) South = (x+1, y)
getNeighbours (x, y) West = (x, y-1)

getNeighbourShapes :: MutableGrid s -> Coordinate -> Direction -> ST s [Shape]
getNeighbourShapes mgrid coord dir = do
    let neighbourCoord = getNeighbours coord dir
    gridBounds <- getBounds mgrid
    if inRange gridBounds neighbourCoord
        then readArray mgrid neighbourCoord
        else return [Obstruction]

validDirection :: MutableGrid s -> Coordinate -> Shape -> Direction -> ST s Bool
validDirection mgrid coord shape dir = do
    neighbourShapes <- getNeighbourShapes mgrid coord dir
    return $ any (\neighbourShape -> compatibleShapes shape neighbourShape dir) neighbourShapes

validShape :: MutableGrid s -> Coordinate -> Shape -> ST s Bool
validShape mgrid coord shape = do
    let directions = [North, East, South, West]
    results <- mapM (validDirection mgrid coord shape) directions
    return $ all id results

reduceTileST :: MutableGrid s -> Coordinate -> ST s [Shape]
reduceTileST mgrid coord = do
    shapes <- readArray mgrid coord
    filterM (validShape mgrid coord) shapes

propagate :: MutableGrid s -> Queue -> ST s ()
propagate mgrid queue =
    case Seq.viewl queue of
        Seq.EmptyL -> return ()
        coord Seq.:< restQueue -> do
            oldShapes <- readArray mgrid coord
            newShapes <- reduceTileST mgrid coord
            if oldShapes == newShapes
                then propagate mgrid restQueue
                else do
                    writeArray mgrid coord newShapes
                    gridBounds <- getBounds mgrid
                    let directions = [North, East, South, West]
                        neighbourCoords = map (getNeighbours coord) directions
                        validNeighbours = filter (inRange gridBounds) neighbourCoords
                        newQueue = restQueue Seq.>< Seq.fromList validNeighbours
                    propagate mgrid newQueue