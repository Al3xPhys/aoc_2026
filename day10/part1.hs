import qualified Data.Array.Unboxed as UA
import qualified Data.Sequence as Seq
import Data.Array.ST
import Control.Monad.ST
import Control.Monad (forM_, foldM)

type Coordinate = (Int, Int)
type Grid = UA.UArray Coordinate Char
type DistanceGrid = UA.UArray Coordinate Int
type MutableDistanceGrid s = STUArray s Coordinate Int
type Queue = Seq.Seq Coordinate

main :: IO ()
main = do
    content <- readFile "input.txt"
    let regions = splitRegions (lines content)
        grid = map parseGrid regions
    print(length regions)
    print (map UA.bounds grid)

    -- checkign every region contains equal number robots and shelters - m,akes BFS easier
    print (map (length . getRobots) grid)
    print (map (length . getShelters) grid)

    print(map solveRegion grid)
    print(product (map solveRegion grid))

splitRegions :: [String] -> [[String]]
splitRegions [] = []
splitRegions rows = 
    let (region, remaining) = break null rows
    in region : splitRegions (dropWhile null remaining)

parseGrid :: [String] -> Grid
parseGrid rows = 
    let height = length rows
        width = length (head rows)
        bounds = ((0, 0), (height - 1, width - 1))
        elements = [((r, c), tile) | (r, row) <- zip [0..] rows, (c, tile) <- zip [0..] row]
    in UA.array bounds elements 

getRobots :: Grid -> [Coordinate]
-- robots = @
getRobots grid = [(r, c) | ((r, c), tile) <- UA.assocs grid, tile == '@']

getShelters :: Grid -> [Coordinate]
getShelters grid = [(r, c) | ((r, c), tile) <- UA.assocs grid, tile == 'S']


getNeighbors :: Grid -> Coordinate -> [Coordinate]
getNeighbors grid (r, c) = 
    let candidates = [(r-1, c), (r+1, c), (r, c-1), (r, c+1)]
    -- check candiates are both within bounds AND not a "#"
    in filter isValid candidates
  where
    ((minR, minC), (maxR, maxC)) = UA.bounds grid
    isValid coord = inRange(UA.bounds grid) coord && (grid UA.! coord /= '#')

calculatedDistances :: Grid -> DistanceGrid
calculatedDistances grid = runSTUArray $ do
    distances <- newArray (UA.bounds grid) (-1) 
    let shelters = getShelters grid
        queue = Seq.fromList shelters 
    --set shelter distnace to 0
    forM_ shelters (\shelter -> writeArray distances shelter 0)
    bfs grid distances queue
    return distances

bfs :: Grid -> MutableDistanceGrid s -> Queue -> ST s ()
bfs grid distances queue = case Seq.viewl queue of
    Seq.EmptyL -> return ()
    coord Seq.:< rest -> do
        currentDistance <- readArray distances coord
        let neighbors = getNeighbors grid coord
        newQueue <- foldM (\acc neighbor -> do
            neighborDistance <- readArray distances neighbor
            if neighborDistance == -1
                then do
                    writeArray distances neighbor (currentDistance + 1)
                    return (acc Seq.|> neighbor)
                else return acc
            ) rest neighbors
        bfs grid distances newQueue

solveRegion :: Grid -> Int
solveRegion grid =
    let robots = getRobots grid
        distances = calculatedDistances grid
    in sum [distances UA.! robot | robot <- robots]