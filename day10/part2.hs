{-# LANGUAGE BangPatterns #-}

import qualified Data.Array.Unboxed as UA
import qualified Data.Sequence as Seq
import Data.Array.ST
import Data.List (foldl')
import Data.Ord (Down(..))
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import Control.Monad.ST
import Control.Monad (forM_, foldM)

data Direction = North | South | East | West deriving (Show, Eq)

type Coordinate = (Int, Int)
type Grid = UA.UArray Coordinate Char
type DistanceGrid = UA.UArray Coordinate Int
type MutableDistanceGrid s = STUArray s Coordinate Int
type Queue = Seq.Seq Coordinate
type RobotState = [Coordinate]
type PriorityQueue = S.Set (Int, Down Int, RobotState) 
type CostMap = M.Map RobotState Int 

main :: IO ()
main = do
    content <- readFile "input.txt"
    let regions = splitRegions (lines content)
        grid = map parseGrid regions
        results = map solveRegionPart2 grid
    print (map fst results)
    print (map snd results)
    print (product (map fst results))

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

moveRobot :: Grid -> Coordinate -> Direction -> Coordinate
 -- attempts to move robot in given direction if valid otherwise returns original coordinate
moveRobot grid (r, c) direction = 
    let newCoord = case direction of
            North -> (r - 1, c)
            South -> (r + 1, c)
            East  -> (r, c + 1)
            West  -> (r, c - 1)
    in if inRange(UA.bounds grid) newCoord && (grid UA.! newCoord /= '#')
        then newCoord
        else (r, c)

broadcast :: Grid -> RobotState -> Direction -> RobotState
 -- applies the same movement instruction to all robots and returns the new state of the robots
broadcast grid robotState direction = 
    let newRobotState = map (\robot -> moveRobot grid robot direction) robotState
    in newRobotState

getNextStates :: Grid -> RobotState -> [RobotState]
 -- generates all possible next states from the current robot state
getNextStates grid robotState = 
    let directions = [North, South, East, West]
        nextStates = map (broadcast grid robotState) directions
    in filter (/= robotState) nextStates  -- filter out states that are the same as the current state

heuristic :: DistanceGrid -> RobotState -> Int
 -- calculates the maximum distance from any robot to its nearest shelter
heuristic distances robotState = maximum [distances UA.! robot | robot <- robotState]

isGoalState :: DistanceGrid -> RobotState -> Bool
 -- checks if all robots are at shelters (distance 0)
isGoalState distances robotState = all (\robot -> distances UA.! robot == 0) robotState

initialisePriorityQueue :: DistanceGrid -> RobotState -> PriorityQueue
initialisePriorityQueue distances robots =
    let initialCost = heuristic distances robots
    in S.singleton (initialCost, Down 0, robots)

initialiseCostMap :: RobotState -> CostMap
 -- initializes the cost map with the initial robot state and its cost
initialiseCostMap robots = M.singleton robots 0

aStarSearch :: Grid -> DistanceGrid -> PriorityQueue -> CostMap -> Int -> (Int, Int)
aStarSearch grid distances queue costMap !expanded = case S.minView queue of
    Nothing -> error "No solution found"
    Just ((_, Down currentSteps, currentState), restQueue) ->
        if currentSteps > M.findWithDefault maxBound currentState costMap
            then aStarSearch grid distances restQueue costMap expanded
            else if isGoalState distances currentState
                then (currentSteps, expanded)
                else
                    let nextStates = getNextStates grid currentState
                        (newQueue, newCostMap) = foldl' (\(q, cm) nextState ->
                            let nextSteps = currentSteps + 1
                                nextCost = heuristic distances nextState
                                totalCost = nextSteps + nextCost
                            in case M.lookup nextState cm of
                                Just existingCost | existingCost <= nextSteps -> (q, cm)
                                _ -> (S.insert (totalCost, Down nextSteps, nextState) q,
                                      M.insert nextState nextSteps cm)
                            ) (restQueue, costMap) nextStates
                    in aStarSearch grid distances newQueue newCostMap (expanded + 1)

solveRegionPart2 :: Grid -> (Int, Int)
solveRegionPart2 grid =
    let robots = getRobots grid
        distances = calculatedDistances grid
        queue = initialisePriorityQueue distances robots
        costMap = initialiseCostMap robots
    in aStarSearch grid distances queue costMap 0