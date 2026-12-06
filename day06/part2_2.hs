import Data.List (nub)
import Data.Array (Array, accumArray, (!), indices)
import qualified Data.IntSet as IS
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S


type Graph = Array Int [Int]
type Coordinate = (Int, Int)

main :: IO()
main = do
    content <- readFile "input.txt"
    let graph = createGraph (concatMap parseLine (lines content))
        corners = getCornerLights graph
        cornerA = head corners
        distancesA = bfs graph [cornerA]
                    (IS.singleton cornerA) 0 IM.empty
        otherCorners = filter (/= cornerA) corners
        side = minimum (map (\c -> distancesA IM.! c) otherCorners)
        cornerB = head [c | c <- otherCorners, distancesA IM.! c == side]
        distancesB = bfs graph [cornerB]
                    (IS.singleton cornerB) 0 IM.empty
        position lightID = convertDistancesToCoordinate side (distancesA IM.! lightID) (distancesB IM.! lightID)
        translation = getTranslation (position 1) (47,30)
        targetPosition = translateCoordinate (position 2026) translation
        
    print targetPosition
    
parseLine :: String -> [(Int, Int)]
parseLine line = [(read lightID, neighbour) | neighbour <- parseNeighbours (drop 1 rest)] where (lightID, rest) = break (== '-') line

parseNeighbours :: String -> [Int]
parseNeighbours "" = []
parseNeighbours str = read left : parseNeighbours (drop 1 right)
    where (left, right) = break (== ',') str

createGraph :: [(Int, Int)] -> Graph
createGraph connections =
    let edges = S.toList (S.fromList (connections ++ [(b, a) | (a, b) <- connections]))
        lightIDs = map fst edges
    in accumArray (++) [] (minimum lightIDs, maximum lightIDs) [(lightID, [neighbour]) | (lightID, neighbour) <- edges]

getCornerLights :: Graph -> [Int]
getCornerLights graph = filter isCorner (indices graph)
    where isCorner lightID = let degree = length (graph ! lightID) in degree == 2

recordDistances :: [Int] -> Int -> IM.IntMap Int
recordDistances boundary distance = IM.fromList [(lightID, distance) | lightID <- boundary]

bfs :: Graph -> [Int] -> IS.IntSet -> Int -> IM.IntMap Int -> IM.IntMap Int
bfs graph frontier visited distance distances =
    let currentDistances = recordDistances frontier distance
        updatedDistances = IM.union distances currentDistances
        neighbours = IS.fromList [n | lightID <- frontier, n <- graph ! lightID]
        unvisitedNeighbours = IS.difference neighbours visited
    in if IS.null unvisitedNeighbours
        then updatedDistances
        else bfs graph (IS.toList unvisitedNeighbours) (IS.union visited unvisitedNeighbours) (distance + 1) updatedDistances

convertDistancesToCoordinate :: Int -> Int -> Int -> Coordinate
convertDistancesToCoordinate side dA dB = 
    let x = (dA - dB + side) `div` 2
        y = (dA + dB - side) `div` 2
    in (x, y)

getTranslation :: Coordinate -> Coordinate -> Coordinate
getTranslation (localX, localY) (actualX, actualY) =
    (actualX - localX, actualY - localY)

translateCoordinate :: Coordinate -> Coordinate -> Coordinate
translateCoordinate (transX, transY) (localX, localY) =
    (localX + transX, localY + transY)