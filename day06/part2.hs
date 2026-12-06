import Data.Array (Array, accumArray, (!), indices)
import qualified Data.IntSet as IS
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S

type Graph = Array Int [Int]

main :: IO()
main = do
    content <- readFile "input.txt"
    let graph = createGraph (concatMap parseLine (lines content))
        distancesA = bfs graph [cornerA] (IS.singleton cornerA) 0 IM.empty
        (cornerA:otherCorners) = getCornerLights graph
        side = minimum (map (\c -> distancesA IM.! c) otherCorners)
        cornerB = head [c | c <- otherCorners, distancesA IM.! c == side]
        distancesB = bfs graph [cornerB] (IS.singleton cornerB) 0 IM.empty
        position id = 
            let a = distancesA IM.! id
                b = distancesB IM.! id
            in ((a-b+side) `div` 2, (a+b-side) `div` 2)
        (x1,y1) = position 1
        (x2,y2) = position 2026
    print (x2+47-x1, y2+30-y1)
    
parseLine :: String -> [(Int, Int)]
parseLine line = [(read lightID, neighbour) | neighbour <- parseNeighbours (drop 1 rest)] where (lightID, rest) = break (== '-') line

parseNeighbours "" = []
parseNeighbours str = read left : parseNeighbours (drop 1 right) where (left, right) = break (== ',') str

createGraph cns = accumArray (++) [] (minimum ids, maximum ids) [(a,[b]) | (a, b) <- edg]
    where edg = S.toList (S.fromList (cns ++ [(b, a) | (a, b) <- cns]))
          ids = map fst edg

getCornerLights :: Graph -> [Int]
getCornerLights graph = filter (\i -> length (graph ! i) == 2) (indices graph)

bfs graph frontier visited distance distances | IS.null unvisitedNeighbours = updatedDistances | otherwise = bfs graph (IS.toList unvisitedNeighbours) (IS.union visited unvisitedNeighbours) (distance+1) updatedDistances
    where
        updatedDistances = IM.union distances (IM.fromList [(i,distance) | i <- frontier])
        neighbours = IS.fromList [n | i <- frontier, n <- graph ! i]
        unvisitedNeighbours = IS.difference neighbours visited