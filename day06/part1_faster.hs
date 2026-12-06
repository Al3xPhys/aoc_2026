import Data.List (nub)
import Data.Array (Array, accumArray, (!), indices)
import qualified Data.IntSet as IS
import qualified Data.Set as S


type Graph = Array Int [Int]

main :: IO()
main = do
    content <- readFile "input.txt"
    let graph = createGraph (concatMap parseLine (lines content))
        connections =  concatMap parseLine (lines content)
        boundary = getBoundaryLights graph
    print (findCentre graph boundary (IS.fromList boundary))
    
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

getBoundaryLights :: Graph -> [Int]
getBoundaryLights graph = filter isBoundary (indices graph)
    where isBoundary lightID = let degree = length (graph ! lightID) in degree > 0 && degree < 4


findCentre :: Graph -> [Int] -> IS.IntSet -> Int
findCentre graph boundary visited =
    let neighbours = IS.fromList [n | lightID <- boundary, n <- graph ! lightID]
        unvisitedNeighbours = IS.difference neighbours visited
    in if IS.null unvisitedNeighbours
        then head boundary
        else findCentre graph (IS.toList unvisitedNeighbours) (IS.union visited unvisitedNeighbours)    