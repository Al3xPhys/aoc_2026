import Data.List (nub)

main :: IO()
main = do
    content <- readFile "input.txt"
    let linesOfFile = lines content
    let parsedLines = map parseLine linesOfFile
    let connections = getConnections parsedLines
    let twoWayConnections = makeConnectionsTwoWay connections
    let centreLight = findCentre twoWayConnections
    print centreLight
    
parseLine :: String -> (Int, [Int])
parseLine line = (lightID, neighbours)
    where
        lightID = read (takeWhile (/= '-') line)
        neighbours = parseNeighbours (tail (dropWhile (/= '-') line))

parseNeighbours :: String -> [Int]
parseNeighbours "" = []
parseNeighbours str = 
    let (left, right) = break (== ',') str
        number = read left
        remaining = drop 1 right
    in number : parseNeighbours remaining

getConnections :: [(Int, [Int])] -> [(Int, Int)]
getConnections lights = [(lightID, neighbour) | (lightID, neighbours) <- lights, neighbour <- neighbours]

makeConnectionsTwoWay :: [(Int, Int)] -> [(Int, Int)]
makeConnectionsTwoWay connections = nub (connections ++ [(b, a) | (a, b) <- connections])

getVertexConnections :: [(Int, Int)] -> Int -> Int
getVertexConnections connections lightID =
    let matchingConnections = filter (\(a, _) -> a == lightID) connections
    in length matchingConnections

getInteriorLights :: [(Int, Int)] -> [Int]
getInteriorLights connections =
    let uniqueLights = nub [lightID | (lightID, _) <- connections]
        interiorLights = filter (\lightID -> getVertexConnections connections lightID == 4) uniqueLights
    in interiorLights

shrinkGrid :: [(Int, Int)] -> [(Int, Int)]
shrinkGrid connections =
    let interiorLights = getInteriorLights connections
        remainingConnections = filter (\(lightA, lightB) -> lightA `elem` interiorLights && lightB `elem` interiorLights) connections
    in remainingConnections

findCentre :: [(Int, Int)] -> Int
findCentre connections =
    let interiorLights = getInteriorLights connections
        remainingConnections = shrinkGrid connections
    in if length interiorLights == 1
       then head interiorLights
       else findCentre remainingConnections