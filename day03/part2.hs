import Data.Array.Unboxed

type Grid = UArray (Int, Int) Char

main :: IO ()
main = do
    content <- readFile "input.txt"
    let rows = lines content
    let grid = createGrid rows
    let trees = treeCoordinates grid
    print (countRotatedSquares grid)

createGrid :: [String] -> Grid
createGrid rows =
    let width = length (head rows)
        height = length rows
        cells = [((x, y), cell) |
                    (y, row) <- zip [0..] rows,
                    (x, cell) <- zip [0..] row]
    in array ((0, 0), (width-1, height-1)) cells

treeCoordinates :: Grid -> [(Int, Int)]
treeCoordinates grid =
    let coordinates = indices grid
    in filter (\point -> isTree grid point) coordinates

displacement :: (Int, Int) -> (Int, Int) -> (Int, Int)
displacement (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

rotate90 :: (Int, Int) -> (Int, Int)
rotate90 (dx, dy) = (dy, -dx)

addVector :: (Int, Int) -> (Int, Int) -> (Int, Int)
addVector (x, y) (dx, dy) = (x + dx, y + dy)

remainingCorners :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
remainingCorners a b =
    let vector = displacement a b
        rotatedVector = rotate90 vector
        cornerC = addVector b rotatedVector
        cornerD = addVector a rotatedVector
    in [cornerC, cornerD]

isRotatedSquare :: Grid -> (Int , Int) -> (Int, Int) -> Bool
isRotatedSquare grid a b =
    let corners = remainingCorners a b
    in all (\corner -> isTree grid corner) corners

isTree :: Grid -> (Int, Int) -> Bool
isTree grid point =
    inRange (bounds grid) point && grid ! point == '#'

treePairs :: [(Int, Int)] -> [((Int, Int), (Int, Int))]
treePairs trees = [(a, b) | a <- trees, b <- trees, validDirection a b]

validSquarePairs :: Grid -> [(Int, Int)] -> [((Int, Int), (Int, Int))]
validSquarePairs grid trees =
    let pairs = treePairs trees
    in filter (\(a, b) -> isRotatedSquare grid a b) pairs

validDirection :: (Int, Int) -> (Int, Int) -> Bool
validDirection a b = 
    let (dx, dy) = displacement a b
    in dx > 0 && dy >= 0

countRotatedSquares :: Grid -> Int
countRotatedSquares grid =
    let trees = treeCoordinates grid
        validPairs = validSquarePairs grid trees
    in length validPairs