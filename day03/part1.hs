import Data.Array.Unboxed

type Grid = UArray (Int, Int) Char

main :: IO ()
main = do
    content <- readFile "input.txt"
    let rows = lines content
    let grid = createGrid rows
    print (countAllSquares  grid)

createGrid :: [String] -> Grid
createGrid rows =
    let width = length (head rows)
        height = length rows
        cells = [((x, y), cell) |
                    (y, row) <- zip [0..] rows,
                    (x, cell) <- zip [0..] row]
    in array ((0, 0), (width-1, height-1)) cells


getCell :: Grid -> Int -> Int -> Char
getCell grid x y = grid ! (x, y)

isTree :: Grid -> Int -> Int -> Bool
isTree grid x y = getCell grid x y == '#'

isSquare :: Grid -> Int -> Int -> Int -> Bool
isSquare grid x y size =
    let corners = [(x, y), (x + size - 1, y), (x, y + size - 1), (x + size - 1, y + size - 1)]
    in all (\(cx, cy) -> isTree grid cx cy) corners

maxSquareSize :: Grid -> Int -> Int -> Int
maxSquareSize grid x y =
    let ((_, _), (maxX, maxY)) = bounds grid
        remainingWidth = maxX - x + 1
        remainingHeight = maxY - y + 1
    in min remainingWidth remainingHeight

validSquareSizes :: Grid -> Int -> Int -> [Int]
validSquareSizes grid x y = 
    let maxSize = maxSquareSize grid x y 
        possibleSizes = [2..maxSize]
    in filter (\size -> isSquare grid x y size) possibleSizes

gridCoordinates :: Grid -> [(Int, Int)]
gridCoordinates grid = indices grid

countSquaresAtPosition :: Grid -> Int -> Int -> Int
countSquaresAtPosition grid x y = length (validSquareSizes grid x y)

countAllSquares :: Grid -> Int
countAllSquares grid = 
    let coordinates = gridCoordinates grid
        squareCounts = map (\(x, y) -> countSquaresAtPosition grid x y) coordinates
    in sum squareCounts