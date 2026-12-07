import qualified Data.HashMap.Strict as HM
import Data.List (partition, sortOn)

main :: IO ()
main = do
    content <- readFile "input.txt"
    let equations = map parseLine (lines content)
        frequencies = HM.fromListWith (+) [(name, 1 :: Int) | (coeffs, _) <- equations, name <- HM.keys coeffs]
        order = filter (/= "X") (sortOn (frequencies HM.!) (HM.keys frequencies)) ++ ["X"]
    print (extract "X" (gauss order equations))

parseLine line = case words line of {[a, "is", "at", coords] -> (HM.singleton a 1, parseCoordinate coords); 
    [a, "is", coords, "from", d] -> (HM.fromListWith (+) [(a,1),(d,-1)], parseCoordinate coords); 
    [a, "is", "between", b, "and", c] -> (HM.fromListWith (+) [(a,1),(b,-0.5),(c,-0.5)], (0,0))}
parseCoordinate str = let (x, y) = break (== ',') str in (parseInt x, parseInt (tail y))

parseInt :: String -> Rational
parseInt ('+':xs) = fromIntegral (read xs :: Integer)
parseInt xs = fromIntegral (read xs :: Integer)

eliminate name (cs1, (x1, y1)) (cs2, (x2, y2)) =
    let factor = (cs1 HM.! name) / (cs2 HM.! name)
        scaled = HM.map (* (-factor)) cs2
        combined = HM.unionWith (+) cs1 scaled
        clean = HM.filter (/= 0) combined
    in (clean, (x1-factor*x2, y1-factor*y2))

containsVariable name (coeffs, _) = HM.lookupDefault 0 name coeffs /= 0

gauss [] equations = equations
gauss (var:vars) equations =
    let (withVar, withoutVar) = partition (containsVariable var) equations
        sorted = sortOn (HM.size . fst) withVar
    in case sorted of {[] -> gauss vars equations; (pivot:targets) -> let reduced = map (\eq -> eliminate var eq pivot) targets in pivot : gauss vars (reduced ++ withoutVar)}

extract name equations = case candidates of {(coord:_) -> coord; [] -> error ("No unique solution for " ++ name)}
    where candidates = [(x/c,y/c) | (coeffs,(x,y)) <- equations, HM.size coeffs == 1, Just c <- [HM.lookup name coeffs], c /= 0]