import Data.List (foldl', sortBy)

data Operation = Add Integer | SubtractFrom Integer deriving (Show, Eq)
data Condition = Always | LessThan Integer | GreaterThan Integer | Never deriving (Show, Eq)
data Instruction = Instruction Operation Condition deriving (Show, Eq)


type Interval = (Integer, Integer)

main :: IO ()
main = do
    content <- readFile "input.txt"
    let instructions = map parseInstruction (lines content)
    let intervals = reverseProgram instructions
        result = sum [upper - lower + 1 | (lower, upper) <- intervals]
    print (length intervals, result)

parseInstruction :: String -> Instruction
parseInstruction line = case words line of
    ["acc", "=", "acc", "+", n] -> Instruction (Add (read n)) Always
    ["acc", "=", n, "-", "acc"] -> Instruction (SubtractFrom (read n)) Always
    ["acc", "=", "acc", "+", n, "if", "acc", "<", m] -> Instruction (Add (read n)) (LessThan (read m))
    ["acc", "=", n, "-", "acc", "if", "acc", "<", m] -> Instruction (SubtractFrom (read n)) (LessThan (read m))
    ["acc", "=", "acc", "+", n, "if", "acc", ">", m] -> Instruction (Add (read n)) (GreaterThan (read m))
    ["acc", "=", n, "-", "acc", "if", "acc", ">", m] -> Instruction (SubtractFrom (read n)) (GreaterThan (read m))
    _ -> error ("Invalid instruction: " ++ line)    

checkCondition :: Condition -> Integer -> Bool
checkCondition Always _ = True
checkCondition (LessThan n) acc = acc < n
checkCondition (GreaterThan n) acc = acc > n
checkCondition (Never) _ = False

applyOperation :: Integer -> Operation -> Integer
applyOperation acc (Add n) = acc + n
applyOperation acc (SubtractFrom n) = n - acc

reverseOperation :: Interval -> Operation -> Interval
reverseOperation (lower, upper) (Add n) = (lower - n, upper - n)
reverseOperation (lower, upper) (SubtractFrom n) = (n - upper, n - lower)


restrictInterval :: Interval -> Condition -> [Interval]
restrictInterval interval Always = [interval]
restrictInterval (lower, upper) (LessThan n) = validInterval (lower, min upper (n - 1))
restrictInterval (lower, upper) (GreaterThan n) = validInterval (max lower (n + 1), upper)
restrictInterval _ Never = []

validInterval :: Interval -> [Interval]
validInterval (lower, upper) | lower <= upper = [(lower, upper)] | otherwise = []

invertCondition :: Condition -> Condition
invertCondition Always = Never
invertCondition Never = Always
invertCondition (LessThan n) = GreaterThan (n - 1)
invertCondition (GreaterThan n) = LessThan (n + 1)

reverseInstruction :: Interval -> Instruction -> [Interval]
reverseInstruction interval (Instruction op cond) =
    let previous = reverseOperation interval op
        executed = restrictInterval previous cond
        skipped = restrictInterval interval (invertCondition cond)
    in executed ++ skipped

mergeIntervals :: [Interval] -> [Interval]
-- sort by loweer bound, compare consecutive intervals and merge is next lower is less than or equal to current upper bound. Otherwise retain them separately
mergeIntervals intervals = foldr merge [] (sortBy compareLower intervals)
  where
    compareLower (l1, _) (l2, _) = compare l1 l2
    merge current [] = [current]
    merge current@(l1, u1) acc@((l2, u2):rest)
        | l2 <= u1 + 1 = merge (l1, max u1 u2) rest
        | otherwise = current : acc

reverseProgram :: [Instruction] -> [Interval]
reverseProgram instructions = foldl' (\acc instr -> mergeIntervals (concatMap (`reverseInstruction` instr) acc)) [(2026,2026)] (reverse instructions)

executeInstruction :: Integer -> Instruction -> Integer
executeInstruction acc (Instruction op cond) =
    if checkCondition cond acc
    then applyOperation acc op
    else acc