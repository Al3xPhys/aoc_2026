import Data.List (foldl')

data Operation = Add Integer| SubtractFrom Integer deriving (Show, Eq)
data Condition = Always| LessThan Integer | GreaterThan Integer deriving (Show, Eq)
data Instruction = Instruction Operation Condition deriving (Show, Eq)

main :: IO ()
main = do
    content <- readFile "input.txt"
    let instructions = map parseInstruction (lines content)
    print (foldl' executeInstruction 2026 instructions)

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

applyOperation :: Integer -> Operation -> Integer
applyOperation acc (Add n) = acc + n
applyOperation acc (SubtractFrom n) = n - acc

executeInstruction :: Integer -> Instruction -> Integer
executeInstruction acc (Instruction op cond) =
    if checkCondition cond acc
    then applyOperation acc op
    else acc