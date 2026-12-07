import Data.Maybe
import Data.Set qualified as Set
import Numeric
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = do
  putStr "Part1: "
  putStrLn . show . sum . Set.toList . Set.fromList . map applyOps . combinationsOfMax3Presses $ parseOperations s
  putStr "Part2: "
  putStrLn . show . sum . Set.toList . possibleOutputs $ parseOperations s

data Operation
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Char Char
  | ToOctal
  | BackSpace
  deriving (Show)

possibleOutputs :: [Operation] -> Set.Set Int
possibleOutputs ops = let initial = Set.fromList [0] in doIteration initial initial
  where
    doIteration :: Set.Set Int -> Set.Set Int -> Set.Set Int
    doIteration set newValues = case filter (\x -> not $ Set.member x set) [applyOperation o i | o <- ops, i <- Set.toList newValues] of
      [] -> set
      xs -> let newSet = Set.fromList xs in doIteration (Set.union set newSet) newSet

combinationsOfMax3Presses :: [Operation] -> [[Operation]]
combinationsOfMax3Presses ops =
  [x : y : z : [] | x <- ops, y <- ops, z <- ops]
    ++ [x : y : [] | x <- ops, y <- ops]
    ++ [[x] | x <- ops]

applyOps :: [Operation] -> Int
applyOps = foldl' (\acc x -> applyOperation x acc) 0

parseOperations :: String -> [Operation]
parseOperations s = mapMaybe id $ next s
  where
    next :: String -> [Maybe Operation]
    next [] = []
    next r = let result = toOperation r in fst result : next (snd result)

toOperation :: String -> (Maybe Operation, String)
toOperation ('[' : x : ']' : rest) = (Just (Append (read [x])), rest)
toOperation ('[' : '*' : x : ']' : rest) = (Just (Multiply (read [x])), rest)
toOperation ('[' : '/' : x : ']' : rest) = (Just (Divide (read [x])), rest)
toOperation ('[' : x : '-' : '>' : y : ']' : rest) = (Just (Replace x y), rest)
toOperation ('[' : 'o' : 'c' : 't' : ']' : rest) = (Just (ToOctal), rest)
toOperation ('[' : 'b' : 'k' : 's' : 'p' : ']' : rest) = (Just (BackSpace), rest)
toOperation (_ : rest) = (Nothing, rest)
toOperation [] = (Nothing, [])

applyOperation :: Operation -> Int -> Int
applyOperation (Append x) current = capped current $ (current * 10) + x
applyOperation (Multiply x) current = capped current $ current * x
applyOperation (Divide x) current = current `div` x
applyOperation (Replace x y) current = read . map (\c -> if c == x then y else c) $ show current
applyOperation ToOctal current = capped current $ read (showOct current "") :: Int
applyOperation BackSpace current = current `div` 10

capped :: Int -> Int -> Int
capped x y = if y < 10000 then y else x
