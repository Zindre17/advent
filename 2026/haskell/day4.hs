import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = do
  putStr "Part1: "
  putStrLn . show . sum . map findShortestRepSeq . map parseBarCode $ lines s
  putStr "Part2: "
  putStrLn . show . findShortestRepSeq $ parseBarCode s

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Enum, Bounded, Eq)

data LooseColor = LooseColor Color | Any
  deriving (Show, Eq)

compatible :: LooseColor -> LooseColor -> (Bool, LooseColor)
compatible Any b = (True, b)
compatible a Any = (True, a)
compatible a b = (a == b, b)

patternMatch :: [LooseColor] -> [LooseColor] -> Bool
patternMatch [] _ = True
patternMatch bar pattern = let comp = apply in allAppliedSuccesfully comp && patternMatchRest comp
  where
    apply = zipWith compatible bar pattern
    allAppliedSuccesfully comps = and (map fst comps)
    rest comps = drop (length comps) bar
    updatedPattern comps = map snd comps
    patternMatchRest comps = patternMatch (rest comps) (updatedPattern comps)

toLoose :: Color -> LooseColor
toLoose = LooseColor

toLooseColor :: Char -> Maybe LooseColor
toLooseColor c = lookup c $ zip "roygbv?" ((map toLoose [Red ..]) ++ [Any])

parseBarCode :: String -> [LooseColor]
parseBarCode ln = mapMaybe toLooseColor ln

findShortestRepSeq :: [LooseColor] -> Int
findShortestRepSeq bar = go 1
  where
    go n = if patternMatch bar (pattern n) then n else go (n + 1)
    pattern n = take n bar
