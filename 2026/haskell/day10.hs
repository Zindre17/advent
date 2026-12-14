import Data.Map qualified as Map
import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "no input file provided."

solve s = do
  putStr "Part1: "
  let groups = groupRegions $ lines s
  let regions = map parseRegion groups
  let robots = map findRobots regions
  let solutions = map (\(reg,robs) -> map (findPathForRobotToShelter reg) robs) $ zip regions robots :: [[Maybe Path]]

  putStrLn . show . product $ map countInstructions solutions

countInstructions :: [Maybe Path] -> Int
countInstructions paths = sum . map (length . snd) $ mapMaybe id paths

groupRegions :: [String] -> [[String]]
groupRegions = reverse . foldl' step []
  where
    step (curr : rest) "" = [[]] : reverse curr : rest
    step (curr : rest) l = (l : curr) : rest
    step [] l = [[l]]

parseRegion :: [String] -> Region
parseRegion ss =
  let rowsWithColumns :: [(Int, [(Int, Char)])] = zip [0 ..] $ map (zip [0 ..]) ss
   in Map.fromList . mapMaybe id $ concatMap (\(row, column) -> [case toTile cell of Just t -> Just ((row, col), t); _ -> Nothing | (col, cell) <- column]) rowsWithColumns

findPathForRobotToShelter :: Region -> Coords -> Maybe Path
findPathForRobotToShelter r pos = doStep [(pos,[])] where
  doStep [] = Nothing
  doStep paths = case foundShelter paths of
    Just p -> Just p
    Nothing -> doStep $ advancePaths paths
  advancePath path@(c,ps) = case canMoveTo r path of
    [] -> Nothing
    xs -> let prev = c : ps in Just [(x, prev)| x <- xs]
  advancePaths :: [Path] -> [Path]
  advancePaths paths = concatMap id . mapMaybe id $ map advancePath paths
  foundShelter paths = case filter (isStandingOnShelter r . fst) paths of
    (x : _) -> Just x
    _ -> Nothing

findRobots :: Region -> [Coords]
findRobots r = [coords | coords <- Map.keys r, r Map.! coords == Robot]

isStandingOnShelter r coords = case Map.lookup coords r of
  Just Shelter -> True
  _ -> False

canMoveTo :: Region -> Path -> [Coords]
canMoveTo r (current, p) = [coords| dir <- [minBound..], let coords = move current dir, available r coords, notElem coords p]

available r coords = case Map.lookup coords r of
  Just v -> v == Path || v == Shelter
  Nothing -> False

type Path = (Coords, [Coords])

data Direction = U | D | R | L
  deriving (Show, Eq, Enum, Bounded)

type Coords = (Int, Int)

move (r, c) U = (r - 1, c)
move (r, c) D = (r + 1, c)
move (r, c) R = (r, c + 1)
move (r, c) L = (r, c - 1)

type Region = Map.Map Coords Tile

data Tile = Robot | Path | Wall | Shelter
  deriving (Show, Eq)

toTile '@' = Just Robot
toTile '.' = Just Path
toTile '#' = Just Wall
toTile 'S' = Just Shelter
toTile _ = Nothing
