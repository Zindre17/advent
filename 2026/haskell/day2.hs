import Data.List
import Data.Maybe
import Data.Ord
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "Missing file as input."

solve input = do
  putStr "part1: "
  putStrLn . show . snd $ foldl' step (R, 0) (readInstructions input)
  putStr "part2: "
  putStrLn . show . snd $ foldl' step (R, 0) (specialSort (readInstructions input))
  where
    step (position, distance) nextPosition = (nextPosition, distance + (goto position nextPosition))

data Waypoint = R | O | Y | G | B | V
  deriving (Show, Eq, Enum, Bounded)

valueOf a
  | a == R = 1
  | a == V = 2
  | a == B = 3
  | a == G = 4
  | a == Y = 5
  | a == O = 6

specialSort = sortBy (comparing valueOf)

nextWaypoint a
  | a == maxBound = minBound
  | otherwise = succ a

goto :: Waypoint -> Waypoint -> Int
goto a b = next (nextWaypoint a) b 1
  where
    next a b c
      | a == b = c
      | otherwise = next (nextWaypoint a) b (c + 1)

readInstructions :: String -> [Waypoint]
readInstructions = mapMaybe toWaypoint

toWaypoint c
  | c == 'r' = Just R
  | c == 'o' = Just O
  | c == 'y' = Just Y
  | c == 'g' = Just G
  | c == 'b' = Just B
  | c == 'v' = Just V
  | otherwise = Nothing
