import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "no input file provided."

solve s = do
  putStr "Part1: "
  putStrLn . show . findShovel . mapMaybe id . map parseLine $ lines s

data Instruction
  = Between String String
  | At (Int, Int)
  | RelativeTo String (Int, Int)
  deriving (Show, Eq)

findShovel :: [(String, Instruction)] -> Maybe (Int, Int)
findShovel xs = compute "SHOVEL"
  where
    compute :: String -> Maybe (Int, Int)
    compute key = case lookup key xs of
      Just i -> solve i
      Nothing -> Nothing
    solve :: Instruction -> Maybe (Int, Int)
    solve (At coords) = Just coords
    solve (RelativeTo a coords) = moveRelative (compute a) (Just coords)
    solve (Between a b) = midpoint (compute a) (compute b)

moveRelative (Just (x, y)) (Just (dx, dy)) = Just (x + dx, y + dy)
moveRelative _ _ = Nothing

midpoint (Just (x, y)) (Just (a, b)) = Just ((x + a) `div` 2, (y + b) `div` 2)
midpoint _ _ = Nothing

parseLine :: String -> Maybe (String, Instruction)
parseLine s = case words s of
  [source, "is", "at", coordsStr] -> case parseCoords coordsStr of
    Just coords -> Just (source, At coords)
    Nothing -> Nothing
  [source, "is", "between", a, "and", b] -> Just (source, Between a b)
  [source, "is", coordsStr, "from", other] -> case parseCoords coordsStr of
    Just coords -> Just (source, RelativeTo other coords)
    Nothing -> Nothing
  _ -> Nothing

parseCoords s = case break (== ',') s of
  (_, []) -> Nothing
  (a, del : rest) -> Just (read $ stripPlus a :: Int, read $ stripPlus rest :: Int)

stripPlus ('+' : rest) = stripPlus rest
stripPlus s = s
