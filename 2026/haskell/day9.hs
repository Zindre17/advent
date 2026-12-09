import Data.Map qualified as Map
import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = do
  putStr "Part1: "
  let board@(Grid w h cells) = parseBoard s
  let replaced = replaceWhilePossible board
  putStrLn . show $ estimatePrintTime replaced

replaceWhilePossible :: Grid -> Grid
replaceWhilePossible g = let replaced = replace g in if remainingDamagedTraces replaced < remainingDamagedTraces g then replaceWhilePossible replaced else g

replace :: Grid -> Grid
replace g@(Grid w h cells) = foldl' step g $ map (\(pos, tile) -> deduceReplacement g pos) $ Map.toList cells
  where
    step :: Grid -> ((Int, Int), Maybe TraceType) -> Grid
    step g@(Grid w h cs) (pos, i) = case i of
      Just tt -> Grid w h (Map.insert pos (Trace tt) cs)
      Nothing -> g

remainingDamagedTraces (Grid _ _ cells) = foldl' step 0 $ Map.elems cells
  where
    step acc t = case t of DamagedTrace -> acc + 1; _ -> acc

data Grid = Grid Int Int (Map.Map (Int, Int) Tile)
  deriving (Show)

cell (Grid _ _ g) (r, c) = Map.lookup (r, c) g

data Tile = Obstruction | DamagedTrace | Trace TraceType
  deriving (Show)

data TraceType = Vertical | Horizontal | BtoR | BtoL | TtoR | TtoL
  deriving (Show)

data Direction = Top | Bottom | DirRight | DirLeft
  deriving (Show, Eq)

translate (r, c) Top = (r - 1, c)
translate (r, c) Bottom = (r + 1, c)
translate (r, c) DirRight = (r, c + 1)
translate (r, c) DirLeft = (r, c - 1)

deduceReplacement :: Grid -> (Int, Int) -> ((Int, Int), Maybe TraceType)
deduceReplacement g@(Grid w h cells) (r, c) = case cell g (r, c) of
  Just DamagedTrace -> ((r, c), trydeduce)
  _ -> ((r, c), Nothing) -- Not damaged => nothing to replaace
  where
    trydeduce
      | topLeftCorner r c = Just BtoR
      | topRightCorner r c w = Just BtoL
      | bottomLeftCorner r c h = Just TtoR
      | bottomRightCorner r c w h = Just TtoL
      | hasConnectingNeighbours g (r, c) Top Bottom = Just Vertical
      | hasConnectingNeighbours g (r, c) DirLeft DirRight = Just Horizontal
      | hasConnectingNeighbours g (r, c) Bottom DirRight = Just BtoR
      | hasConnectingNeighbours g (r, c) Bottom DirLeft = Just BtoL
      | hasConnectingNeighbours g (r, c) Top DirRight = Just TtoR
      | hasConnectingNeighbours g (r, c) Top DirLeft = Just TtoL
      | otherwise = Nothing

hasConnectingNeighbours :: Grid -> (Int, Int) -> Direction -> Direction -> Bool
hasConnectingNeighbours g pos a b =
  case hasConnectingNeighbour g pos a &&& hasConnectingNeighbour g pos b of
    Definitive v -> v
    Perhaps ->
      let (c, d) = otherDirections a b
       in case hasConnectingNeighbour g pos c of
            Definitive False -> case hasConnectingNeighbour g pos d of
              Definitive False -> True
              _ -> False
            _ -> False

otherDirections Top DirLeft = (Bottom, DirRight)
otherDirections Top DirRight = (Bottom, DirLeft)
otherDirections Top Bottom = (DirLeft, DirRight)
otherDirections Bottom DirLeft = (Top, DirRight)
otherDirections Bottom DirRight = (Top, DirLeft)
otherDirections Bottom Top = (DirLeft, DirRight)
otherDirections DirRight Top = (DirLeft, Bottom)
otherDirections DirRight Bottom = (DirLeft, Top)
otherDirections DirRight DirLeft = (Top, Bottom)
otherDirections DirLeft Top = (DirRight, Bottom)
otherDirections DirLeft Bottom = (DirRight, Top)
otherDirections DirLeft DirRight = (Top, Bottom)

data Possibility = Definitive Bool | Perhaps
  deriving (Show)

Definitive a &&& Definitive b = Definitive $ a && b
_ &&& _ = Perhaps

hasConnectingNeighbour :: Grid -> (Int, Int) -> Direction -> Possibility
hasConnectingNeighbour g@(Grid w h cells) (r, c) dir
  | dir == Top && r == 0 = Definitive False
  | dir == DirLeft && c == 0 = Definitive False
  | dir == DirRight && c == w = Definitive False
  | dir == Bottom && r == h = Definitive False
  | otherwise = case cell g (translate (r, c) dir) of
      Just Obstruction -> Definitive False
      Just DamagedTrace -> Perhaps
      Just (Trace Vertical) -> Definitive $ dir == Top || dir == Bottom
      Just (Trace Horizontal) -> Definitive $ dir == DirLeft || dir == DirRight
      Just (Trace BtoR) -> Definitive $ dir == Top || dir == DirLeft
      Just (Trace BtoL) -> Definitive $ dir == Top || dir == DirRight
      Just (Trace TtoR) -> Definitive $ dir == Bottom || dir == DirLeft
      Just (Trace TtoL) -> Definitive $ dir == Bottom || dir == DirRight
      Nothing -> Definitive False

topLeftCorner r c = r == 0 && c == 0

topRightCorner r c w = c == w && r == 0

bottomLeftCorner r c h = c == 0 && r == h

bottomRightCorner r c w h = c == w && r == h

parseBoard s = toGrid . map (mapMaybe id) . map parseRow $ lines s

toGrid :: [[Tile]] -> Grid
toGrid ts = Grid width height grid
  where
    width = case ts of (x : xs) -> length x - 1; _ -> 0
    height = length ts - 1
    grid = Map.fromList [((x, y), cell x y) | x <- [0 .. height], y <- [0 .. width]]
    cell x y = (ts !! x) !! y

parseRow :: String -> [Maybe Tile]
parseRow [] = []
parseRow (c : rest) = toTile c : parseRow rest

toTile '#' = Just Obstruction
toTile '.' = Just DamagedTrace
toTile '|' = Just $ Trace Vertical
toTile '-' = Just $ Trace Horizontal
toTile 'F' = Just $ Trace BtoR
toTile '7' = Just $ Trace BtoL
toTile 'L' = Just $ Trace TtoR
toTile 'J' = Just $ Trace TtoL
toTile _ = Nothing

printTile Obstruction = '#'
printTile DamagedTrace = '.'
printTile (Trace Vertical) = '|'
printTile (Trace Horizontal) = '-'
printTile (Trace BtoR) = 'F'
printTile (Trace BtoL) = '7'
printTile (Trace TtoR) = 'L'
printTile (Trace TtoL) = 'J'

baseTraceCost Vertical = 2
baseTraceCost Horizontal = 3
baseTraceCost BtoR = 5
baseTraceCost BtoL = 7
baseTraceCost TtoR = 11
baseTraceCost TtoL = 13

traceCost pos t = positionalCost pos * baseTraceCost t

positionalCost (r, c) = 1 + (r * 1) + (c * 1000)

estimatePrintTime (Grid _ _ cells) = foldl' step 0 $ Map.toList cells
  where
    step acc (pos, tile) = case tile of
      Trace t -> acc + traceCost pos t
      _ -> acc

showGrid (Grid _ height cells) = unlines $ map (map printTile) [[rowItem | (_, rowItem) <- filter (\((cx, _), _) -> cx == x) $ Map.toList cells] | x <- [0 .. height]]
