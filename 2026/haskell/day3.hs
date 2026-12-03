import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = do
  putStr "Part1: "
  let map = parseMap s
  let (mapWidth, mapHeight) = getMapSize map
  let bounds = RectBounds (0, 0) (mapWidth - 1, mapHeight - 1)
  putStrLn . show . checkSquares map $ possibleSquares bounds (min mapWidth mapHeight)
  putStr "Part2: "
  putStrLn . show . checkSquares map $ possibleAngledSquares bounds (min mapWidth mapHeight)

data Entity = Tree | Ground
  deriving (Show, Eq)

toEntity c = lookup c $ zip ['#', '.'] [Tree, Ground]

type WoodsMap = [[Entity]]

data RectBounds = RectBounds (Int, Int) (Int, Int)

getMapSize m = (getMapWidth m, getMapHeight m)

getMapHeight es = length es

getMapWidth es = foldl' (\acc x -> min acc (length x)) maxBound es

possibleSquares :: RectBounds -> Int -> [[(Int, Int)]]
possibleSquares (RectBounds (minx, miny) (maxx, maxy)) s = [squarePoints x y n | x <- [minx .. maxx], y <- [miny .. maxy], n <- [1 .. s], x + n <= maxx, y + n <= maxy]

squarePoints x y s = [(x, y), (x + s, y), (x, y + s), (x + s, y + s)]

squarePointsAngled x y a@(dx, dy) = [(x, y), (x + dx, y + dy), (x - dy, y + dx), (x + dx - dy, y + dy + dx)]

possibleAngledSquares :: RectBounds -> Int -> [[(Int, Int)]]
possibleAngledSquares b@(RectBounds (minx, miny) (maxx, maxy)) s =
  [squarePointsAngled x y a | n <- [1 .. s], a <- anglesOfSize n, x <- [minx .. maxx], y <- [miny .. maxy], squareFits b x y a]

anglesOfSize :: Int -> [(Int, Int)]
anglesOfSize s = [(x, s - x) | x <- [1 .. s]]

squareFits :: RectBounds -> Int -> Int -> (Int, Int) -> Bool
squareFits (RectBounds (minx, miny) (maxx, maxy)) x y (dx, dy) =
  x + dx <= maxx && x - dy >= minx && y + dy + dx <= maxy

checkSquares :: WoodsMap -> [[(Int, Int)]] -> Int
checkSquares es ps = length . filter id $ map checkSquare ps
  where
    mapXmax = getMapHeight es - 1
    mapYmax = getMapWidth es - 1
    checkSquare cs = all (== Tree) $ map (\(x, y) -> (es !! y) !! x) cs

parseMap s = foldr buildRows [] $ lines s
  where
    buildRows r m = (parseRow r) : m
    parseRow r = mapMaybe toEntity r
