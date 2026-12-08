import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Set qualified as Set
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "no input file provided."

solve s = do
  putStr "Part1: "
  putStrLn . show . findCenter $ parseLightConnections s

data Light = Light Int [Int]
  deriving (Show)

data Connection = Connection Int [Int]

parseLightConnections :: String -> Map.Map Int Light
parseLightConnections s = buildMap . mapMaybe parseLine $ lines s
  where
    parseLine l = case break (== '-') l of
      (_, []) -> Nothing
      (idStr, _ : rest) -> Just $ Connection (read idStr) (parseTargets rest)
    parseTargets :: String -> [Int]
    parseTargets s = case break (== ',') s of
      (last, []) -> read last : []
      (current, _ : rest) -> read current : parseTargets rest

buildMap :: [Connection] -> Map.Map Int Light
buildMap cs = foldl' step Map.empty cs
  where
    step :: Map.Map Int Light -> Connection -> Map.Map Int Light
    step m (Connection a links) = foldl' innerStep m links
      where
        innerStep :: Map.Map Int Light -> Int -> Map.Map Int Light
        innerStep m b =
          let aLight = addLink b $ getOrCreateLight a m
           in let bLight = addLink a $ getOrCreateLight b m
               in Map.insert b bLight $ Map.insert a aLight m

addLink :: Int -> Light -> Light
addLink newLink (Light id links) = (Light id (newLink : links))

removeLink :: Int -> Light -> Light
removeLink toBeRemoved (Light id links) = (Light id [link | link <- links, link /= toBeRemoved])

getOrCreateLight :: Int -> Map.Map Int Light -> Light
getOrCreateLight id m = case Map.lookup id m of
  Just light -> light
  Nothing -> Light id []

findCenter :: Map.Map Int Light -> Light
findCenter m = case Map.elems m of
  [l] -> l
  _ -> findCenter $ dropPerimeter m

dropPerimeter :: Map.Map Int Light -> Map.Map Int Light
dropPerimeter m = dropFromMap m . filter isPerimeterLight $ Map.elems m

dropFromMap :: Map.Map Int Light -> [Light] -> Map.Map Int Light
dropFromMap im lights = foldl' dropLight im lights
  where
    dropLight :: Map.Map Int Light -> Light -> Map.Map Int Light
    dropLight cm (Light id _) = Map.withoutKeys (Map.map (removeLink id) cm) (Set.fromList [id])

isPerimeterLight (Light _ [_, _]) = True
isPerimeterLight (Light _ [_, _, _]) = True
isPerimeterLight _ = False
