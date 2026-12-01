import Data.List
import Data.Map qualified as Map
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file specified"

solve txt = do
  putStr "part1: "
  putStrLn . show $ part1 txt
  putStr "part2: "
  putStrLn . show $ part2 txt

part1 = foldr (*) 1 . map fst . take 3 . mostFrequentFirst . countByValue . lines

part2 = foldr (*) 1 . map fst . take 3 . leastFrequentFirst . countByValue . lines

mostFrequentFirst = reverse . sortOn snd

leastFrequentFirst = sortOn snd

countByValue = Map.toList . Map.fromListWith (+) . map (\x -> (read x, 1))
