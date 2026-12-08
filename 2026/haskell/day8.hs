import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = case parseConfig s of
  Just c@(Config seed start length) -> do
    putStr "Part1: "
    putStrLn $ generatePassword c
  Nothing -> putStrLn "failed to parse input as config"

data Config = Config String Int Int
  deriving (Show)

parseConfig :: String -> Maybe Config
parseConfig s = case map words $ lines s of
  [["Seed:", seed], ["Password", "start:", startStr], ["Password", "length:", lengthStr]] ->
    Just $ Config seed (read startStr) (read lengthStr)
  _ -> Nothing

generatePassword :: Config -> String
generatePassword (Config seed start length) = take length . drop (start - 1) $ doIteration 0 seed
  where
    doIteration :: Int -> String -> String
    doIteration 0 current = current ++ doIteration 1 current
    doIteration n current = let appendage = reverse . take n $ drop (n - 1) current in appendage ++ doIteration (n + 1) (current ++ appendage)
