import Data.Maybe
import System.Environment

main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= solve
    _ -> putStrLn "No input file provided."

solve s = do
  putStr "Part 1: "
  let instructions = mapMaybe parseAssemblyLine $ lines s
  putStrLn . show $ executeProgram instructions 2026

executeProgram [] acc = acc
executeProgram (op : rest) acc = case op of
  Conditional p (Operation o) -> if p acc then executeProgram rest $ o acc else executeProgram rest acc
  Operation o -> executeProgram rest $ o acc

parseAssemblyLine :: String -> Maybe Assembly
parseAssemblyLine s = case words s of
  ["acc", "=", a, op, b, "if", "acc", comparator, p] -> case comparator of
    ">" -> Just . Conditional (> (read p)) $ case op of
      "+" -> Operation (+ (read b))
      _ -> Operation ((read a) -)
    _ -> Just . Conditional (< (read p)) $ case op of
      "+" -> Operation (+ (read b))
      _ -> Operation ((read a) -)
  ["acc", "=", a, op, b] -> case op of
    "+" -> Just $ Operation (+ (read b))
    _ -> Just $ Operation ((read a) -)

data Assembly = Operation (Int -> Int) | Conditional (Int -> Bool) Assembly
