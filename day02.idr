import Prelude.Num
import System.File
import Data.Fin
import Data.List
import Data.SortedMap as M

rainbow = unpack "roygbv"

doStep : Integer -> Char -> Integer
doStep pos step = case findIndex (== step) rainbow of
                    Just n => let n = finToInteger n in
                              pos + n - (pos `mod` 6) + (if (pos `mod` 6) < n then 0 else 6)
                    Nothing => pos

part1 : String -> Integer
part1 input = foldl doStep 0 (unpack input)

part2 : String -> Integer
part2 input = greedy 0 tally
  where tally = input |> unpack |> map (flip MkPair $ 1) |> M.fromListWith (+)
        greedy : Integer -> SortedMap Char Integer -> Integer
        greedy pos tally = case kvList tally of
                             [] => pos
                             kv@(_ :: _) =>
                               let (bestPos, bestK) = foldl1 max $ map (\(k,v) => ((doStep pos k), k)) $ kv in
                                 greedy bestPos (M.update (\k => do n <- k
                                                                    guard (n > 1)
                                                                    pure (n - 1))
                                                 bestK tally)

shiftedRainbow c = fromMaybe FZ $ findIndex (== c) $ unpack "rvbgyo"
part2smart input = input |> unpack |> sortBy (comparing shiftedRainbow) |> pack |> part1

main : IO ()
main = do
  file <- readFile "day02"
  case file of
    Left err => printLn err
    Right input => do
      printLn $ part1 input  -- 3384
      printLn $ part2 input  -- 5587
      printLn $ part2smart input  -- 5587
