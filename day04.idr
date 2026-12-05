import Prelude.Num
import System.File
import Data.Nat
import Data.Maybe
import Data.String

chunksOf : Nat -> List a -> List (List a)
chunksOf Z _ = []
chunksOf _ [] = []
chunksOf n xs = let (chunk, rest) = splitAt n xs in
                chunk :: (chunksOf n rest)

isRepetitionOf n xs = chunksOf n xs |> transpose |> all matching
  where matching xs = filter (/= '?') xs |> nub |> length |> (<= 1)

cost pattern = let l = length pattern in
               [1..l]
               |> find (\n => isRepetitionOf n pattern)
               |> fromMaybe l

part1 : List String -> Nat
part1 xs = sum (map (cost . unpack) xs)

part2 : String -> Nat
part2 xs = cost (filter (/= '\n') (unpack xs))

main : IO ()
main = do
  file <- readFile "day04"
  case file of
    Left err => printLn err
    Right input => do
      printLn $ part1 $ lines input   -- 8046
      printLn $ part2 input           -- 1855
