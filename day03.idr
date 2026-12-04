import Prelude.Num
import System.File
import Data.List
import Data.String
import Data.SortedSet as S

enumerate : List a -> List (a, Integer)
enumerate xs = zip xs [0..natToInteger $ length xs]

getTrees input = input |> lines |> enumerate
                       |> concatMap (\(s,i) => s |> unpack |> enumerate
                                                 |> mapMaybe (\(c,j) => do guard (c == '#'); pure (i,j)))

part1 input = let trees := getTrees input
                  treeSet := S.fromList trees in
              length [ 1 | (x1,y1) <- trees, (x2,y2) <- trees,
                           x1 < x2, y1 < y2,
                           (x2 - x1) == (y2 - y1),
                           treeSet `contains'` (x1,y2),
                           treeSet `contains'` (x2,y1) ]

part2 input = let trees := getTrees input
                  treeSet := S.fromList trees in
              length [ 1 | (x1,y1) <- trees, (x2,y2) <- trees,
                            x1 <= x2, y1 < y2,
                            treeSet `contains'` (x1 + (y2 - y1), y1 - (x2 - x1)),
                            treeSet `contains'` (x2 + (y2 - y1), y2 - (x2 - x1)) ]

main : IO ()
main = do
  file <- readFile "day03"
  case file of
    Left err => printLn err
    Right input => do
      printLn $ part1 input   -- 300
      printLn $ part2 input   -- 1219
