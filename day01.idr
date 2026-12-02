import System.File
import Data.String
import Data.SortedMap as M

-- linear time solution with least comparisons

max3 : Ord a => (a -> a -> Ordering) -> List a -> List a
max3 o (x :: y :: z :: xs) = top3 x y z xs where
  sort2 a b = case o a b of
                GT => (a,b)
                _  => (b,a)
  -- top 3 of 4 sorting network
  top3 : a -> a -> a -> List a -> List a
  top3 a b c [] = [a,b,c]
  top3 a b c (d :: xs) = let (a,d) := sort2 a d
                             (b,c) := sort2 b c
                             (c,d) := sort2 c d in
                         top3 a b c xs
max3 _ xs = xs

-- true sorting network, but order of a, b, c doesn't matter
--  max3' a b c (d :: xs) = let (a,c) = sort2 o a c in
--                          let (b,d) = sort2 o b d in
--                          let (a,b) = sort2 o a b in
--                          let (c,d) = sort2 o c d in
--                          let (b,c) = sort2 o b c in
--                          max3' a b c xs

histogram : Ord a => List a -> List (a, Integer)
histogram xs = xs |> map (flip MkPair $ 1)  -- or (\x => (x, 1))
                  |> M.fromListWith (+)
                  |> M.toList

part1 : List Integer -> Integer
part1 input = input |> histogram
                    |> max3 (comparing snd)
                    |> map fst
                    |> product

part2 : List Integer -> Integer
part2 input = input |> histogram
                    |> max3 ((contra .) . comparing snd)
                    |> map fst
                    |> product

main : IO ()
main = do
  file <- readFile "day01"
  case file of
    Left err => printLn err
    Right content => do
      let input = mapMaybe parseInteger (lines content)
      printLn $ part1 input   -- 84238448
      printLn $ part2 input   -- 388672872
