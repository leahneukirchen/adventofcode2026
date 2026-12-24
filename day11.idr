import System
import System.File
import Data.Maybe
import Data.String

data Condition = None
               | Lt Integer
               | Gt Integer

data Instruction = Add Integer Condition
                 | Sub Integer Condition

parse_line line = case line |> words of
                    ["acc", "=", "acc", "+", x] => Add (atoi x) None
                    ["acc", "=", "acc", "+", x, "if", "acc", "<", y] => Add (atoi x) (Lt (atoi y))
                    ["acc", "=", "acc", "+", x, "if", "acc", ">", y] => Add (atoi x) (Gt (atoi y))
                    ["acc", "=", x, "-", "acc"] => Sub (atoi x) None
                    ["acc", "=", x, "-", "acc", "if", "acc", "<", y] => Sub (atoi x) (Lt (atoi y))
                    ["acc", "=", x, "-", "acc", "if", "acc", ">", y] => Sub (atoi x) (Gt (atoi y))
                    _ => Add 0 None
  where atoi = fromMaybe 0 . parseInteger


eval_cond : Condition -> Integer -> Bool
eval_cond None   acc = True
eval_cond (Lt x) acc = acc < x
eval_cond (Gt x) acc = acc > x

eval : Integer -> Instruction -> Integer
eval acc (Add x cond) = if eval_cond cond acc then acc + x else acc
eval acc (Sub x cond) = if eval_cond cond acc then x - acc else acc

part1 input = lines input
              |> map parse_line
              |> foldl eval 2026

merge : List (Integer, Integer) -> List (Integer, Integer)
merge xs = sort xs
           |> (foldl (\acc, (a,b) => case acc of
                                        (c, d) :: rest => if a <= d + 1 then (c, max b d) :: rest
                                                                        else (a, b) :: acc
                                        _ => (a, b) :: acc) [])
           |> reverse

inf : Integer
inf = 10000000000000000000

inv : Instruction -> ((Integer -> Integer), (Integer, Integer))
inv (Add x (Gt y)) = ((+ -x), (y + 1, inf))
inv (Add x (Lt y)) = ((+ -x), (-inf, y - 1))
inv (Add x None)   = ((+ -x), (-inf, inf))
inv (Sub x (Gt y)) = ((x -), (y + 1, inf))
inv (Sub x (Lt y)) = ((x -), (-inf, y - 1))
inv (Sub x None)   = ((x -), (-inf, inf))

preimage : List (Integer, Integer) -> Instruction -> List (Integer, Integer)
preimage targets insn =
  let (inv, (lo, hi)) = inv insn in
    targets
    |> concatMap (\(a,b) =>
         let x = inv a
             y = inv b in
          mapMaybe id [ if a < lo then Just (a, min b (lo - 1)) else Nothing,
                        if b > hi then Just (max a (hi + 1), b) else Nothing,
                        if max (min x y) lo <= min (max x y) hi
                           then Just (max (min x y) lo, min (max x y) hi)
                           else Nothing
                      ])
    |> merge

part2 input = lines input
              |> map parse_line
              |> reverse
              |> foldl preimage [(2026, 2026)]
              |> foldl (\acc, (a,b) => acc + (b - a + 1)) 0

main = do
  file <- readFile "day11"
  case file of
    Left err => printLn err
    Right input => do
      printLn $ part1 $ input   -- 20000939
      printLn $ part2 $ input   -- 181611556387898  26m58s
