import System
import System.File
import Data.Maybe
import Data.String
import Data.SortedMap as M

data Instruction = IsAt Integer Integer
                 | IsRelative Integer Integer String
                 | IsBetween String String

parse_line line = let w = line |> unpack |> map (\c => if c == ',' then ' ' else c) |> pack |> words in
                  case w of
                    [name, "is", "at", x,y] => (name, IsAt (fromMaybe 0 (parseInteger x))
                                                           (fromMaybe 0 (parseInteger y)))
                    [name, "is", x, y, "from", p] => (name, IsRelative (fromMaybe 0 (parseInteger x))
                                                                      (fromMaybe 0 (parseInteger y))
                                                                      p)
                    [name, "is", "between", p, "and", q] => (name, IsBetween p q)
                    _ => ("", IsAt 0 0)

eval : SortedMap String Instruction -> String -> Maybe (Integer, Integer)
eval ctx v = case M.lookup v ctx of
              Just (IsAt x y) => Just (x, y)
              Just (IsRelative dx dy v2) => do (x, y) <- eval ctx v2
                                               pure (x + dx, y + dy)
              Just (IsBetween v1 v2) => do (x1, y1) <- eval ctx v1
                                           (x2, y2) <- eval ctx v2
                                           pure ((x1 + x2) `div` 2, (y1+y2) `div` 2)
              Nothing => Nothing

part1 input = let ctx = lines input
                        |> foldl (\m,line => let (name, insn) = parse_line line in
                                             M.insert name insn m) M.empty in
              fromMaybe (0,0) $ eval ctx "SHOVEL"

-- use lp_solve, this is overkill (Gaussian Elimination is enough) but easy to generate input for
part2 : String -> IO ()
part2 input = do
  result <- lines input
            |> map parse_line
            |> concatMap serialize
            |> ("max xX + xY;" ::)
            |> unlines
            |> writeFile "day07.lp"
  case result of
    Left err => printLn err
    Right _ => do
       _ <- System.system "lp_solve day07.lp |grep [xy]X"
       pure ()
  where showD i = if i >= 0 then "+" ++ show i else show i

        serialize : (String, Instruction) -> List String
        serialize (name, (IsAt x y)) = ["x" ++ name ++ " = " ++ show x ++ ";",
                                        "y" ++ name ++ " = " ++ show y ++ ";"]
        serialize (name, (IsRelative dx dy p)) = ["x" ++ name ++ " = x" ++ p ++ " " ++ showD dx ++ ";",
                                                  "y" ++ name ++ " = y" ++ p ++ " " ++ showD dy ++ ";"]
        serialize (name, (IsBetween p q)) = ["x" ++ name ++ " = 0.5 * x" ++ p ++ " + 0.5 * x" ++ q ++ ";",
                                             "y" ++ name ++ " = 0.5 * y" ++ p ++ " + 0.5 * y" ++ q ++ ";"]
main : IO ()
main = do
  file <- readFile "day07"
  case file of
    Left err => printLn err
    Right input => do
      printLn $ part1 $ input   -- 17140,14715
      part2 $ input   -- 13744,12365
