import Prelude.Num
import System.File
import Data.Nat
import Data.Maybe
import Data.String
import Data.Primitives.Views
import Data.SortedSet as S
%hide Data.SortedSet.toList

---
octDigit : Integer -> Char
octDigit 0 = '0'
octDigit 1 = '1'
octDigit 2 = '2'
octDigit 3 = '3'
octDigit 4 = '4'
octDigit 5 = '5'
octDigit 6 = '6'
octDigit 7 = '7'
octDigit _ = 'X'

asOct : Integer -> String
asOct n = pack $ asOct' n []
  where
    asOct' : Integer -> List Char -> List Char
    asOct' 0 oct = oct
    asOct' n oct with (n `divides` 8)
      asOct' (8 * div + rem) oct | DivBy div rem _ =
        assert_total $ asOct' div (octDigit rem :: oct)
---

convertDigit : Char -> Char -> Integer -> Integer
convertDigit from to n = show n |> unpack
                         |> map (\c => if c == from then to else c)
                         |> pack |> parseInteger |> fromMaybe 0

toOct : Integer -> Integer
toOct n = asOct n |> parseInteger |> fromMaybe 0

appendDigit d n = n * 10 + d

-- [0->4] [/2] [oct] [8] [*7] [1->9] [*6] [bksp] [9]

operations : List (Integer -> Integer)
operations = [ convertDigit '0' '4'
             , (`div` 2)
             , toOct
             , appendDigit 8
             , (* 7)
             , convertDigit '1' '9'
             , (* 6)
             , (`div` 10)
             , appendDigit 9
             ]

part1 = sum $ toList $ S.fromList $ [ f (g (h 0)) | f <- operations, g <- operations, h <- operations ]

part2 = sum $ recurse (S.singleton 0)
  where recurse found = let newlyFound = S.fromList [ f x | f <- operations, x <- toList found, f x < 10000 ] in
                        if found == newlyFound then
                          found
                        else
                          recurse newlyFound
  

main : IO ()
main = do
  printLn $ part1  -- 24395
  printLn $ part2  -- 41656435
