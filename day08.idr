import Data.String

seed = "nbwqgjfk"
passwordStart : Int
passwordStart = 1309
passwordLength : Int
passwordLength = 16

seedLen : Int
seedLen = strLength seed

part1 : String -> Int -> String
part1 pass i = if strLength pass > passwordStart + passwordLength then
                 strSubstr (passwordStart - 1) passwordLength pass
               else
                 part1 (pass ++ (reverse $ strSubstr (i - 1) i pass)) (i + 1)

backtrace : Int -> Char
backtrace i = case getAt (cast i) (unpack seed) of
                Just c => c
                Nothing =>
                  let offset := 2 * (i - seedLen)
                      step := findStep (cast $ sqrt $ cast offset) (cast offset) in
                  backtrace $ (2 * step - 2) - (i - (seedLen + step * (step - 1) `div` 2))
  where findStep : Int -> Int -> Int
        findStep step offset = if step * (step + 1) > offset then
                                 step
                               else findStep (step + 1) offset

part2 = let passwordStart := 100000000000000 + passwordStart - 1 in
          pack $ map backtrace [passwordStart .. passwordStart + passwordLength - 1]

main : IO ()
main = do
  putStrLn $ part1 seed 1  -- jgbgqwfjgqnkfwbg
  putStrLn $ part2         -- kfjqgbwnkffwqgbw
