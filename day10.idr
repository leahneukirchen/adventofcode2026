import Prelude.Num
import System.File
import Data.List
import Data.List1
import Data.Maybe
import Data.String
import Data.SortedMap as M
import Data.SortedSet as S

import Debug.Trace

-- from https://www.reddit.com/user/4HbQ

enumerate : List a -> List (a, Integer)
enumerate xs = zip xs [0..natToInteger $ length xs]


part1 maze = let maze = maze |> enumerate 
                             |> concatMap (\(s,i) => s |> unpack |> enumerate
                                                       |> mapMaybe (\(c,j) => do guard (c /= '#'); pure ((i,j),c)))
                             |> M.fromList
                 moves = M.fromList [ ((x,y), [ ((x+dx), (y+dy)) | (dx,dy) <- [ (0,1), (0,-1), (1,0), (-1,0) ],
                                                                   isJust $ lookup (x+dx, y+dy) maze ])
                                              | (x,y) <- keys maze ]
                 todo = [ (x,y) | ((x,y), c) <- kvList maze, c == 'S' ]
                 bots = [ (x,y) | ((x,y), c) <- kvList maze, c == '@' ]
                 dist = M.fromList $ map (\x => (x,0)) todo

                 recurse : SortedMap (Integer, Integer) Integer -> List (Integer, Integer) -> Integer
                 recurse dst (x::xs) = let cost := fromMaybe (-1) $ lookup x dst
                                           mvs := filter (\e => isNothing $ lookup e dst) $ fromMaybe [] $ lookup x moves
                                           dst := foldl (\a,e => M.insert e (cost + 1) a) dst mvs in
                                        recurse dst (xs ++ mvs)
                 recurse dst []      = (sum $ mapMaybe (\b => lookup b dst) bots)
             in
               recurse dist todo

part2 maze = let maze = maze |> enumerate 
                             |> concatMap (\(s,i) => s |> unpack |> enumerate
                                                       |> mapMaybe (\(c,j) => do guard (c /= '#'); pure ((i,j),c)))
                             |> M.fromList
                 moves = M.fromList [ ((x,y), [ case lookup (x+dx, y+dy) maze of
                                                  Just  _ => ((x+dx), (y+dy))
                                                  Nothing => (x,y)
                                              | (dx,dy) <- [ (0,1), (0,-1), (1,0), (-1,0) ] ])
                                              | (x,y) <- keys maze ]
                 bots = [ (x,y) | ((x,y), c) <- kvList maze, c == '@' ]

                 recurse : SortedMap (Integer, Integer) Integer -> List (Integer, Integer) -> SortedMap (Integer, Integer) Integer
                 recurse dst (x::xs) = let cost := fromMaybe (-1) $ lookup x dst
                                           mvs := filter (\e => isNothing $ lookup e dst) $ fromMaybe [] $ lookup x moves
                                           dst := foldl (\a,e => M.insert e (cost + 1) a) dst mvs in
                                        recurse dst (xs ++ mvs)
                 recurse dst []      = dst
                 
                 todo' = [ (x,y) | ((x,y), c) <- kvList maze, c == 'S' ]
                 dist' = M.fromList $ map (\x => (x,0)) todo'
                 dist = recurse dist' todo'

                 h bots = foldl max 0 $ Prelude.List.mapMaybe (lookup' dist) bots
                 
                 recurse2 : SortedSet (List (Integer, Integer))
                         -> SortedMap Integer (List (List (Integer, Integer)))
                         -> Integer
                         -> List (Integer, Integer)
                         -> Integer
                 recurse2 seen todo f bots = 
                   if h bots == 0 then
                     f
                   else 
                     case trace ("h " ++ (show (h bots) ) ++ " f " ++ (show f)) $ M.lookup f todo of
                       Nothing => recurse2 seen todo (f + 1) bots
                       Just [] => recurse2 seen todo (f + 1) bots
                       Just (bots :: xs) => let todo' = M.insert f xs todo
                                            in
                                              if seen `contains'` bots then
                                                recurse2 seen todo' f bots
                                              else
                                                let seen' = S.insert bots seen
                                                    g = f - (h bots) + 1
                                                    todo'' = foldl (\t,next => 
                                                              if seen `contains'` next then
                                                                t
                                                              else
                                                                M.update (\v =>
                                                                  case v of
                                                                    Nothing => Just [next]
                                                                    Just z =>  Just (z ++ [next])
                                                                ) (g + h next) t
                                                            ) todo' $ transpose $ mapMaybe (lookup' moves) bots in
                                              recurse2 seen' todo'' f bots

              in recurse2 S.empty (M.fromList [(h bots, [bots])]) (h bots) bots

main : IO ()
main = do
  file <- readFile "day10"
  case file of
    Left err => printLn err
    Right input => do
      let mazes = split null $ lines input
      printLn $ product $ map part1 mazes   -- 40609382400
      printLn $ product $ map part2 mazes   -- 705219840, takes 2h38m :(
