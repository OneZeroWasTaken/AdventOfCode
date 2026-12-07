module Day07 where

import Algorithm.Search
import Data.Char
import Data.List
import Data.List.Split
import Data.Maybe

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input07.txt"

  let insts = map parseInst l
  let shovel = findInst "SHOVEL" insts
  putStrLn $ "Part 1: " ++ show (backtrace $ [shovel] : snd (fromJust (dijk shovel insts)))
  putStrLn $ "Part 2: " ++ show (dijk (findInst "X" insts) insts)

data Inst = Known String (Int, Int) | Delta String (Int, Int) String | Between String String String
  deriving (Show, Eq, Ord)

backtrace :: [[Inst]] -> [Inst]
backtrace iss = foldl makeKnown [] (reverse $ concat iss)
  where
    makeKnown kns k@(Known _ _) = k : kns
    makeKnown kns (Delta fr (dx, dy) to) =
      let (Known _ (x, y)) = findInst to kns
       in Known fr (x + dx, y + dy) : kns
    makeKnown kns (Between fr to1 to2) =
      let (Known _ (x1, y1)) = findInst to1 kns
          (Known _ (x2, y2)) = findInst to2 kns
       in Known fr ((x1 + x2) `div` 2, (y1 + y2) `div` 2) : kns

dijk :: Inst -> [Inst] -> Maybe (Int, [[Inst]])
dijk start is = dijkstra neighbors (const $ const 1) (all isKnown) [start]
  where
    neighbors :: [Inst] -> [[Inst]]
    neighbors st = [concatMap (nextInsts is) st]

nextInsts :: [Inst] -> Inst -> [Inst]
nextInsts is (Delta _ _ to) = filter ((== to) . label) is
nextInsts is (Between _ to1 to2) = filter ((== to1) . label) is ++ filter ((== to2) . label) is
nextInsts _ k@(Known _ _) = [k]

label :: Inst -> String
label (Known a _) = a
label (Delta a _ _) = a
label (Between a _ _) = a

findInst :: String -> [Inst] -> Inst
findInst p is = fromJust $ find ((== p) . label) is

isKnown :: Inst -> Bool
isKnown (Known _ _) = True
isKnown _ = False

parseInst :: String -> Inst
parseInst s = case ws of
  [a, x, y] -> Known a (read x, read y)
  [a, "b", b, c] -> Between a b c
  [a, x, y, b] -> Delta a (read x, read y) b
  where
    ws = filter (not . null) $ splitOneOf "is etwnad+,from" s
