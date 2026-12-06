module Day06 where

import Data.Char
import Data.List
import Data.List.Split
import qualified Data.Set as S
import qualified Data.Map as M

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input06.txt"

  let (v, e) = parseGraph l
  putStrLn $ "Part 1: " ++ show (minBfsDepth v e)
  let start = head $ corners v e
  let m = M.singleton start (0, 0)
  putStrLn $ "Part 2: " ++ show (coords v e start m)

corners :: [Int] -> S.Set (Int, Int) -> [Int]
corners v e = filter isCorner v
 where
  isCorner c = 2 == S.size (S.filter ((== c) . fst) e)

coords :: [Int] -> S.Set (Int, Int) -> Int -> M.Map Int (Int, Int) -> M.Map Int (Int, Int)
coords v e c m = undefined
 where
  (x, y) = m M.! c

minBfsDepth :: [Int] -> S.Set (Int, Int) -> Int
minBfsDepth v e = snd $ minimum $ map (\c -> (bfsDepth S.empty (S.singleton c) e, c)) v

bfsDepth :: S.Set Int -> S.Set Int -> S.Set (Int, Int) -> Int
bfsDepth seen now e | S.null next = 0
                    | otherwise = 1 + bfsDepth (seen `S.union` now) next e
 where
  next = S.map snd (S.filter ((`S.member` now) . fst) e) S.\\ seen

parseGraph :: [String] -> ([Int], S.Set (Int, Int))
parseGraph l = (map head c, S.fromList $ concatMap (\(h:es) -> map (h,) es ++ map (,h) es) c)
 where
  c = map (map read . splitOneOf "-,") l

cId1 :: (Int, Int)
cId1 = (47, 30)
cId2 :: (Int, Int)
cId2 = (29, 59)
cId3 :: (Int, Int)
cId3 = (56, 35)
