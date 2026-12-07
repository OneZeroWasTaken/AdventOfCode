module Day06 where

import Data.List.Split
import Data.Set qualified as S

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input06.txt"

  let (v, e) = parseGraph l
  putStrLn $ "Part 1: " ++ show (minBfsDepth v e)
  putStrLn $ "Part 2: " ++ show (findCoord [(47, 30), (29, 59), (56, 35)] 2026 v e)

findCoord :: [(Int, Int)] -> Int -> [Int] -> S.Set (Int, Int) -> (Int, Int)
findCoord knws c v e
  | c == 2026 && S.size try == 1 = S.findMin try
  | S.size try == 1 = findCoord (knws ++ S.toList try) 2026 v e
  | otherwise = findCoord knws (length knws + 1) v e
  where
    try = foldl1 S.intersection $ zipWith manhattanCoords knws (map (bfsLength c v e S.empty . S.singleton) [1 .. length knws])

bfsLength :: Int -> [Int] -> S.Set (Int, Int) -> S.Set Int -> S.Set Int -> Int
bfsLength c v e seen now
  | c `S.member` now = 0
  | otherwise = 1 + bfsLength c v e (seen `S.union` now) next
  where
    next = S.map snd (S.filter ((`S.member` now) . fst) e) S.\\ seen

minBfsDepth :: [Int] -> S.Set (Int, Int) -> Int
minBfsDepth v e = snd $ minimum $ map (\c -> (bfsDepth S.empty (S.singleton c) e, c)) v

bfsDepth :: S.Set Int -> S.Set Int -> S.Set (Int, Int) -> Int
bfsDepth seen now e
  | S.null next = 0
  | otherwise = 1 + bfsDepth (seen `S.union` now) next e
  where
    next = S.map snd (S.filter ((`S.member` now) . fst) e) S.\\ seen

parseGraph :: [String] -> ([Int], S.Set (Int, Int))
parseGraph l = (map head c, S.fromList $ concatMap (\(h : es) -> map (h,) es ++ map (,h) es) c)
  where
    c = map (map read . splitOneOf "-,") l

manhattanCoords :: (Int, Int) -> Int -> S.Set (Int, Int)
manhattanCoords (x, y) d =
  S.fromList $
    [(x', y') | x' <- [x - d .. x + d], y' <- [y - d .. y + d], abs (x' - x) + abs (y' - y) == d]
