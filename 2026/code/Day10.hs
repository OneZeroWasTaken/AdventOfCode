module Day10 where

import Algorithm.Search
import Data.List
import Data.Map qualified as M
import Data.Maybe
import Data.Set qualified as S

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input10.txt"

  putStrLn $ "Part 1: " ++ show (product $ map (byRegion (paths l) (shelters l)) (robotsByGroup l))
  putStrLn $ "Part 2: " ++ show (product $ zipWith (broadcastAStar (S.fromList $ paths l)) (sheltersByGroup l) (robotsByGroup l))

byRegion :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)] -> Int
byRegion ps gs rs = sum [dijk ps gs r | r <- rs]

dijk :: [(Int, Int)] -> [(Int, Int)] -> (Int, Int) -> Int
dijk ps gs = fst . fromJust . dijkstra (filter (`elem` ps) . neighbors) (const $ const 1) (`elem` gs)

broadcastAStar :: S.Set (Int, Int) -> [(Int, Int)] -> [(Int, Int)] -> Int
broadcastAStar ps gs = fst . fromJust . aStar broadcastNeighbors (const $ const 1) maxRemainingDist (gs ==)
  where
    distMaps = map (bfs' ps) gs
    maxRemainingDist s = maximum (zipWith (flip (M.findWithDefault 0)) distMaps s)
    broadcastNeighbors :: [(Int, Int)] -> [[(Int, Int)]]
    broadcastNeighbors s = [map (tryMove d) s | d <- [(0, 1), (1, 0), (0, -1), (-1, 0)]]
      where
        tryMove :: (Int, Int) -> (Int, Int) -> (Int, Int)
        tryMove (dx, dy) (x, y)
          | (x + dx, y + dy) `S.member` ps = (x + dx, y + dy)
          | otherwise = (x, y)

bfs' :: S.Set (Int, Int) -> (Int, Int) -> M.Map (Int, Int) Int
bfs' ps g = go (M.singleton g 0) [g] 0
  where
    go seen [] _ = seen
    go seen frontier d =
      let next = S.toList $ S.fromList [n | c <- frontier, n <- neighbors c, n `S.member` ps, n `M.notMember` seen]
       in go (foldl' (\m n -> M.insert n (d + 1) m) seen next) next (d + 1)

neighbors :: (Int, Int) -> [(Int, Int)]
neighbors (x, y) = [(x + dx, y + dy) | (dx, dy) <- [(0, 1), (1, 0), (0, -1), (-1, 0)]]

shelters :: [String] -> [(Int, Int)]
shelters = findCoords 'S'

sheltersByGroup :: [String] -> [[(Int, Int)]]
sheltersByGroup = groupBy (\a b -> snd a == snd b) . shelters

robotsByGroup :: [String] -> [[(Int, Int)]]
robotsByGroup = groupBy (\a b -> snd a == snd b) . findCoords '@'

paths :: [String] -> [(Int, Int)]
paths ss = findCoords '.' ss ++ findCoords '@' ss ++ shelters ss

findCoords :: Char -> [String] -> [(Int, Int)]
findCoords c ss = [(x, y) | y <- [0 .. length ss - 1], x <- [0 .. length (ss !! y) - 1], ss !! y !! x == c]
