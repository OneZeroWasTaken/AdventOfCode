module Day09 where

import Data.List
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Maybe
import Control.Monad
import Algorithm.Search

type Motherboard = M.Map (Int, Int) Char

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input09.txt"

  let mb = fromJust $ inferAll $ parseMainboard l
  putStrLn $ "Part 1: " ++ show (printTime mb)
  putStrLn $ "Part 0: " ++ show (unsolved mb)
  --putStrLn $ "Part 0: " ++ show (map (validOptions mb) (unsolved mb))
  let g = graph mb
  let s = fst $ M.elemAt 0 g
  putStrLn $ "Graph : " ++ show (g)
  putStrLn $ "Edges : " ++ show (length $ concat $ M.elems g)
  putStrLn $ "Part 0: " ++ show (last $ fromJust $ longestPath (M.size mb) g s)
  --let us = unsolved mb
  --putStrLn $ "Part 2: " ++ show (printTime $ fromJust $ solve mb us (validOptions mb $ head us))

longestPath :: Int -> M.Map (Int, Int) [((Int, Int), Int)] -> (Int, Int) -> Maybe [([(Int, Int)], S.Set (Int, Int), Int)]
longestPath n g s = dfs (neighbors g) isComplete ([s], S.singleton s, 1)
  where
    isComplete (path, set, k) = length path == M.size g && k == n

neighbors :: M.Map (Int, Int) [((Int, Int), Int)] -> ([(Int, Int)], S.Set (Int, Int), Int) -> [([(Int, Int)], S.Set (Int, Int), Int)]
neighbors g (path, set, k) = [(n : path, S.insert n set, k + k') | (n, k') <- (g M.! head path), n `S.notMember` set]

graph :: Motherboard -> M.Map (Int, Int) [((Int, Int), Int)]
graph mb = foldr (\c m -> M.insert c (reverse $ nubBy (\a b -> fst a == fst b) $ sortOn (negate . snd) $ dots c) m) M.empty (unsolved mb)
 where
  dots :: (Int, Int) -> [((Int, Int), Int)]
  dots c = map (toDot mb (c, 0)) $ filter (\k -> k `M.member` mb && any ((== c) . (k <+>)) (neighborDeltas $ mb M.! k)) $ map (<+> c) (neighborDeltas '.')

toDot :: Motherboard -> ((Int, Int), Int) -> (Int, Int) -> ((Int, Int), Int)
toDot mb (lst, n) c | t == '.' = (c, n + 1)
                    | otherwise = toDot mb (c, n + 1) next
  where
    t = mb M.! c
    [next] = filter (/= lst) $ map (<+> c) (neighborDeltas t)

unsolved :: Motherboard -> [(Int, Int)]
unsolved mb = sortOn (length . validOptions mb) . M.keys . M.filter (== '.') $ mb

validOptions :: Motherboard -> (Int, Int) -> [Char]
validOptions mb c = filter fits "|-F7LJ"
 where
  fits t = all (fitsNeighbor t) (neighborDeltas '.')
  fitsNeighbor t d =
    let connects = d `elem` neighborDeltas t
        (dx, dy) = d
        pointsBack = (-dx, -dy)
     in case M.lookup (c <+> d) mb of
          Nothing -> not connects
          Just '.' -> True
          Just k -> connects == (pointsBack `elem` neighborDeltas k)

createsLoop :: S.Set (Int, Int) -> (Int, Int) -> Motherboard -> Maybe Motherboard
createsLoop visited c mb | null new && S.size visited' == M.size mb = Just mb
                         | null new = Nothing
                         | any ((== '.') . (mb M.!)) new = Just mb
                         | otherwise = createsLoop visited' (head new) mb
  where
    visited' = c `S.insert` visited
    new = filter (`S.notMember` visited') $ map (c <+>) (neighborDeltas (mb M.! c))

solve :: Motherboard -> [(Int, Int)] -> String -> Maybe Motherboard
solve mb [] _ = Just mb
solve mb _ [] = Nothing
solve mb (c : cs) (t : ts) = case inferAll (M.insert c t mb) >>= createsLoop S.empty c of
  Nothing -> solve mb (c : cs) ts
  Just mb' -> let us = unsolved mb' in case solve mb' us (validOptions mb' $ head us) of
    Nothing -> solve mb (c : cs) ts
    result -> result

printTime :: Motherboard -> Int
printTime mb = sum [(1 + y + x * 1000) * base c | ((x, y), c) <- M.toList mb]
  where
    base c = fromJust $ lookup c (zip "|-F7LJ." [2, 3, 5, 7, 11, 13, 0])

inferAll :: Motherboard -> Maybe Motherboard
inferAll mb = inferMap mb >>= \mb' -> if mb' == mb then return mb else inferAll mb'

inferMap :: Motherboard -> Maybe Motherboard
inferMap mb = foldM infer mb (M.keys mb)

infer :: Motherboard -> (Int, Int) -> Maybe Motherboard
infer mb c
  -- Something points outside
  | t /= '.' && any (not . (`M.member` mb) . (c <+>)) (neighborDeltas t) = Nothing
  -- Neighbor is pointing into c in wrong direction
  | t /= '.' && null dotNs && length alignedNcds /= 2 = Nothing
  | t /= '.' = Just mb
  -- Corners
  | length nds == 2 = Just $ M.insert c (invNeighborDeltas nds) mb
  -- Two neighbors pointing towards c
  | length alignedNcds == 2 = Just $ M.insert c (invNeighborDeltas (map fst alignedNcds)) mb
  -- One neighbor pointing towards c and exactly one '.'
  | length alignedNcds == 1 && length dotNs == 1 = Just $ M.insert c (invNeighborDeltas (sort (fst (head alignedNcds) : dotNs))) mb
  -- Corners inside: only two '.', others missaligned
  | length dotNs == 2 && null alignedNcds = Just $ M.insert c (invNeighborDeltas dotNs) mb
  | length alignedNcds >= 3 = Nothing
  | otherwise = Just mb
  where
    t = mb M.! c
    nds = filter (\d -> M.member (c <+> d) mb) (neighborDeltas t)
    ncds :: [((Int, Int), Char)]
    ncds = filter ((/= '.') . snd) $ map (\d -> (d, mb M.! (c <+> d))) nds
    alignedNcds :: [((Int, Int), Char)]
    alignedNcds = filter (\(d, k) -> any ((== (0, 0)) . (d <+>)) (neighborDeltas k)) ncds
    dotNs = filter (\d -> mb M.! (c <+> d) == '.') nds

parseMainboard :: [String] -> Motherboard
parseMainboard mb = M.fromList [((c, r), ch) | (r, row) <- zip [0 ..] mb, (c, ch) <- zip [0 ..] row, ch /= '#']

neighborDeltas :: Char -> [(Int, Int)]
neighborDeltas '#' = []
neighborDeltas '.' = [(-1, 0), (0, -1), (0, 1), (1, 0)]
neighborDeltas '|' = [(0, -1), (0, 1)]
neighborDeltas '-' = [(-1, 0), (1, 0)]
neighborDeltas 'F' = [(0, 1), (1, 0)]
neighborDeltas '7' = [(-1, 0), (0, 1)]
neighborDeltas 'L' = [(0, -1), (1, 0)]
neighborDeltas 'J' = [(-1, 0), (0, -1)]

invNeighborDeltas :: [(Int, Int)] -> Char
invNeighborDeltas ds = fromJust $ lookup ds (map (\k -> (neighborDeltas k, k)) "|-F7LJ")

(<+>) :: (Int, Int) -> (Int, Int) -> (Int, Int)
(x1, y1) <+> (x2, y2) = (x1 + x2, y1 + y2)

prettyPrint :: Motherboard -> [String]
prettyPrint mb = [[M.findWithDefault '#' (c, r) mb | c <- [0 .. maxC]] | r <- [0 .. maxR]]
  where
    keys = M.keys mb
    maxC = maximum $ map fst keys
    maxR = maximum $ map snd keys
