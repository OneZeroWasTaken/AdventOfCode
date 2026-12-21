module Day09 where

import Data.List
import Data.Tuple
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Maybe
import Control.Monad
import Algorithm.Search

type Motherboard = M.Map (Int, Int) Char

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input09test.txt"

  let mb = fromJust $ inferAll $ parseMainboard l
  putStrLn $ "Part 1: " ++ show (printTime mb)
  --putStrLn $ "Part 0: " ++ show (unsolved mb)
  --putStrLn $ "Part 0: " ++ show (map (validOptions mb) (unsolved mb))
  -- Nodes: 1769
  --        762
  --        402
  let (prMb, tooHard) = setHardClusters (setEasyClusters mb)
  let prG = graph prMb
  let s = fst $ M.elemAt 0 prG
  putStrLn $ "Edges : " ++ show (length $ concat $ M.elems prG)
  putStrLn $ "Nodes : " ++ show (length $ M.keys prG)
  let cls = sortOn length $ clusters prG (M.keys prG)
  putStrLn $ "Clust : " ++ show (zip (cls) $ map (clusterEnds prG) cls)
  --putStrLn $ "Clust : " ++ show (tooHard)
  --let lp = exhaustiveLongest prG [(6,9),(7,9),(7,10),(6,10)] (21,12) (4,30)
  --putStrLn $ "Clust : " ++ show (setCluster prMb lp)
  --putStrLn $ "combined " ++ show (map (length . clusterEnds prG) $ map (++ [(22,94),(22,95),(22,93),(23,93)]) cls)
  putStrLn $ "Clust : " ++ concatMap ('\n' :) (prettyPrint prMb)
  --putStrLn $ "Part 0: " ++ show (last $ fromJust $ longestPath (M.size prMb) prG s)
  --let us = unsolved prMb
  --putStrLn $ "Part 2: " ++ show (printTime $ fromJust $ solve prMb us (validOptions prMb $ head us))

setHardClusters :: Motherboard -> (Motherboard, [([(Int, Int)], [(Int, Int)])])
setHardClusters mb = (foldl setCluster mb lps, [])
 where
  g = graph mb
  cls = clusters g (M.keys g)
  clPs = sortOn length [ cl1 ++ cl2 | cl1 <- cls, cl2 <- cls, cl1 /= cl2 ]
  (hardCls) = filter ((== 2) . length . fst) $ zip (map (clusterEnds g) clPs) clPs
  lps = map (\([s, e], cs) -> exhaustiveLongest g cs s e) hardCls

setEasyClusters :: Motherboard -> Motherboard
setEasyClusters mb = foldl setCluster mb lps
 where
  g = graph mb
  cls = sortOn length $ clusters g (M.keys g)
  easyCls = filter ((== 2) . length . fst) $ zip (map (clusterEnds g) cls) cls
  lps = map (\([s, e], cs) -> exhaustiveLongest g cs s e) easyCls

setCluster :: Motherboard -> ([(Int, Int)], Int) -> Motherboard
setCluster mb' (p, _) = fill mb' (init $ tail p)
 where
  fill mb [] = mb
  fill mb [c] = M.insert c (head $ validOptions mb c) mb
  fill mb (c : d : cs) | length vo == 1 = fill (M.insert c (head vo) mb) (d : cs)
                       | otherwise = fill (M.insert c t mb) (d : cs)
   where
    vo = validOptions mb c
    inn = common $ concatMap neighborDeltas vo
    out = (-fst c, -snd c) <+> d
    t = invNeighborDeltas (sort [inn, out])

common :: Ord a => [a] -> a
common = head . last . sortOn length . group . sort

exhaustiveLongest :: M.Map (Int, Int) [((Int, Int), Int)] -> [(Int, Int)] -> (Int, Int) -> (Int, Int) -> ([(Int, Int)], Int)
exhaustiveLongest g cs s e = exh ([s], 0)
 where
  allowed = s : e : cs
  exh (p, k) | null aNs = (p, k) 
             | length p > 1 && head p == e = (p, k)
             | otherwise = swap $ maximum $ map swap (map exh aNs)
   where
    ns = neighbors g (p, k)
    aNs = filter (\(e : _, _) -> e `elem` allowed) ns

clusterEnds :: M.Map (Int, Int) [((Int, Int), Int)] -> [(Int, Int)] -> [(Int, Int)]
clusterEnds g cl = nub (map fst $ concatMap (g M.!) cl) \\ cl

clusters :: M.Map (Int, Int) [((Int, Int), Int)] -> [(Int, Int)] -> [[(Int, Int)]]
clusters _ [] = []
clusters g (c : cs) = let cl = flood g [] c in cl : clusters g (cs \\ cl)

flood :: M.Map (Int, Int) [((Int, Int), Int)] -> [(Int, Int)] -> (Int, Int) -> [(Int, Int)]
flood g acc c = nub $ foldl (\acc c -> flood g (c : acc) c) acc $ (map fst $ filter ((== 1) . snd) (g M.! c)) \\ acc

longestPath :: Int -> M.Map (Int, Int) [((Int, Int), Int)] -> (Int, Int) -> Maybe [([(Int, Int)], Int)]
longestPath n g s = dfs (neighbors g) isComplete ([s], 1)
  where
    isComplete (path, k) = length path == M.size g && k == n

neighbors :: M.Map (Int, Int) [((Int, Int), Int)] -> ([(Int, Int)], Int) -> [([(Int, Int)], Int)]
neighbors g (path, k) = [(n : path, k + k') | (n, k') <- (g M.! head path), n `notElem` path]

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
