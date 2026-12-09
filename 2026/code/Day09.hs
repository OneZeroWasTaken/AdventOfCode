module Day09 where

import Data.List
import Data.Map qualified as M
import Data.Maybe

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input09.txt"

  let mb = parseMainboard l
  putStrLn $ "Part 1: " ++ show (printTime $ inferAll mb)
  putStrLn $ "Part 2: " ++ show ()

printTime :: M.Map (Int, Int) Char -> Int
printTime mb = sum [(1 + y + x * 1000) * base c | ((x, y), c) <- M.toList mb]
  where
    base c = fromJust $ lookup c (zip "|-F7LJ." [2, 3, 5, 7, 11, 13, 0])

inferAll :: M.Map (Int, Int) Char -> M.Map (Int, Int) Char
inferAll mb = let mb' = inferMap mb in if mb' == mb then mb else inferAll mb'

inferMap :: M.Map (Int, Int) Char -> M.Map (Int, Int) Char
inferMap mb = foldl infer mb (M.keys mb)

infer :: M.Map (Int, Int) Char -> (Int, Int) -> M.Map (Int, Int) Char
infer mb c
  | t /= '.' = mb
  -- Corners
  | length nds == 2 = M.insert c (invNeighborDeltas nds) mb
  -- Two neighbors pointing towards c
  | length alignedNcds == 2 = M.insert c (invNeighborDeltas (map fst alignedNcds)) mb
  -- One neighbor pointing towards c and exactly one '.'
  | length alignedNcds == 1 && length dotNs == 1 = M.insert c (invNeighborDeltas (sort (fst (head alignedNcds) : dotNs))) mb
  -- Corners inside: only two '.', others missaligned
  | length dotNs == 2 && null alignedNcds = M.insert c (invNeighborDeltas dotNs) mb
  | otherwise = mb
  where
    t = mb M.! c
    nds = filter (\d -> M.member (c <+> d) mb) (neighborDeltas t)
    ncds :: [((Int, Int), Char)]
    ncds = filter ((/= '.') . snd) $ map (\d -> (d, mb M.! (c <+> d))) nds
    alignedNcds :: [((Int, Int), Char)]
    alignedNcds = filter (\(d, k) -> any ((== (0, 0)) . (d <+>)) (neighborDeltas k)) ncds
    dotNs = filter (\d -> mb M.! (c <+> d) == '.') nds

parseMainboard :: [String] -> M.Map (Int, Int) Char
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

prettyPrint :: M.Map (Int, Int) Char -> [String]
prettyPrint mb = [[M.findWithDefault '#' (c, r) mb | c <- [0 .. maxC]] | r <- [0 .. maxR]]
  where
    keys = M.keys mb
    maxC = maximum $ map fst keys
    maxR = maximum $ map snd keys
