module Day11 where

import Data.List
import Data.List.Split
import Data.Maybe

main :: IO ()
main = do
  l <- reverse . lines <$> readFile "inputs/input11.txt"

  putStrLn $ "Part 1: " ++ show (foldr parseFun 2026 l)
  putStrLn $ "Part 2: " ++ show (tally $ foldl nur [(2026, 2026)] $ map parseInst l)

tally :: [Range] -> Int
tally = foldl (\n (l, r) -> n + r - l + 1) 0

type Cond = (Int, Ordering)
data Inst = Add Int (Maybe Cond) | Sub Int (Maybe Cond)

type Range = (Int, Int)

compact :: [Range] -> [Range]
compact = reverse . foldl' merge []
 where
  merge [] r = [r]
  merge ((lo1, hi1) : rest) (lo2, hi2)
    | lo2 - 1 <= hi1 = (lo1, max hi1 hi2) : rest
    | otherwise = (lo2, hi2) : (lo1, hi1) : rest

revAdd :: Int -> Range -> Range
revAdd n (r1, r2) = (r1 - n, r2 - n)

revSub :: Int -> Range -> Range
revSub n (r1, r2) = (n - r2, n - r1)

-- Run backwards is nur
nur :: [Range] -> Inst -> [Range]
nur acc (Add n Nothing) = map (revAdd n) acc
nur acc (Sub n Nothing) = map (revSub n) acc
nur acc (Add n (Just con)) = compact $ sort $ concatMap (reverseConditional con (revAdd n)) acc
nur acc (Sub n (Just con)) = compact $ sort $ concatMap (reverseConditional con (revSub n)) acc

reverseConditional :: Cond -> (Range -> Range) -> Range -> [Range]
reverseConditional con f acc = catMaybes [applied, skipped]
 where
  (applied, _) = splitByCond con (f acc)
  (_, skipped) = splitByCond con acc

splitByCond :: Cond -> Range -> (Maybe Range, Maybe Range)
splitByCond (n, LT) range@(l, r)
 | r < n     = (Just range, Nothing)
 | l >= n    = (Nothing, Just range)
 | otherwise = (Just (l, n - 1), Just (n, r))
splitByCond (n, GT) range@(l, r)
 | l > n     = (Just range, Nothing)
 | r <= n    = (Nothing, Just range)
 | otherwise = (Just (n + 1, r), Just (l, n))

-- Part 2
parseInst :: String -> Inst
parseInst s | e == "+" = Add (read (head es)) con
         | otherwise = Sub (read e) con
  where
    (e : es) = filter (not . null) . splitOneOf "ac = if" $ s
    con
      | "<" `elem` es = Just (read (last es), LT)
      | ">" `elem` es = Just (read (last es), GT)
      | otherwise = Nothing

-- Part 1
parseFun :: String -> (Int -> Int)
parseFun s acc
  | cond acc = op acc
  | otherwise = acc
  where
    (e : es) = filter (not . null) . splitOneOf "ac = if" $ s
    op
      | e == "+" = (+ read (head es))
      | otherwise = (read e -)
    cond
      | "<" `elem` es = (< read (last es))
      | ">" `elem` es = (> read (last es))
      | otherwise = const True
