module Day01 where

import Data.List

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input01.txt"
  let tc = topCounts (map read l)
  putStrLn $ "Part 1: " ++ show (product $ take 3 $ reverse tc)
  putStrLn $ "Part 2: " ++ show (product $ take 3 $ tc)

topCounts :: [Int] -> [Int]
topCounts es = map snd $ sort $ zip (map (count es) es') es'
  where
    es' = nub es

count :: [Int] -> Int -> Int
count es e = length $ filter (== e) es
