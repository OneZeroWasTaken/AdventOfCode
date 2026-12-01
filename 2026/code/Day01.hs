module Day01 where

import Data.List

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input01.txt"
  let oo = orderedOccurance (map read l)
  putStrLn $ "Part 1: " ++ show (product $ take 3 $ reverse oo)
  putStrLn $ "Part 2: " ++ show (product $ take 3 $ oo)

orderedOccurance :: [Int] -> [Int]
orderedOccurance = map head . sortOn length . group . sort
