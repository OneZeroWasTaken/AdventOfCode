module Day02 where

import Data.List
import Data.Maybe

main :: IO ()
main = do
  l <- head . lines <$> readFile "inputs/input02.txt"

  putStrLn $ "Part 1: " ++ show (travel (tail $ cycle waypoints) l)
  putStrLn $ "Part 2: " ++ show (maxDist l)

maxDist :: String -> Int
maxDist = sum . map ((+) (-1) . (* 6) . length) . group . sort

travel :: [Char] -> String -> Int
travel _ [] = 1
travel (w : ws) (c : cs)
  | w == c = 1 + travel ws cs
  | otherwise = 1 + travel ws (c : cs)

waypoints :: String
waypoints = "oygbvr"
