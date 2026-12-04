module Day04 where

import Data.List

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input04.txt"

  putStrLn $ "Part 1: " ++ show (sum $ map (minTemplate . trim) l)
  putStrLn $ "Part 2: " ++ show (length $ head $ candidates (concat l))

candidates :: String -> [String]
candidates s = filter (match s) . tail . inits $ s

minTemplate :: String -> Int
minTemplate s = max 1 $ template s [head s] (nub s \\ "?")

template :: String -> String -> String -> Int
template s test opts
  | match s test = length test
  | length test >= length s = maxBound
  | otherwise = minimum $ map (\c -> template s (test ++ [c]) opts) opts

match :: String -> String -> Bool
match s t = and $ zipWith (\a b -> a == '?' || b == '?' || a == b) s (cycle t)

trim :: String -> String
trim = dropWhile (== '?') . reverse . dropWhile (== '?')
