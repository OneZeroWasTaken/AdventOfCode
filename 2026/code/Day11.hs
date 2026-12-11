module Day11 where

import Data.List
import Data.List.Split
import Data.Maybe

main :: IO ()
main = do
  l <- lines <$> readFile "inputs/input11.txt"

  putStrLn $ "Part 1: " ++ show (foldr parseInst 2026 (reverse l))
  putStrLn $ "Part 2: " ++ show ()

parseInst :: String -> (Int -> Int)
parseInst s acc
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
