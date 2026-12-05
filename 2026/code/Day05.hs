module Day05 where

import Data.Char
import Data.List
import Data.List.Split
import Numeric (showOct)

main :: IO ()
main = do
  l <- head . lines <$> readFile "inputs/input05.txt"

  putStrLn $ "Part 1: " ++ show (sum $ nub $ map (run 0) $ allF3 $ parse l)
  putStrLn $ "Part 2: " ++ show (sum $ nub $ run2 (parse l) 0 [])

data Op = Con Int | Mul Int | Div Int | Swap Int Int | Oct | Bksp
  deriving (Show, Eq)

run2 :: [Op] -> Int -> [Int] -> [Int]
run2 ops x seen | new == [] = seen
                | otherwise = foldl (\seen' newX -> run2 ops newX (newX : seen')) seen new
 where
  new = filter (< 10000) $ filter (`notElem` seen) $ map (\op -> runOp op x) ops

runOp :: Op -> Int -> Int
runOp (Con n) x = 10 * x + n
runOp (Mul n) x = x * n
runOp (Div n) x = x `div` n
runOp (Swap i j) x = read $ map (\d' -> if d' == intToDigit i then intToDigit j else d') $ show x
runOp Oct x = read (showOct x "")
runOp Bksp x | x `elem` [0..9] = 0
             | otherwise = read . init . show $ x

run :: Int -> [Int -> Int] -> Int
run n [] = n
run n (f:fs) = run (f n) fs

allF3 :: [Op] -> [[Int -> Int]]
allF3 ops = [[runOp f1, runOp f2, runOp f3] | f1 <- ops, f2 <- ops, f3 <- ops]

parse :: String -> [Op]
parse = map parseOp . filter (not . null) . splitOneOf "[ ]"

parseOp :: String -> Op
parseOp "bksp" = Bksp
parseOp "oct" = Oct
parseOp (n : '-' : '>' : m) = Swap (digitToInt n) (read m)
parseOp ('/' : n) = Div (read n)
parseOp ('*' : n) = Mul (read n)
parseOp n = Con (read n)
