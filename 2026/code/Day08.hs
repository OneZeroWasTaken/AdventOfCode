module Day08 where

import Data.List
import Data.List.Split

main :: IO ()
main = do
  l <- words <$> readFile "inputs/input08.txt"
  let [_, seed, _, _, pStart, _, _, pLength] = l
      passStart = read pStart
      passLength = read pLength
      pass = foldl step seed [1..passStart]
  
  let minIndices = minimizeIs (length seed) [passStart + bigNumber + n | n <- [0..passLength - 1]]

  putStrLn $ "Part 1: " ++ show (take passLength $ drop (passStart - 1) $ pass)
  putStrLn $ "Part 2: " ++ show (map ((!!) pass . ((+) (-1))) minIndices)

minimizeIs :: Int -> [Int] -> [Int]
minimizeIs seedL is1 | is1 == is2 = is1
                     | otherwise = minimizeIs seedL is2
  where
    is2 = map (equivalentIndex seedL) is1

equivalentIndex :: Int -> Int -> Int
equivalentIndex seedL i | nStep >= seedL = nStep + offset
                        | otherwise = i
  where
    nStep = stepFromLength (i - seedL)
    offset = stepLength nStep - (i - seedL)

stepLength :: Int -> Int
stepLength n = n * (n + 1) `div` 2

stepFromLength :: Int -> Int
stepFromLength n = fst . head . filter ((>= n) . snd) . zip [1..] $ map stepLength [1..]

step :: String -> Int -> String
step s n = s ++ reverse (take n $ drop (n - 1) s)

bigNumber :: Int
bigNumber = 100000000000000
