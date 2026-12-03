module Day03 where

main :: IO ()
main = do
  ts <- trees . lines <$> readFile "inputs/input03.txt"

  putStrLn $ "Part 1: " ++ show (length . filter (square ts) . pairs $ ts)
  putStrLn $ "Part 2: " ++ show (length . filter (\t -> tiltSquare ts t || square ts t) . pairs $ ts)

pairs :: [a] -> [(a, a)]
pairs a = (,) <$> a <*> a

tiltSquare :: [(Int, Int)] -> ((Int, Int), (Int, Int)) -> Bool
tiltSquare ts ((x1, y1), (x2, y2)) = (x1 < x2 && y2 < y1) && (x1 + dy, y1 + dx) `elem` ts && (x2 + dy, y2 + dx) `elem` ts
  where
    dx = abs (x2 - x1)
    dy = abs (y2 - y1)

square :: [(Int, Int)] -> ((Int, Int), (Int, Int)) -> Bool
square ts ((x1, y1), (x2, y2)) = x1 < x2 && y1 < y2 && (x2 - x1) == (y2 - y1) && (x2, y1) `elem` ts && (x1, y2) `elem` ts

trees :: [String] -> [(Int, Int)]
trees ss = [(x, y) | x <- [0 .. length (head ss) - 1], y <- [0 .. length ss - 1], ss !! y !! x == '#']
