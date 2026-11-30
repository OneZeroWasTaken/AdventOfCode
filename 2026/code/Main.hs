module Main where

import Day01 as D1
import System.Environment (getArgs)
import System.Process (callCommand)

-- Usage:
-- > cabal run AdventOfCode2026 -- <day>

main :: IO ()
main = getArgs >>= runDay

runDay :: [String] -> IO ()
runDay args = do
  case args of
    ["1"] -> D1.main
    [] -> do
      putStrLn "Enter day to run"
      s <- getLine
      runDay [s]
    (d : _) ->
      if read d `elem` [1 .. 12]
        then putStrLn "Day not implemented yet"
        else putStrLn "Invalid argument"
