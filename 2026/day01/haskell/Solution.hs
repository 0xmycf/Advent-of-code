-- | Advent of Code 2026, day 01.
module Solution (solution) where

import AOC.Solution (withTestInput)
import AOC.Solution qualified as AOC
import Control.Monad (join, unless)
import Data.Function ((&))
import Data.List (sortBy)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Profunctor (Cochoice (unleft))
import Debug.Trace (traceShow)
import Lib (frequencyMap)

-- | Register each part and the test action as you implement them.
-- For a pure solver: partA = Just (pure . show . solveA).
-- For tests: tests = Just puzzleTests, where puzzleTests :: IO ().
-- For sample contents: wrap the solution with AOC.withTestInput "test.txt" puzzleTests,
-- where puzzleTests :: String -> IO ().
sol :: AOC.Solution
sol = AOC.solution (solve (flip compare)) (solve compare)

solve :: (Int -> Int -> Ordering) -> String -> Int
solve comp input = do
  let ints = parse input
  let freq = frequencyMap ints
  let lst = Map.toList freq
  product . map fst . take 3 . sortBy (\(_, a) (_, b) -> comp a b) $ lst

solution :: AOC.Solution
solution = withTestInput "./test.txt" tests sol

tests :: String -> IO ()
tests input = do
  let partA = fromJust $ AOC.partA sol
  resPartA <- partA input
  let expectedA = 186276
  unless (resPartA == show expectedA) (fail (show expectedA <> " but is " <> resPartA))
  let partB = fromJust $ AOC.partB sol
  resPartB <- partB input
  let expectedB = 193050
  unless (resPartB == show expectedB) (fail (show expectedB <> " but is " <> resPartB))
  pure ()

parse :: String -> [Int]
parse input = read @Int <$> lines input
