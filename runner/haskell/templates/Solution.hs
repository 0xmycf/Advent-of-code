-- | Advent of Code __YEAR__, day __DAY__.
module Solution (solution) where

import qualified AOC.Solution as AOC

{- | Register each part and the test action as you implement them.
For a pure solver: partA = Just (pure . show . solveA).
For tests: tests = Just puzzleTests, where puzzleTests :: IO ().
For sample contents: wrap the solution with AOC.withTestInput "test.txt" puzzleTests,
where puzzleTests :: String -> IO ().
For optional benchmarks: wrap with AOC.withBenchmarks puzzleBenchmarks,
where puzzleBenchmarks :: String -> IO (); run them with make bench DAY=__DAY__.
-}
solution :: AOC.Solution
solution =
    AOC.Solution
        { AOC.partA = Nothing
        , AOC.partB = Nothing
        , AOC.tests = Nothing
        }
