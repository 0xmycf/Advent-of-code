-- | Advent of Code __YEAR__, day __DAY__.
module Solution (solution) where

import AOC.Solution qualified as AOC

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

partA, partB :: String -> Int
partA = undefined
partB = undefined

tests :: String -> IO ()
tests = undefined

benches :: String -> IO ()
benches = undefined
