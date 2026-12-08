{-
== 2026 -- Day 08 ==
Benchmarks: benchmarking Parse
  time                 1.918 μs   (1.913 μs .. 1.922 μs)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 1.916 μs   (1.912 μs .. 1.920 μs)
  std dev              15.16 ns   (12.14 ns .. 19.98 ns)
  
  benchmarking Part A
  time                 259.8 μs   (259.0 μs .. 260.8 μs)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 261.0 μs   (260.0 μs .. 262.2 μs)
  std dev              3.825 μs   (3.135 μs .. 4.930 μs)
  
  benchmarking Part B
  time                 161.0 ms   (160.5 ms .. 161.5 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 161.5 ms   (161.2 ms .. 161.9 ms)
  std dev              541.8 μs   (361.2 μs .. 703.7 μs)
  variance introduced by outliers: 12% (moderately inflated) [took 16.17s]
-}

-- | Advent of Code 2026, day 08.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.DeepSeq (NFData)
import Control.Monad (when)
import Criterion.Main (bench, defaultMain, nf)
import Data.List (intercalate)
import GHC.Generics (Generic)
import Optics (Getter, to, (^.))
import PartB qualified as B

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

partA, partB :: String -> String
partA = solveA . parse
partB = solveB . parse
  where
    solveB Config {seed, pwStart, pwLen} =
      let ans =
            B.reduceFrom
              seed
              ( map
                  (\x -> x - length seed - 1)
                  [ pwStart + veryImportantSecurityConstant
                    .. pwStart + veryImportantSecurityConstant + pwLen - 1
                  ]
              )
          veryImportantSecurityConstant = 100000000000000
       in (B.resolveClosed seed ans)

data Config
  = Config
  { seed :: String,
    pwStart :: Int,
    pwLen :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

pwEnd :: Getter Config Int
pwEnd = to (\cfg -> pwStart cfg + pwLen cfg - 1)

solveA :: Config -> String
solveA cfg = go (seed cfg) 1
  where
    go s i
      | length s >= cfg ^. pwEnd = [s !! k | k <- [(cfg ^. #pwStart - 1) .. (cfg ^. pwEnd - 1)]]
      | otherwise =
          let sub = reverse [s !! j | j <- [i - 1 .. 2 * i - 2]]
           in go (s ++ sub) (i + 1)

parse :: String -> Config
parse (filter (/= "\n") . lines -> input) = Config seed start len
  where
    pre i input' = case drop i (words input') of
      w : _ -> w
      [] -> error "parse: input is broken"
    seed = pre 1 $ input !! 0
    start = read @Int . pre 2 $ input !! 1
    len = read @Int . pre 2 $ input !! 2

tests :: String -> IO ()
tests input = do
  let parsed = parse input
  when (parsed /= Config "abcde" 60 8) (fail $ "parsing went wrong: " <> show parsed)
  when (parsed ^. pwEnd /= 67) (fail $ "the getter 'pwEnd' is wrong")

  let ans = partA input
  when (length ans /= 8) (fail $ "output is not 8 spaces long: " <> (show . length $ ans))
  when (ans /= "dceacbed") (fail $ "Part A failed with: " <> show ans)

  res <- B.tests (parsed ^. #seed)
  case res of
    Left errs ->
      fail $
        intercalate
          ""
          ["== Error ======\n" <> err <> "\n" | err <- reverse errs]
    Right () -> pure ()

  pure ()

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Parse" $ nf parse input,
      bench "Part A" $ nf partA input,
      bench "Part B" $ nf partB input
    ]
