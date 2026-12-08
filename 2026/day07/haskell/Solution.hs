{-
== 2026 -- Day 07 ==
Benchmarks: benchmarking Parse
  time                 1.203 ms   (1.193 ms .. 1.215 ms)
                       1.000 R²   (0.999 R² .. 1.000 R²)
  mean                 1.191 ms   (1.187 ms .. 1.196 ms)
  std dev              13.44 μs   (10.19 μs .. 19.67 μs)
  
  benchmarking Part A
  time                 1.144 ms   (1.136 ms .. 1.153 ms)
                       0.999 R²   (0.999 R² .. 1.000 R²)
  mean                 1.142 ms   (1.136 ms .. 1.148 ms)
  std dev              21.67 μs   (17.99 μs .. 26.53 μs) [took 10.24s]
-}
-- | Advent of Code 2026, day 07.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.DeepSeq (NFData)
import Control.Monad (when)
import Criterion.Main (bench, defaultMain, nf)
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Set qualified as Set
import GHC.Generics (Generic)
import Lib (Point)
import Linear (V2 (V2))
import Test.QuickCheck (Positive (Positive), quickCheck)

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

data Input
  = IsAt Point
  | IsFrom String Point
  | IsBetween String String
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData)

parse :: String -> [(String, Input)]
parse (filter (/= "\n") . lines -> inputs) = map go inputs
  where
    go (words -> parts) =
      case parts of
        [n, "is", "at", rest] -> (n, IsAt $ parsePoint rest)
        [n, "is", rest, "from", x] -> (n, IsFrom x $ parsePoint rest)
        [n, "is", "between", x, "and", y] -> (n, IsBetween x y)
        [] -> error "Line should not be empty"
        _ -> error $ "Input line is not in the correct shape: " <> show parts

parsePoint :: (Read a) => [Char] -> V2 a
parsePoint (splitOn "," -> [x, y]) = V2 (read (clean x)) (read (clean y))
  where
    clean r
      | head r == '+' = drop 1 r
      | otherwise = r
parsePoint p = error $ "Point is malformed: " <> show p

pretty :: (Show a) => V2 a -> [Char]
pretty (V2 a b) = intercalate "," [show a, show b]

-- >>> let p = V2 3 (-4) in let q = V2 1 5 in fmap (`div` 2 ) (p + q)
-- V2 2 0

-- >>> (V2 3 (-4)) + (V2 1 5)
-- V2 4 1

-- >>> fmap (`div` 2) (V2 4 1 )
-- V2 2 0

-- >>> fmap (`mod` 2) (V2 4 1 )
-- V2 0 1

-- >>> (V2 2 0) * 2 - (V2 3 (-4)) + (V2 0 1)
-- V2 1 5

-- >>> (V2 2 0) * 2 - (V2 1 5) + (V2 0 1)
-- V2 3 (-4)

{-
  d = (p + q) / 2
  d*2 = p + q

  r = (p+q) `mod` 2
  d*2 - q + r = p
  d*2 - p + r = q
-}

solve :: String -> String -> [Char]
solve key (parse -> lines) = pretty $ graph Map.! key
  where
    graph =
      foldl'
        ( \acc (n, input) ->
            case input of
              IsAt p -> Map.insert n p acc
              IsFrom v p ->
                let m1 = Map.insert n (p + graph Map.! v) acc
                 in -- m2 = Map.insert v (graph Map.! n - p) m1
                    m1
              IsBetween x y ->
                let x' = graph Map.! x
                    y' = graph Map.! y
                    d = fmap (`div` 2) (x' + y')
                    r = fmap (`mod` 2) (x' + y')
                    m1 = Map.insert n d acc
                 in -- m2 = Map.insert x ((y' - d) * 2) m1
                    -- m3 = Map.insert y ((d - x') * 2) m2
                    m1
        )
        Map.empty
        lines

partA, partB :: String -> String
partA = solve "SHOVEL"
partB = undefined

-- partB = solve "X"

-- partB (parse -> inputs) = pretty $ solveB Map.! "X"
--   where
--     list = joinTraceShow $ findDependencies inputs "X"
--     solveB =
--       foldl'
--         ( \acc case'@(name, input) ->
--             case input of
--               IsAt p -> Map.insert name p acc
--               IsFrom v p ->
--                 {- case Map.lookup name acc of
--                   Nothing -> Map.insert name (p + solveB Map.! v) acc
--                   Just q -> -} Map.insert v (acc Map.! name - p) acc
--               IsBetween x y ->
--                 let np = acc Map.! name
--                  in case (Map.lookup x acc, Map.lookup y acc) of
--                       (Nothing, Nothing) -> error "not in the map"
--                         -- let x' = solveB Map.! x
--                         --     y' = solveB Map.! y
--                         --     d = fmap (`div` 2) (x' + y')
--                         --  in Map.insert name d acc
--                       (Just p, Nothing) -> Map.insert y (np * 2 + p) acc
--                       (Nothing, Just q) -> Map.insert x (np * 2 + q) acc
--                       (Just p, Just q) ->
--                         let m1 = (Map.insert y (np * 2 + p) acc)
--                          in Map.insert x (np + 2 + q) m1
--         )
--         Map.empty
--         list

mentions :: String -> (String, Input) -> Bool
mentions needle (n, i)
  | needle == n = True
  | otherwise =
      case i of
        IsAt _ -> False
        IsFrom v _ -> v == needle
        IsBetween x y -> x == needle || y == needle

findDependencies :: [(String, Input)] -> String -> [(String, Input)]
findDependencies graph needle = go Set.empty [] [needle] -- Set.empty [needle]
  where
    go seen acc worklist =
      case worklist of
        [] -> acc -- Set.toList acc
        (h : hs) ->
          case filter (mentions h) graph of
            [] -> go seen acc hs
            found ->
              let xs = found >>= filter (not . (`Set.member` new)) . decompose
                  new = Set.insert h seen
                  acc' = filter (not . (`elem` acc)) found ++ acc -- Set.union (Set.fromList found) acc
               in go new acc' (xs ++ hs)
    decompose (n, i) =
      n : case i of
        IsAt _ -> []
        IsFrom v _ -> [v]
        IsBetween x y -> [x, y]

tests :: String -> IO ()
tests input = do
  let ans = partA input
      expected = "10185,13797"
  when (ans /= expected) (fail $ "Got " <> show ans <> " instead of " <> expected)

  quickCheck
    ( \(x :: Int) (y :: Int) ->
        let s = intercalate "" [show x, ",", show y]
         in parsePoint s == V2 x y
    )
  quickCheck
    ( \(Positive (x :: Int)) (Positive (y :: Int)) ->
        let s = intercalate "" ["+", show x, ",+", show y]
         in parsePoint s == V2 x y
    )

  pure ()

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Parse" $ nf parse input,
      bench "Part A" $ nf partA input
    ]
