{-
== 2026 -- Day 03 ==
Benchmarks: benchmarking part A
  time                 2.182 ms   (2.178 ms .. 2.188 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 2.195 ms   (2.192 ms .. 2.199 ms)
  std dev              11.32 μs   (9.100 μs .. 13.88 μs)

  benchmarking part B
  time                 31.76 ms   (31.50 ms .. 31.93 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 32.62 ms   (32.31 ms .. 33.00 ms)
  std dev              751.9 μs   (534.6 μs .. 944.7 μs) [took 10.83s]
-}

-- | Advent of Code 2026, day 03.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.Monad (guard, unless)
import Criterion.Main (bench, defaultMain, nf)
import Data.List qualified as List
import Data.Set (Set)
import Data.Set qualified as Set
import Lib (Point, pointsWhere)
import Linear.V2 (V2 (V2))
import Linear.V2 qualified as V2

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

newtype Forest a = Forest {unforest :: Set a}

isTree :: Point -> Forest Point -> Bool
isTree p = Set.member p . unforest

data GridBounds
  = Gridbounds
  { x :: Int,
    y :: Int
  }

bounds :: Forest Point -> GridBounds
bounds forest = Gridbounds x y
  where
    asList = Set.toList $ unforest forest
    x = maximum $ map (\(V2 a _) -> a) asList
    y = maximum $ map (\(V2 _ b) -> b) asList

overshoot :: GridBounds -> Point -> Bool
overshoot Gridbounds {x, y} (V2 a b) = a > x || b > y || a < 0 || b < 0

threeForest :: (Point, Point, Point) -> Forest Point -> Bool
threeForest (a, b, c) f = isTree a f && isTree b f && isTree c f

-- | How many squares are there?
square :: Forest Point -> Int
square forest =
  {-
    Basically:
    for p in input:
      is = iter(p) # where iter(p) (with p = (V2 a b)) = [ (V2 (a + 1) (b+1), (V2 (a+1) b), (V2 a (b+1))), (V2 (a + 2) (b+2), (V2 (a+2) b), (V2 a (b+2))), +3, ... +4 ... etc ]
                   # lazy iterator, but all the points it will ever return must be inside the grid
      triples_in_forest = filter([x for x in is if threeForest(x, input)])
      return len(flatten([x for x in triples_in_forest if x != []]))

      The iterator is not build smartly, it could just iterate over all the points
      that are in the grid / go via the upper right corner, instead of the diagonal => no checking for "is this point from the iterator in the input" or even "is this point from the iterator in the grid".
  -}
  length
    . foldl1 (++)
    . Set.filter (not . null)
    . Set.map (\p -> let is = iter p in filter (flip threeForest forest) is)
    $ (unforest forest)
  where
    iter p =
      let gbounds = bounds forest
       in takeWhile
            (\(a, _, _) -> not (overshoot gbounds a))
            [ (V2 (x + delta) (y + delta), V2 (x + delta) y, V2 x (y + delta))
            | delta <- [1 ..],
              let (V2 x y) = p
            ]

parse :: String -> Set Point
parse = pointsWhere (\_ c -> c == '#') . lines

partA, partB :: String -> Int
partA (parse -> input) = square (Forest input)
partB (parse -> input) = (flip div 2) $ -- squares are counted twice
-- heavy inspiration from <https://github.com/mstksg/advent-of-code/wiki/Reflections-2026#day-3>
-- I thought I had to apply some matrix rotation, this saved me a lot of time!
{- this can be read as
  sum = 0
  for (p,rest) in tails(input): # tails([1,2,3]) = [(1,[2,3]), (2,[3]), (3, [])]
    for v in rest:
      delta = perp(v-p) # (perpendicular vector)
      if (input.contains(p + delta)):
        continue
      if (input.contains(v + delta)):
        continue
  return sum / 2 # we count them twice
-}
  length @[] do
    (p : rest) <- List.tails $ Set.toList input
    v <- rest
    let delta = V2.perp (v - p)
    guard $ isTree (p + delta) (Forest input)
    guard $ isTree (v + delta) (Forest input)

tests :: String -> IO ()
tests input = do
  let partBExpected = 196
  let partAExpected = 30
  let res = partB input
  unless (res == partBExpected) do
    fail $ "Got " <> show res <> " , but expected " <> show partBExpected
  let resA = partA caseA
  unless (resA == partAExpected) do
    fail $ "Got " <> show resA <> " , but expected " <> show partAExpected
  where
    caseA = unlines $ take 5 $ repeat "#####"

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "part A" $ nf partA input,
      bench "part B" $ nf partB input
    ]
