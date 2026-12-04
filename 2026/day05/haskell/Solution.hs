{-
== 2026 -- Day 05 ==
Benchmarks: benchmarking Parse
  time                 4.002 μs   (3.981 μs .. 4.023 μs)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 4.007 μs   (3.988 μs .. 4.032 μs)
  std dev              73.50 ns   (57.46 ns .. 104.5 ns)
  variance introduced by outliers: 18% (moderately inflated)
  
  benchmarking Part A
  time                 301.0 μs   (299.6 μs .. 302.2 μs)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 300.7 μs   (299.7 μs .. 302.0 μs)
  std dev              3.921 μs   (3.016 μs .. 4.943 μs)
  
  benchmarking Part B
  time                 22.97 ms   (22.82 ms .. 23.17 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 23.11 ms   (23.02 ms .. 23.22 ms)
  std dev              220.5 μs   (146.6 μs .. 305.4 μs) [took 15.80s]
-}
-- | Advent of Code 2026, day 05.
module Solution (solution, revApply) where

import AOC.Solution qualified as AOC
import Control.DeepSeq (NFData)
import Control.Monad (forM_, join, when)
import Criterion.Main (bench, defaultMain, nf)
import Data.IntSet qualified as Iset
import Data.List (isPrefixOf, nub)
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Lib (allIndexes, applyMaskId, bitmask, fromBase, toBase)

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

data Instr
  = Mul Int
  | Bksp
  | Replace Int Int
  | Append Int
  | Div Int
  | Okt
  deriving stock (Eq, Generic)
  deriving anyclass (NFData)

-- >>> show (Repeat 3 (Mul 3))
-- "[*3] [*3] [*3]"
instance Show Instr where
  show i =
    "["
      <> ( case i of
             Mul int -> "*" <> show int
             Bksp -> "bksp"
             Replace from to -> show from <> "->" <> show to
             Append int -> show int
             Div int -> "/" <> show int
             Okt -> "okt"
         )
      <> "]"

parse :: String -> [Instr]
parse string = map parse' parts
  where
    parts = filter (/= "") $ words string
    rmvBrackets = Text.unpack . Text.replace "]" "" . Text.replace "[" "" . Text.pack
    parse' part =
      let p' = rmvBrackets part
          -- this head is always safe, and if not I dont care as long as the solution works
          -- for my input
          (hd, rest) = splitAt 1 p'
       in case hd of
            "*" -> Mul (read rest)
            "/" -> Div (read rest)
            -- bksp
            "b" -> Bksp
            -- okt
            "o" -> Okt
            -- nums
            _ | "->" `isPrefixOf` rest -> let to = drop 2 rest in Replace (read hd) (read to)
            _ -> Append (read p')

apply :: Instr -> Int -> Int
apply instr num =
  case instr of
    Mul int -> int * num
    Bksp -> num `div` 10
    Replace from to ->
      let t = Text.pack $ show num
       in read (Text.unpack (Text.replace (Text.show from) (Text.show to) t))
    Append int -> read $ show num <> show int
    Div int -> num `div` int
    Okt -> toBase 8 num

-- | Inverse of 'apply': all numbers @p@ with @apply instr p == num@.
--
-- STILL BROKEN (kept on purpose, not fixed yet), so
-- @all ((== n) . apply i) (revApply i n)@ does not hold for every branch:
--
-- * 'Mul': wrong if @num@ is not a multiple of @int@ (should be @[]@); @Mul 0@ divides by zero.
-- * 'Replace': does not check that @num@ is a possible result (it can not contain the
--   @from@ digit when @from /= to@); only handles single digit replacements.
-- * 'Append': ignores @int@ (should be @[]@ unless @num `mod` 10 == int@);
--   wrong for multi digit @int@.
-- * 'Div': the candidate range should be @[int*num .. int*num + int - 1]@, @+ 10@ only
--   fits @int <= 11@; the @num == 0@ branch misses @0@ and @int == 0@ is nonsense.
-- * 'Bksp' and 'Okt' look right.
revApply :: Instr -> Int -> [Int]
revApply instr num =
  case instr of
    Mul int -> [num `div` int]
    Bksp -> [i | m <- [0 .. 9 :: Int], let i = read $ show num <> show m]
    Replace from to ->
      let firstChar n = case show n of
            c : _ -> c
            [] -> error "show is never empty"
          sto = firstChar to
          sfrom = firstChar from
          allOccurences = allIndexes sto '_' (Text.show num)
          masks = bitmask allOccurences
          snum = show num
       in map (read @Int) $
            foldr
              ( \mask acc ->
                  applyMaskId (const sfrom) mask snum : acc
              )
              []
              masks
    Append _ -> [num `div` 10]
    Div int ->
      if int == 0 || num == 0
        then map (\i -> apply (Append i) num) [1 .. int - 1]
        else [i | i <- [(int * num) .. (int * num + 10)], num == i `div` int]
    Okt -> mapMaybe (fromBase 8) [num]

solveA :: [Instr] -> Int
solveA inputs = sum . nub $ tings
  where
    tings =
      [ num
      | a <- inputs,
        b <- inputs,
        c <- inputs,
        let num = apply c . apply b . apply a $ 0
      ]

partA, partB :: String -> Int
partA = solveA . parse
partB = floodFill . parse

-- partB input = sum [i | i <- [1 .. 9999], let num = isObtainable parts i, isJust num]
--   where
--     parts = parse input

floodFill :: [Instr] -> Int
floodFill parts = go Iset.empty [0]
  where
    go _ [] = 0
    go seen (x : xs)
      | x `Iset.member` seen = go seen xs
      | otherwise =
          let nexts = nub . filter (<= 9999) $ map (flip apply x) parts
              new = Iset.insert x seen
           in x + go new (nexts <> xs)

-- case Imap.lookup number seen of
--   Just i -> i
--   Nothing ->
--      in sum [go new n | n <- nexts, let new = Imap.insertWith (+) number n seen, n <= 9999]

tests :: String -> IO ()
tests input = do
  let parts = parse input

  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(x :: Int) -> revApply (Mul 9) (apply (Mul 9) x) == [x])
  --   unless (isSuccess result) (fail "mul failed")
  --
  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(Positive (x :: Int)) -> x `elem` revApply (Div 9) (apply (Div 9) x))
  --   unless (isSuccess result) (fail "div failed")
  --
  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(NonNegative (x :: Int)) -> x `elem` revApply Bksp (apply Bksp x))
  --   unless (isSuccess result) (fail "bksp failed")
  --
  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(NonNegative (x :: Int)) -> revApply (Append 9) (apply (Append 9) x) == [x])
  --   unless (isSuccess result) (fail "append failed")
  --
  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(NonNegative (x :: Int)) -> revApply Okt (apply Okt x) == [x])
  --   unless (isSuccess result) (fail "okt failed")
  --
  --   result <-
  --     quickCheckWithResult
  --       stdArgs
  --       (\(NonNegative (x :: Int)) (NonNegative (from :: Int)) (NonNegative (to :: Int)) -> revApply (Replace from to) (apply (Replace from to) x) == [x])
  --   unless (isSuccess result) (fail "replace failed")
  --
  --   -- reverse operation: everything revApply returns must map back to x
  --   -- (expected to fail until revApply is fixed, see its comment)
  --   forM_ [Mul 9, Bksp, Replace 1 0, Append 9, Div 9, Okt] $ \instr -> do
  --     result <-
  --       quickCheckWithResult
  --         stdArgs
  --         (\(NonNegative (x :: Int)) -> all (\p -> apply instr p == x) (revApply instr x))
  --     unless (isSuccess result) (fail $ show instr <> " reverse failed")

  forM_ [0 .. 7] (join assertBase8)
  assertBase8 8 10
  assertBase8 9 11
  assertBase8 10 12

  -- tests for part A
  let expected = 4268
  let ans = solveA parts
  when (expected /= ans) (fail $ "got " <> show ans <> " but expected " <> show expected)

  -- tests for part B
  let expectedB = 35332647
  let ansB = partB input
  when (expectedB /= ansB) (fail $ "got " <> show ansB <> " but expected " <> show expectedB)

  pure ()
  where
    assertBase8 n expected =
      when (toBase 8 n /= expected) (fail $ show n <> " `base` 8 == " <> show (toBase 8 n) <> ", should be " <> show expected)

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Parse" $ nf parse input,
      bench "Part A" $ nf partA input,
      bench "Part B" $ nf partB input
    ]
