{-
== 2026 -- Day 11 ==
Benchmarks: benchmarking Part A
  time                 284.1 μs   (282.3 μs .. 285.3 μs)
                       1.000 R²   (0.999 R² .. 1.000 R²)
  mean                 280.4 μs   (278.5 μs .. 282.3 μs)
  std dev              6.578 μs   (5.466 μs .. 8.043 μs)
  variance introduced by outliers: 17% (moderately inflated) [took 5.16s]
-}

-- | Advent of Code 2026, day 11.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Criterion.Main (bench, defaultMain, nf)
import Data.List (intercalate)
import GHC.Generics (Generic)
import Optics (non, (%), (^.), (^?))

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
partA = runAll . parse
partB = undefined

newtype Acc = Acc {unacc :: Int}
  deriving newtype (Show, Eq, Ord, Num, NFData)

data Operant
  = Accum
  | N Int
  deriving (Show, Eq, Ord, Generic, NFData)

type Cond = Instr Bool

data Instr a = Instr
  { op1 :: Operant,
    op2 :: Operant,
    f :: Int -> Int -> a,
    cond :: Maybe Cond
  }
  deriving (Generic, NFData)

run :: Acc -> Instr a -> Maybe a
run acc instr =
  assertNotBothAccum $ case cond of
    Nothing -> Just r
    Just True -> Just r
    Just False -> Nothing
  where
    assertNotBothAccum cont = if instr ^. #op1 == instr ^. #op2 then error "both operators are the same" else cont
    cond = do
      _if <- instr ^. #cond
      run acc _if
    r = (instr ^. #f) a b
    a =
      let x = instr ^? #op1 % #_N
          y = x ^. non (unacc acc)
       in y
    b =
      let x = instr ^? #op2 % #_N
       in x ^. non (unacc acc)

parse :: String -> [Instr Int]
parse (filter (/= "") . lines -> input) = map go input
  where
    go line = case drop 2 $ words line of
      [a, c, b] -> mkInstr a c b Nothing
      [a, c, b, "if", b1, cmp, b2] ->
        mkInstr a c b $
          Just $
            Instr
              { op1 = operand b1,
                op2 = operand b2,
                f = if cmp == "<" then (<) else (>),
                cond = Nothing
              }
      _ -> error "invalid input"

    mkInstr a c b condition =
      Instr
        { op1 = if a == "acc" then Accum else N (read a),
          op2 = if b == "acc" then Accum else N (read b),
          f =
            if a == "acc"
              then if c == "+" then (+) else (-)
              else if c == "-" then (-) else (+),
          cond = condition
        }

    operand s = if s == "acc" then Accum else N (read s)

instance Show (Instr Int) where
  show i = "Instr {" <> intercalate ",\n" ["op1 = " <> show (op1 i), "op2 = " <> show (op2 i), "f = Int x Int -> Int", "cond = " <> show (cond i)] <> "}"

instance Show (Instr Bool) where
  show i = "Instr {" <> intercalate ",\n" ["op1 = " <> show (op1 i), "op2 = " <> show (op2 i), "f = Int x Int -> Bool", "cond = " <> show (cond i)] <> "}"

-- | part A
runAll :: [Instr Int] -> Int
runAll = runAllWith 2026

runAllWith :: Int -> [Instr Int] -> Int
runAllWith a = unacc . foldl' (\acc v -> go acc v) (Acc a)
  where
    go acc v =
      case run acc v of
        Nothing -> acc
        Just new -> Acc new

tests :: String -> IO ()
tests input = do
  let p = parse input
  _ <- evaluate (force p)
  let ans1 = runAll p
  when (ans1 /= 3545) (fail $ "evaluation is wrong, got " <> show ans1)

  let keys = [412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507]

  forM_ keys $ \key -> do
    let ans2 = runAllWith key p
    when (ans2 /= 2026) (fail $ "evaluation is wrong, got " <> show ans2)

  pure ()

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Part A" $ nf partA input
    ]
