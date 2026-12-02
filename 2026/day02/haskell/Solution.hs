-- | Advent of Code 2026, day 02.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.Monad (forM_, join, when)
import Control.Monad.State (MonadState (get, put), State, execState, gets)
import Criterion.Main (bench, defaultMain, nf)
import Data.Aeson (fromEncoding)
import Data.List (stripPrefix)
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust, isJust)
import Debug.Trace (traceM, traceShow)
import GHC.Generics (Generic)
import Lib (frequencyMap)
import Optics
import Optics.State.Operators

solution :: AOC.Solution
solution =
  AOC.withBenchmarks
    benches
    ( AOC.withTestInput
        "./input.test.txt"
        tests
        (AOC.solution partA partB)
    )

lenInst :: Int = 6

--          0   1   2   3   4   5
data Inst = R | O | Y | G | B | V
  deriving (Eq, Ord, Enum, Generic)

data MoveResult
  = MoveResult
  { _steps :: Int,
    _from :: Inst,
    _result :: Inst
  }
  deriving (Eq, Show, Generic)

data MoveRequest
  = MoveRequest
  { _at :: Inst,
    _target :: Inst
  }
  deriving (Show, Eq, Generic)

moveResult :: Int -> Inst -> Inst -> MoveResult
moveResult steps old new = MoveResult {_steps = steps, _from = old, _result = new}

move :: MoveRequest -> MoveResult
move MoveRequest {_at, _target} = moveResult steps _at _target
  where
    at = fromEnum _at
    target = fromEnum _target
    steps = case (target - at) `mod` lenInst of
      0 -> lenInst
      r -> r

parse :: String -> [Inst]
parse = map fromCharUnsafe . filter (/= '\n')

data S = S {_totalSteps :: Int, _pos :: Inst, _pool :: Map Inst Int}
  deriving (Show, Eq, Generic)

type Pool = Map Inst Int

initial :: Inst -> Pool -> S
initial inst mp = S 0 inst mp

moveS :: Inst -> State S ()
moveS i = do
  s <- get
  let moveResult = move MoveRequest {_at = s ^. #_pos, _target = i}
  #_totalSteps %= (+ moveResult ^. #_steps)
  #_pos .= moveResult ^. #_result
  s' <- get
  pure ()

moveAll :: [Inst] -> Int
moveAll insts =
  let x = mapM moveS insts
      ran = execState x (initial R Map.empty)
   in ran ^. #_totalSteps

partA, partB :: String -> Int
partA = moveAll . parse
partB = partB' . freq
  where
    freq input = frequencyMap $ parse input

getHighest :: Inst -> State S (Maybe Inst)
getHighest inst = do
  mp <- gets (^. #_pool)
  let next = tryAll shouldTry mp
  let removed = case next of
        Just n -> mp & ix n %~ (subtract 1)
        Nothing -> mp
  #_pool .= removed
  pure next
  where
    list =
      concat $
        repeat $
          reverse [0 .. lenInst]
    shouldTry =
      take lenInst $
        drop (lenInst - fromEnum inst) $
          map (toEnum @Inst . (`mod` lenInst)) list
    tryAll (x : xs) mp =
      case Map.lookup x mp of
        Nothing -> tryAll (xs) mp
        Just x | x <= 0 -> tryAll xs mp
        Just _ -> Just x
    tryAll [] mp = Nothing

run :: State S ()
run = do
  v <- gets (^. #_pos)
  next <- getHighest v
  case next of
    Nothing -> pure ()
    Just n -> do
      _ <- moveS n
      run

partB' :: Pool -> Int
partB' pool =
  let initialState = initial R pool
      final = execState run initialState
   in final ^. #_totalSteps

data Part = A | Bb deriving (Show, Eq, Ord)

data TestCase = TestCase
  { _part :: Part,
    _program :: [Inst],
    _expected :: Int
  }
  deriving (Show, Eq, Generic)

tests :: String -> IO ()
tests contents =
  let cases = parseTests contents
   in forM_ cases $ \c -> do
        let run = moveAll (c ^. #_program)
        when (run /= c ^. #_expected) (fail ("Got " ++ show run ++ " But expected " ++ show (c ^. #_expected) ++ " for " ++ pretty (c ^. #_program)))
  where
    parseTests :: String -> [TestCase]
    parseTests s =
      let ls = lines s
          p = \line ->
            let stripped = stripPrefix line "partb"
             in case stripped of
                  Nothing -> let [prog, count] = splitOn ":" line in TestCase A (parse prog) (read @Int count)
                  Just rest -> let [prog, count] = splitOn ":" line in TestCase Bb (parse prog) (read @Int count)
       in map p ls
    pretty :: [Inst] -> String
    pretty insts = let p = map show insts in mconcat p

{-
== 2026 -- Day 02 ==
Benchmarks: benchmarking Part A
  time                 23.62 μs   (23.45 μs .. 23.79 μs)
                        1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 23.50 μs   (23.39 μs .. 23.61 μs)
  std dev              381.6 ns   (323.4 ns .. 457.5 ns)
  variance introduced by outliers: 12% (moderately inflated)

  benchmarking Part B
  time                 62.73 μs   (62.13 μs .. 63.33 μs)
                        0.999 R²   (0.999 R² .. 1.000 R²)
  mean                 62.73 μs   (62.32 μs .. 63.09 μs)
  std dev              1.249 μs   (1.093 μs .. 1.423 μs)
  variance introduced by outliers: 16% (moderately inflated) [took 10.28s] -}
benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Part A" (nf partA input),
      bench "Part B" (nf partB input)
    ]

-- INSTANCES --------------------------------------------------------------------------------

class FromChar a where
  fromChar :: Char -> Either String a
  fromCharUnsafe :: Char -> a
  fromCharUnsafe c =
    case fromChar c of
      Left err -> error $ "Got " ++ err
      Right ok -> ok

class FromString a where
  fromString :: String -> Either String a
  fromStringUnsafe :: String -> a
  fromStringUnsafe s =
    case fromString s of
      Left err -> error $ "Got " ++ err
      Right ok -> ok

instance FromString Inst where
  fromString = \case
    "r" -> Right R
    "o" -> Right O
    "y" -> Right Y
    "g" -> Right G
    "b" -> Right B
    "v" -> Right V
    s -> Left s

instance FromChar Inst where
  fromChar = \case
    'r' -> Right R
    'o' -> Right O
    'y' -> Right Y
    'g' -> Right G
    'b' -> Right B
    'v' -> Right V
    c -> Left $ show c

instance Show Inst where
  show = \case
    R -> "r"
    O -> "o"
    Y -> "y"
    G -> "g"
    B -> "b"
    V -> "v"
