{-
== 2026 -- Day 04 ==
Benchmarks: benchmarking Part A
  time                 1.162 ms   (1.159 ms .. 1.164 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 1.161 ms   (1.159 ms .. 1.163 ms)
  std dev              6.011 μs   (5.041 μs .. 7.612 μs)
  
  benchmarking Part B
  time                 301.1 ms   (298.8 ms .. 303.6 ms)
                       1.000 R²   (1.000 R² .. 1.000 R²)
  mean                 300.3 ms   (299.4 ms .. 301.3 ms)
  std dev              1.235 ms   (704.7 μs .. 1.679 ms)
  variance introduced by outliers: 16% (moderately inflated) [took 11.86s]
-}
-- | Advent of Code 2026, day 04.
module Solution (solution) where

import AOC.Solution qualified as AOC
import Control.Monad (forM_, when)
import Criterion.Main (bench, defaultMain, nf)
import Data.List qualified as List
import Lib (mapIdx)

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
partA = sum . map (figureout) . parse . lines
partB = sum . map figureout . parse . (\x -> [x]) . filter (/= '\n')

tests :: String -> IO ()
tests (parse . lines -> input) = do
  let eas = [3, 2, 5, 4, 1, 1]
  forM_ (input `zip` eas) \(a, ea) -> do
    let num = figureout a
    when (num /= ea) (fail ("expected " <> show ea <> " got " <> show num <> " for " <> pretty a))

  assertPrefixWithFixture True [C 'r'] (foldl1 (++) $ take 3 $ repeat [C 'r', C 'g', C 'b']) "r should be a prefix for rgbrgbrgb"
  assertPrefixWithFixture True [C 'r', C 'g', C 'b'] (foldl1 (++) $ take 3 $ repeat [C 'r', C 'g', C 'b']) "rgb should be a prefix for rgbrgbrgb"

  assertPref True "abc" "abcdefg"

  assertPref False "?vr" "vr"
  assertPref False "?vr" "v"
  assertPref False "?vr" "r"
  assertPref True "?vr" "rv"
  where
    assertPref modifier a b = do
      let f = if modifier then not else id
      let actual = a `pref` b
      when (f actual) $
        (fail $ show a <> " is" <> (if modifier then " not " else " ") <> "a prefix of " <> show b <> " !")
    assertPrefixWithFixture modifier as bs msg = do
      let actual = prefixWithFixture as bs
      let f = if modifier then not else id
      when (f actual) $ fail msg

benches :: String -> IO ()
benches input =
  defaultMain
    [ bench "Part A" $ nf partA input,
      bench "Part B" $ nf partB input
    ]

data Fixture = Fix Char | Free | Pending Int
  deriving (Show)

-- >>>  fix (Pending 10) 10 'c'
-- Fix 'c'
-- >>> fix (Free) 10 'c'
-- Free
-- >>> fix (Fix 'c') 10 'a'
-- Fix 'c'
fix :: Fixture -> Int -> Char -> Fixture
fix p@(Pending k) i c
  | i == k = Fix c
  | otherwise = p
fix p _ _ = p

data C = Q Fixture | C Char
  deriving (Show)

instance Eq C where
  C c == C v = c == v
  Q (Fix i) == Q (Fix j) = i == j
  Q (Pending c) == Q (Pending c') = c == c'
  Q Free == _ = True
  Q _ == Q Free = True
  _ == _ = False

type LineContent = [C]

data Line
  = -- | if it just wildcards theres no need to keep the ???? as string
    Wildcard Int
  | Mixed LineContent
  deriving (Show)

pretty :: Line -> String
pretty (Wildcard int) = take int $ repeat '?'
pretty (Mixed content) = map (\case C c -> c; Q _ -> '?') content

figureout :: Line -> Int
figureout (Wildcard _) = 1 -- r/?+/ just needs one char to fill out
figureout (Mixed content) = go prefixes
  where
    -- >>> List.inits [ C 'a' , C 'b', Q, C 'a']
    -- [[],[C 'a'],[C 'a',C 'b'],[C 'a',C 'b',Q],[C 'a',C 'b',Q,C 'a']]
    prefixes = drop 1 $ List.inits content
    go :: [[C]] -> Int
    go prefs =
      case prefs of
        candidate : rest
          | content `isPrefix` candidate -> length candidate
          | otherwise -> go rest
        [] -> error $ "no prefix matches for " <> pretty (Mixed content) <> " ! "

pref :: String -> String -> Bool
content `pref` p =
  let content' = toLine content
      p' = toLine p
   in case (content', p') of
        (Mixed a, Mixed b) -> a `isPrefix` b
        (a, b) -> error $ "pref not defined for " <> show a <> "`pref`" <> show b

isPrefix :: LineContent -> [C] -> Bool
content `isPrefix` candidate =
  let fixed = mapIdx (\a i -> if matchesFreeQ a then Q (Pending i) else a) candidate
      inf = cycle fixed
   in content `prefixWithFixture` inf
  where
    matchesFreeQ (Q Free) = True
    matchesFreeQ _ = False

prefixWithFixture :: [C] -> [C] -> Bool
prefixWithFixture (C c : as) (Q (Pending i) : bs) = prefixWithFixture as (map (\q -> fix' q i c) bs)
  where
    fix' (Q f) a b = Q $ fix f a b
    fix' a _ _ = a
prefixWithFixture (C c' : as) (Q (Fix ch) : bs) = c' == ch && prefixWithFixture as bs
prefixWithFixture (_ : _) (Q Free : _) = error "encountered a Free Q"
prefixWithFixture (a : as) (b : bs) = a == b && prefixWithFixture as bs
prefixWithFixture [] _ = True
prefixWithFixture _ [] = False

parse :: [String] -> [Line]
parse = map toLine

toLine :: String -> Line
toLine line =
  case all (== '?') line of
    True -> Wildcard (length line)
    False -> Mixed $ map (\x -> if x == '?' then Q Free else C x) line

-- >>> parse ["abc", "cde", "e???", "???"]
-- [Mixed [C 'a',C 'b',C 'c'],Mixed [C 'c',C 'd',C 'e'],Mixed [C 'e',Q,Q,Q],Wildcard 3]

-- >>> "abc" `pref` "abcdefg"
-- True

-- >>> [Q Free,C 'r',C 'v'] `isPrefix` [Q Free]
-- True
