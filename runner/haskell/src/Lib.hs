{-# LANGUAGE DerivingStrategies #-}

-- | Reusable parsing, grids, collection and numeric helpers from 2022/2023.
module Lib
  ( Point,
    Point3,
    IdentityParser,
    Parser,
    Parser',
    FromChar (..),
    FromString (..),
    getLines,
    parse,
    mapIdx,
    commaListParser,
    gridParser,
    pointsWhere,
    int,
    maskChar,
    frequencyMap,
    FrequencyMap,
    newFrequencyMap,
    mostCommon,
    leastCommon,
    binToDec,
    getNeighbors2D,
    getNeighbors3D,
    getAllNeighborsIncludingCenter3D,
    getAllNeighbors2D,
    getAllNeighborsIncludingCenter2D,
    updiv,
    groupN,
    groupNs,
    tuple2,
    tuple3,
    takeWhileOneMore,
    range,
    both,
    intersections,
    (/\),
    (\/),
    toBase,
    fromBase,
    bitmask,
    applyMask,
    applyMaskId,
    allIndexes,
    gauss,
    contains,
    containsV2,
  )
where

import Control.Monad (replicateM)
import Data.Bifunctor (Bifunctor, bimap)
import Data.Bits (Bits (shiftL, (.|.)))
import Data.Char (ord)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity)
import Data.List (sortBy)
import Data.List qualified as List
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Void (Void)
import Linear (V2 (V2))
import Linear.V3 (V3 (..))
import Numeric.Optics (base, decimal)
import Optics (re, review, (%), (^?))
import Test.QuickCheck (Function)
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char qualified as MC

-- | A two-dimensional integer grid coordinate.
type Point = V2 Int

-- | A three-dimensional integer grid coordinate.
type Point3 = V3 Int

-- | Parser stream error-component result, using Identity as the base monad.
type IdentityParser stream errorComponent result = MP.ParsecT errorComponent stream Identity result

-- | String parser with a custom error-component type and result type.
type Parser errorComponent result = MP.Parsec errorComponent String result

-- | String parser without custom errors.
type Parser' = MP.Parsec Void String

-- | Types parsed from a single character; instances provide 'fromChar'.
class FromChar a where
  -- | Parse a character, describing a rejected one in 'Left'.
  fromChar :: Char -> Either String a

  -- | Like 'fromChar', but calls 'error' on rejected characters.
  fromCharUnsafe :: Char -> a
  fromCharUnsafe c =
    case fromChar c of
      Left err -> error $ "Got " ++ err
      Right ok -> ok

-- | Types parsed from a whole string; instances provide 'fromString'.
class FromString a where
  -- | Parse a string, describing a rejected one in 'Left'.
  fromString :: String -> Either String a

  -- | Like 'fromString', but calls 'error' on rejected strings.
  fromStringUnsafe :: String -> a
  fromStringUnsafe s =
    case fromString s of
      Left err -> error $ "Got " ++ err
      Right ok -> ok

-- | Read the lines of a file.
getLines :: FilePath -> IO [String]
getLines = fmap lines . readFile

-- | Run a Megaparsec parser on its stream, returning a result or located errors.
parse :: (MP.Stream s) => MP.Parsec Void s a -> s -> Either (MP.ParseErrorBundle s Void) a
parse rule = MP.parse rule "(source)"
{-# INLINEABLE parse #-}

-- | maps indexed
mapIdx :: (a -> Int -> b) -> [a] -> [b]
mapIdx f l = zipWith f l [0 ..]
{-# INLINE mapIdx #-}

-- | parses a list like 1,2,3,4,5 to [1,2,3,4,5]
commaListParser :: String -> IO (Either (MP.ParseErrorBundle String Void) [Int])
commaListParser s = fmap (fmap read) . parse (MP.sepBy (MP.some MC.digitChar) (MC.char ',')) <$> readFile s

-- | Parses a grid
--  Grid is indexed like a matrix
--  Grid looks like this:
--  (0,0) (0,1) (0,2) ...
--  (1,0) (1,1) (1,2) ...
--  ...
gridParser :: (Char -> a) -> [String] -> Map Point a
gridParser f = Map.fromList . concat . mapIdx (\a idx1 -> mapIdx (\b idx2 -> (V2 idx1 idx2, f b)) a)

-- | The points of a grid whose position and character satisfy the predicate.
-- Points are indexed as in 'gridParser'.
pointsWhere :: (Point -> Char -> Bool) -> [String] -> Set Point
pointsWhere p grid =
  Set.fromList
    [ point
    | (row, line) <- zip [0 ..] grid,
      (col, char) <- zip [0 ..] line,
      let point = V2 row col,
      p point char
    ]

-- | parses an integer
int :: (Num i, Read i, Ord e) => Parser e i
int = do
  sign <- MP.option "" (MC.string "-")
  digits <- MP.some MC.digitChar
  pure (read (sign ++ digits))
{-# INLINEABLE int #-}

-- | Creates a bitmask out of the char using the ord function.
--
-- >>> ord 'a'
-- 97
maskChar :: Integer -> Char -> Integer
maskChar acc c = acc .|. 1 `shiftL` (ord c - 97)
{-# INLINE maskChar #-}

-- | Frequency Map
frequencyMap :: (Foldable f, Ord a) => f a -> Map a Int
frequencyMap = Map.fromListWith (+) . map (\x -> (x, 1)) . toList
{-# INLINEABLE frequencyMap #-}

newtype FrequencyMap a = FrequencyMap {freqmap :: Map a Int}
  deriving newtype (Show)

-- | Making a new frequency map
newFrequencyMap :: (Foldable f, Ord a) => f a -> FrequencyMap a
newFrequencyMap = FrequencyMap . Map.fromListWith (+) . map (\x -> (x, 1)) . toList
{-# INLINEABLE newFrequencyMap #-}

mostX :: FrequencyMap a -> (Int -> Int -> Ordering) -> [a]
mostX FrequencyMap {freqmap} comp = map fst $ sortBy (\(_, a) (_, b) -> comp a b) $ Map.toList freqmap

mostCommon :: FrequencyMap a -> Maybe Int -> [a]
mostCommon freqmap opt =
  ( case opt of
      Nothing -> id
      Just n -> take n
  )
    $ mostX freqmap compare

leastCommon :: FrequencyMap a -> Maybe Int -> [a]
leastCommon freqmap opt =
  ( case opt of
      Nothing -> id
      Just n -> take n
  )
    $ mostX freqmap
    $ flip compare

-- | Converts a binary string to a decimal integer
-- Example: 10101
-- 2^0 * 1 + 2^1 * 0 + 2^2 * 1 + 2^3 * 0 + 2^4 * 1 = 1 + 4 + 16 = 21
-- sum_{i=0}{j-1}(2^i * x)
-- where
--  j is the length bitstring
--  x is the ith digit of the bitstring
-- Figured the correct syntax with a bit of help from here:
-- https://stackoverflow.com/questions/44217310/convert-binary-string-to-integer-value-using-first-order-functions
binToDec :: String -> Int
binToDec xs = go (0 :: Integer) (reverse xs)
  where
    go _ [] = 0
    go i (x : xs') = (2 ^ i * read [x]) + go (i + 1) xs'

-- | gets parallel (to x/y axis) perpendicular vectors to the input Coordinate
getNeighbors2D :: (Num a) => V2 a -> [V2 a]
getNeighbors2D (V2 a b) = [V2 a (b - 1), V2 (a + 1) b, V2 a (b + 1), V2 (a - 1) b]
{-# INLINEABLE getNeighbors2D #-}

-- | gets parallel (to x/y/z axis) perpendicular vectors to the input Coordinate
getNeighbors3D :: (Num a) => V3 a -> [V3 a]
getNeighbors3D (V3 a b c) =
  [V3 (a + x) b c | x <- [1, -1]]
    ++ [V3 a (b + y) c | y <- [1, -1]]
    ++ [V3 a b (c + z) | z <- [1, -1]]
{-# INLINEABLE getNeighbors3D #-}

-- | Return all 27 positions in the 3D cube around the input, including its centre.
getAllNeighborsIncludingCenter3D :: (Num a) => V3 a -> [V3 a]
getAllNeighborsIncludingCenter3D (V3 a b c) = [V3 (a + x) (b + y) (c + z) | x <- [1, 0, -1], y <- [1, 0, -1], z <- [1, 0, -1]]
{-# INLINEABLE getAllNeighborsIncludingCenter3D #-}

-- | gets neighbors parallel to x/y axis as well as the vectors in 45 degree angle relative to those.
getAllNeighbors2D :: (Num a) => V2 a -> [V2 a]
getAllNeighbors2D (V2 a b) = [V2 a (b - 1), V2 (a - 1) (b - 1), V2 (a + 1) b, V2 (a + 1) (b + 1), V2 a (b + 1), V2 (a - 1) (b + 1), V2 (a - 1) b, V2 (a + 1) (b - 1)]
{-# INLINEABLE getAllNeighbors2D #-}

-- | gets all Points in a 3x3 field, where the center is the input Point
getAllNeighborsIncludingCenter2D :: V2 Int -> [V2 Int]
getAllNeighborsIncludingCenter2D (V2 a b) = [V2 x y | x <- [a - 1, a, a + 1], y <- [b - 1, b, b + 1]]
{-# INLINE getAllNeighborsIncludingCenter2D #-}

-- | Integer division, rounded up.
updiv :: (Integral a) => a -> a -> a
updiv a b = if a `mod` b == 0 then a `div` b else (a `div` b) + 1
{-# INLINE updiv #-}

-- | unsafe split of a list into chunks of provided size
-- throws an error if n < 1
groupN :: Int -> [a] -> [[a]]
groupN _ [] = []
groupN n l
  | n > 0 = take n l : groupN n (drop n l)
  | otherwise = error "Negative or zero n"
{-# INLINEABLE groupN #-}

-- | safely splits a list into chunks of the provided Int = n
-- returns Nothing if the list is not evenly divisible by n or n < 1
groupNs :: Int -> [a] -> Maybe [[a]]
groupNs n l
  | n > 0
      && length l `mod` n == 0 =
      Just $ groupN n l
  | otherwise = Nothing
{-# INLINEABLE groupNs #-}

-- | converts a list of exactly 2 elements into a tuple
-- returns Nothing if the list is bigger or smaller than 2
tuple2 :: [a] -> Maybe (a, a)
tuple2 [a, b] = Just (a, b)
tuple2 _ = Nothing
{-# INLINE tuple2 #-}

-- | converts a list of exactly 3 elements into a tuple
-- returns Nothing if the list is bigger or smaller than 3
tuple3 :: [a] -> Maybe (a, a, a)
tuple3 [a, b, c] = Just (a, b, c)
tuple3 _ = Nothing
{-# INLINE tuple3 #-}

-- | Like takeWhile, but includes the first element that fails the predicate.
takeWhileOneMore :: (a -> Bool) -> [a] -> [a]
takeWhileOneMore p = foldr (\x ys -> if p x then x : ys else [x]) []
{-# INLINE takeWhileOneMore #-}

-- | Makes a list of the arguments.
--  If the the first arguemnt is higher it flips them.
--
--  # Examples
--  range 3 0 == [0..3] == range 0 3
range :: (Ord a, Enum a) => a -> a -> [a]
range x y = if x <= y then [x .. y] else [y .. x]
{-# INLINEABLE range #-}

-- | Shorthand for bimap f f
-- Same as join bimap
both :: (Bifunctor p) => (c -> d) -> p c c -> p d d
both f = bimap f f
{-# INLINE both #-}

-- | Set.intersection for a nonempty list of sets.
intersections :: (Ord a) => [Set a] -> Set a
intersections = List.foldl1' Set.intersection
{-# INLINEABLE intersections #-}

-- | Operator for @Set.intersection@
(/\) :: (Ord a) => Set a -> Set a -> Set a
(/\) = Set.intersection
{-# INLINE (/\) #-}

-- | Operator for @Set.union@
(\/) :: (Ord a) => Set a -> Set a -> Set a
(\/) = Set.union
{-# INLINE (\/) #-}

-- | @toBase b n@ renders @n@ in base @b@ (2 to 10) and reads the digits back as a
-- decimal number, so @toBase 8 10 == 12@ (assuming @n@ is written in base 10).
toBase :: Int -> Int -> Int
toBase b num = read (review (base b) num)

-- | Inverse of 'toBase': reads the decimal digits of @n@ as a base @b@ number.
-- 'Nothing' if a digit is not valid in that base, so @fromBase 8 12 == Just 10@
-- and @fromBase 8 9 == Nothing@.
fromBase :: Int -> Int -> Maybe Int
fromBase b num = num ^? re decimal % base b

-- | Creates all bitmasks [Bool] for the input list.
-- >>> bitmask [1,2,3]
-- [[True,True,True],[True,True,False],[True,False,True],[True,False,False],[False,True,True],[False,True,False],[False,False,True],[False,False,False]]
bitmask :: [a] -> [[Bool]]
bitmask xs = replicateM (length xs) [True, False]
{-# INLINEABLE bitmask #-}

-- | caller must ensure that @length mask == length xs@
-- f is applyed for truthy values, g for falsy
applyMask :: (a -> b) -> (a -> b) -> [Bool] -> [a] -> [b]
applyMask f g mask xs =
  map
    (\(bl, v) -> if bl then f v else g v)
    (mask `zip` xs)
{-# INLINE applyMask #-}

-- | 'applyMask' with @g = id@.
applyMaskId :: (a -> a) -> [Bool] -> [a] -> [a]
applyMaskId f mask xs = applyMask f id mask xs
{-# INLINE applyMaskId #-}

-- | Finds all indexes of the character @c@ in the text, in ascending order.
-- @r@ is only used as a placeholder while scanning and must differ from @c@.
-- >>> allIndexes 'c' '_' (Text.pack "abcdefchaic")
-- [2,6,10]
allIndexes :: Char -> Char -> Text.Text -> [Int]
allIndexes c r txt
  | c == r = error "needle must differ from replacement"
  | otherwise = reverse $ go txt []
  where
    r' = Text.singleton r
    go t acc =
      case Text.findIndex (== c) t of
        Nothing -> acc
        Just idx ->
          let (hd, tl) = Text.splitAt idx t
              new = hd <> r' <> Text.drop 1 tl
           in go new (idx : acc)

-- | Gauss sum: @gauss n@ is @1 + 2 + .. + n@. Negative inputs give 0.
--
-- >>> gauss 3
-- 6
-- >>> fmap gauss [ 0, -1, -2 ]
-- [0,0,0]
gauss :: (Integral a) => a -> a
gauss n
  | n < 0 = 0
  | otherwise = (n * (n + 1)) `div` 2
{-# INLINEABLE gauss #-}

-- | Is the value inside the inclusive range @(a, b)@?
--
-- >>> contains 3 (3, 5)
-- True
-- >>> contains 6 (3, 5)
-- False
contains :: (Ord a) => a -> (a, a) -> Bool
contains i (a, b) = a <= i && i <= b
{-# INLINE contains #-}

-- | Like 'contains', but the inclusive range is a 'V2'.
--
-- >>> containsV2 5 (V2 3 5)
-- True
-- >>> containsV2 2 (V2 3 5)
-- False
containsV2 :: (Ord a) => a -> V2 a -> Bool
containsV2 i (V2 a b) = a <= i && i <= b
{-# INLINE containsV2 #-}
