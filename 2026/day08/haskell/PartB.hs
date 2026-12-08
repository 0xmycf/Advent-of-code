{-# LANGUAGE LambdaCase #-}

module PartB
  ( tests,
    resolveClosed,
    reduceFrom,
  )
where

import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (fromJust)
import Lib (contains, gauss)

resolveClosed :: (Monad m) => [b] -> m (State Int) -> m b
resolveClosed s ls =
  [s !! i | c <- ls, let i = case c of Closed j -> j; Open _ -> error "resolveClosed: index is still open"]

ranges :: [(Int, Int)]
ranges =
  [ (m, n)
  | i <- [1 ..],
    let m = gauss (i - 1),
    let n = m + i - 1
  ]

rangeIdx :: Int -> (Int, (Int, Int))
rangeIdx idx = go 1
  where
    go i =
      let m = (gauss (i - 1))
          r = (m, m + i - 1)
       in if contains idx r
            then (i, r)
            else go (succ i)

type Range = (Int, Int)

-- >>> take 3 $ drop 15 ranges
-- [(120,135),(136,152),(153,170)]
{-

 0  "abcde"
 1  "abcdea"
     ^    ^
 2  "abcdeacb"
      ^^   ^^
 3  "abcdeacbedc"
       ^^^   ^^^
 4  "abcdeacbedccaed"  8765
        ^^^^    ^^^^
 5  "abcdeacbedccaedebcae"
         ^^^^^      ^^^^^
 6  "abcdeacbedccaedebcaecdebca"
          ^^^^^^         ^^^^^^
 7  "abcdeacbedccaedebcaecdebcaaccdebc"
           ^^^^^^^             ^^^^^^^

    0123456

    len 7, idx 0 => 7 - 0 [- 1] = 6
    len 7, idx 1 => 7 - 1 [- 1] = 5
    len 7, idx 2 => 7 - 2 [- 1] = 4
    len 7, idx 3 => 7 - 3 [- 1] = 3
    len 7, idx 4 => 7 - 4 [- 1] = 2
    len 7, idx 5 => 7 - 5 [- 1] = 1
    len 7, idx 6 => 7 - 6 [- 1] = 0

-}

-- >>> [flipp (0,6) idx | idx <- [0..6]]
-- [6,5,4,3,2,1,0]
-- >>> [flipp (7,13) idx | idx <- [0+7..6+7]]
-- [13,12,11,10,9,8,7]
-- >>> [flipp (10,14) idx | idx <- [11..14]]
-- [13,12,11,10]
flipp :: Range -> Int -> Int
flipp r@(a, _) idx = flippedNorm + a
  where
    len = size r
    toFlip x = len - x - 1
    idx' = idx - a
    flippedNorm = toFlip idx'

-- >>> let i = 0 in gauss $ 0 - 2
-- 0

growLenForI :: Int -> String -> Int
growLenForI i xs = (length xs - 1 - if i > 1 then 1 else 0) + gauss (i - 3)

whereFrom :: String -> Int -> Int
whereFrom xs idx =
  let grow = growLenForI i xs
      (i, r) = fromJust $ Just $ rangeIdx idx
      flipped = flipp r idx
   in (flipped) - grow - size r

data State a = Open a | Closed a
  deriving (Ord, Eq, Show)

reduceFrom :: [Char] -> [Int] -> [State Int]
reduceFrom xs idxs = go prepared
  where
    len = length xs
    prepared = map Open idxs
    from i =
      case i of
        Open j -> if j < 0 then Closed (j + len) else Open $ whereFrom xs j
        closed -> closed
    go cur =
      let new = map from cur
       in if all (\case Closed _ -> True; _ -> False) new
            then new
            else go new

rangeForIndex :: (Foldable t) => Int -> t Range -> Maybe Range
rangeForIndex i rs =
  find (contains i) rs

-- >>> sequenceA [snd <$> rangeForIndex2 i ranges | i <- [11..14]]
-- Just [(10,14),(10,14),(10,14),(10,14)]
-- >>> rangeForIndex 0 ranges
-- Just (0,0)
-- >>> rangeForIndex 1 ranges
-- Just (1,2)
-- >>> rangeForIndex 2 ranges
-- Just (1,2)
-- >>> rangeForIndex 3 ranges
-- Just (3,5)
rangeForIndex2 :: Int -> [Range] -> Maybe (Range, Range)
rangeForIndex2 i rs =
  find (contains i . snd) $
    rs `zip` drop 1 rs

-- >>> take 3 $ dropWhile (not . contains 160 . snd) $ ranges `zip` (drop 1 ranges)
-- [((136,152),(153,170)),((153,170),(171,189)),((171,189),(190,209))]

-- >>> size (3,5) == 3 -- (3,4,5)
-- True
size :: Range -> Int
size (a, b) = b - a + 1

tests :: String -> IO (Either [String] ())
tests s = do
  errs <- newIORef @[String] []
  let write err = modifyIORef' errs (err :)
  let expected = rangeForIndex 160 ranges
  let actual = rangeForIndex2 160 ranges
  when (expected /= (snd <$> actual)) (write "The range impls dont match in for the index point")
  let expectedParent = rangeForIndex 152 {- last idx of previous range -} ranges
  when (expectedParent /= (fst <$> actual)) (write $ "The range impls dont match in for the [p a r e n t s] index point: parent=" <> show expectedParent <> "; actual=" <> show (fst <$> actual))

  let expectedIdx = rangeForIndex 160 ranges
  let (_, actualIdx) = rangeIdx 160
  when (fromJust expectedIdx /= actualIdx) (write $ "The range impls dont match in for the [p a r e n t s] index point: parent=" <> show expectedIdx <> "; actual=" <> show actualIdx)

  -- 6 -> 20; 7
  let expectedFor6GrowDist = 9
  let expectedFor6IndexX = 20 - length s
  let (_, (new_x, _)) = fromJust $ rangeForIndex2 (25 - length s) ranges -- 20 .. 25 should be inside
  when (new_x /= expectedFor6IndexX) (write $ "The expected start/x index for the range is not " <> show expectedFor6IndexX <> " but " <> show new_x)
  let actualGrowDist = growLenForI 6 s
  when (actualGrowDist /= expectedFor6GrowDist) (write $ "grow dist mismatch: actual=" <> show actualGrowDist <> "; expected=" <> show expectedFor6GrowDist)

  dat <- readIORef errs
  case dat of
    [] -> pure . pure $ ()
    found -> pure . Left $ found
