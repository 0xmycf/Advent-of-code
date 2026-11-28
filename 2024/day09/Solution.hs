-- | Input-independent adapter for the original mutable-vector disk compactor.
module Solution (solution, solvePart) where

import qualified AOC.Solution as AOC
import qualified Data.Vector.Mutable as VM
import qualified Main as Original
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

{- | Parse raw disk digits, run the requested compactor and return its checksum.
The original parser expects a final newline, so normalize it for both file forms.
-}
solvePart :: Bool -> String -> IO Int
solvePart wholeFiles content = do
    vector <- Original.input (pure (takeWhile (/= '\n') content ++ "\n"))
    compacted <- (if wholeFiles then Original.solutionB else Original.solution) vector
    snd <$> VM.foldl' (\(index, total) block -> let (next, value) = Original.calculate index block in (next, total + value)) (0, 0) compacted

-- | Expose separately timed parts and the official sample checksums.
solution :: AOC.Solution
solution =
    AOC.withTests
        ( defaultMain $
            testGroup
                "2024 day 09"
                [ testCase "sample A" (solvePart False "2333133121414131402" >>= (@?= 1928))
                , testCase "sample B" (solvePart True "2333133121414131402\n" >>= (@?= 2858))
                ]
        )
        (AOC.Solution (Just (fmap show . solvePart False)) (Just (fmap show . solvePart True)) Nothing)
