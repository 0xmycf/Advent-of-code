-- | Future-year example using QuickCheck directly, without a Tasty test tree.
module Solution (solution, numbers, puzzleTests) where

import qualified AOC.Solution as AOC
import Control.Monad (unless)
import Search (bfs)
import System.Exit (exitFailure)
import Test.QuickCheck (isSuccess, quickCheckResult)

-- | Parse one integer per whitespace-separated token; malformed tokens fail the part.
numbers :: String -> [Integer]
numbers = map read . words

{- | Check a sample file, parsing with QuickCheck and a fixed BFS example.
QuickCheck prints results but does not exit on failure, so inspect its Result.
-}
puzzleTests :: String -> IO ()
puzzleTests sample = do
    unless (sum (numbers sample) == 10) (fail "Part A sample failed")
    unless (product (numbers sample) == 30) (fail "Part B sample failed")
    result <- quickCheckResult parsingRoundTrip
    unless (isSuccess result) exitFailure
    unless
        (bfs (\n -> [n + 1 | n < (3 :: Int)]) (== 3) 1 == Just [3, 2, 1])
        (fail "Shared BFS example failed")

-- | Rendering and reparsing an integer list must preserve every value and its order.
parsingRoundTrip :: [Integer] -> Bool
parsingRoundTrip values = numbers (unwords (map show values)) == values

-- | Pass test.txt contents to the test action; parts use their separate real input.
solution :: AOC.Solution
solution = AOC.withTestInput "test.txt" puzzleTests (AOC.solution (sum . numbers) (product . numbers))
