-- | A complete example using HUnit directly, with explicit failure-count checks.
module Solution (solution, puzzleTests) where

import qualified AOC.Solution as AOC
import Control.Monad (unless)
import System.Exit (exitFailure)
import qualified Test.HUnit as H

{- | Run HUnit cases against the supplied sample contents; fail on errors or failures.
HUnit's runTestTT returns counts even on failure; discarding them would be unsafe.
-}
puzzleTests :: String -> IO ()
puzzleTests sample = do
    counts <-
        H.runTestTT
            ( H.TestList
                [ H.TestLabel "line count" (H.TestCase (H.assertEqual "lines" 2 (length (lines sample))))
                , H.TestLabel "character count" (H.TestCase (H.assertEqual "characters" 5 (length sample)))
                ]
            )
    unless (H.errors counts == 0 && H.failures counts == 0) exitFailure

-- | Count input lines for A and characters for B; read day-local test.txt for the HUnit action.
solution :: AOC.Solution
solution = AOC.withTestInput "test.txt" puzzleTests (AOC.solution (length . lines) length)
