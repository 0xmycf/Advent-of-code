-- | Adapter for the historical day 3 DFA, which implements only part B.
module Solution (solution, solveB) where

import qualified AOC.Solution as AOC
import Data.Monoid (getSum)
import qualified Main as Original
import Test.Tasty (defaultMain)
import Test.Tasty.HUnit (testCase, (@?=))

-- | Sum enabled multiplication instructions in the raw corrupted memory text.
solveB :: String -> Int
solveB content = getSum (Original._sum (Original.solve Original.q0 Original.initialMemory content))

-- | Expose part B and its official example; part A is explicitly unavailable.
solution :: AOC.Solution
solution =
    AOC.withTests
        (defaultMain $ testCase "2024 day 03 sample B" (solveB "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))" @?= 48))
        (AOC.Solution Nothing (Just (pure . show . solveB)) Nothing)
