-- | Adapter for the original stone-blinking solver.
module Solution (solution, solve) where

import qualified AOC.Solution as AOC
import qualified Main as Original
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

{- | Count stones after the given blink count, accepting arbitrary input whitespace.
Normalization retains the original parser's expected space-separated format.
-}
solve :: Integer -> String -> Integer
solve blinks content = Original.summ (Original.solution (Original.parse (unwords (words content))) blinks)

-- | Expose both parts with sample tests, independent of real puzzle input.
solution :: AOC.Solution
solution =
    AOC.withTests
        ( defaultMain $
            testGroup
                "2024 day 11"
                [ testCase "sample A" (solve 25 "125 17\n" @?= 55312)
                , testCase "sample B" (solve 75 "125 17" @?= 65601038650482)
                ]
        )
        (AOC.solution (solve 25) (solve 75))
