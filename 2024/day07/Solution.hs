-- | Adapter for the original 2024 day 7 program; no file I/O in either part.
module Solution (solution, solveA) where

import qualified AOC.Solution as AOC
import qualified Main as Original
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

{- | Sum calibration targets reachable with addition and multiplication.
The input is the raw calibration document; the output is its part A total.
-}
solveA :: String -> Int
solveA content =
    sum
        [ target
        | (target, entries) <- Original.parse (lines content)
        , first : rest <- [map fst entries]
        , target `elem` foldl (\values next -> [op value next | value <- values, op <- Original.opsA]) [first] rest
        ]

-- | Expose both original puzzle parts and official sample regression tests.
solution :: AOC.Solution
solution =
    AOC.withTestInput
        "test.txt"
        ( \sample ->
            defaultMain $
                testGroup
                    "2024 day 07"
                    [ testCase "sample A" (solveA sample @?= 3749)
                    , testCase "sample B" (Original.solve (Original.parse (lines sample)) @?= 11387)
                    ]
        )
        (AOC.solution solveA (Original.solve . Original.parse . lines))
