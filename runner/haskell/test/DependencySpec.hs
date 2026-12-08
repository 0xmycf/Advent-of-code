-- | Prove supported packages and language defaults work in real puzzle workers.
module DependencySpec (tests) where

import AOC.Runner.Engine (runRunnerWithBenchmarks)
import AOC.Runner.Types
import DependencyFixture (solutionSource)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.IO (readFile')
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

-- | Compile and run all imports/extension assertions and real Criterion measurements.
tests :: TestTree
tests = testGroup "solution dependencies"
    [ testCase "supported packages and language defaults work in parts, tests and benchmarks" $
        withSystemTempDirectory "aoc-dependencies" $ \root -> do
            let source = root </> "2046/day01/haskell"
            createDirectoryIfMissing True source
            writeFile (source </> "Solution.hs") solutionSource
            writeFile (source </> "input.txt") "abc"
            runRunnerWithBenchmarks True (Options root (Selection (Just 2046) (Just 1) Nothing) (Just 15) 60 True False)
                >>= (@?= True)
            readFile' (source </> "benchmarks-ran") >>= (@?= "abc")
    ]
