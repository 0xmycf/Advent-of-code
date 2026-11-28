-- | Test-input contents are available to arbitrary IO-based test frameworks.
module TestInputSpec (tests) where

import AOC.Runner.Engine (runRunner)
import AOC.Runner.Types
import AOC.Solution qualified as AOC
import Data.IORef
import System.Directory
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

-- | Check strict file reads and real worker resolution without any network requests.
tests :: TestTree
tests =
    testGroup
        "test inputs"
        [ testCase "withTestInput passes complete file contents to an IO action" $
            withSystemTempDirectory "aoc-sample" $ \root -> do
                let path = root </> "test.txt"
                writeFile path "sample A\nsample B\n"
                received <- newIORef ""
                let puzzle = AOC.withTestInput path (writeIORef received) (AOC.solution length length)
                case AOC.tests puzzle of
                    Nothing -> assertFailure "No test action registered"
                    Just action -> action
                readIORef received >>= (@?= "sample A\nsample B\n")
        , testCase "readTestInput finishes reading before returning" $
            withSystemTempDirectory "aoc-strict-sample" $ \root -> do
                let path = root </> "test.txt"
                writeFile path "original\n"
                content <- AOC.readTestInput path
                writeFile path "changed\n"
                content @?= "original\n"
        , testCase "day-local samples reach a language-directory worker, independently of real input" $
            withSystemTempDirectory "aoc-day-samples" $ \root -> do
                let day = root </> "2045/day01"
                    source = day </> "haskell"
                writeSource source sampleSolution
                writeFile (source </> "input.txt") "real puzzle input"
                writeFile (day </> "test.txt") "sample A\n"
                writeFile (day </> "test.2.txt") "sample B\n"
                runRunner (settings root) >>= (@?= True)
                readFile (source </> "received") >>= (@?= "sample A\nsample B\n")
        , testCase "source-local sample files take precedence over day-local ones" $
            withSystemTempDirectory "aoc-local-samples" $ \root -> do
                let day = root </> "2045/day01"
                    source = day </> "haskell"
                writeSource source sampleSolution
                writeFile (source </> "input.txt") "real puzzle input"
                writeFile (source </> "test.txt") "sample A\n"
                writeFile (source </> "test.2.txt") "sample B\n"
                writeFile (day </> "test.txt") "wrong parent sample"
                writeFile (day </> "test.2.txt") "wrong parent sample"
                runRunner (settings root) >>= (@?= True)
                readFile (source </> "received") >>= (@?= "sample A\nsample B\n")
        , testCase "day-root solutions can read their local samples too" $
            withSystemTempDirectory "aoc-flat-samples" $ \root -> do
                let source = root </> "2045/01"
                writeSource source sampleSolution
                writeFile (source </> "input.txt") "real puzzle input"
                writeFile (source </> "test.txt") "sample A\n"
                writeFile (source </> "test.2.txt") "sample B\n"
                runRunner (settings root) >>= (@?= True)
                readFile (source </> "received") >>= (@?= "sample A\nsample B\n")
        , testCase "missing test files fail the test job while both parts still finish" $
            withSystemTempDirectory "aoc-missing-sample" $ \root -> do
                let source = root </> "2045/day01/haskell"
                writeSource source $
                    unlines
                        [ "module Solution (solution) where"
                        , "import qualified AOC.Solution as S"
                        , "solution :: S.Solution"
                        , "solution = S.withTestInput \"missing.txt\" (const (pure ())) $"
                        , "  S.Solution (Just (\\_ -> writeFile \"a-ran\" \"yes\" >> pure \"A\")) (Just (\\_ -> writeFile \"b-ran\" \"yes\" >> pure \"B\")) Nothing"
                        ]
                writeFile (source </> "input.txt") "real input"
                runRunner (settings root) >>= (@?= False)
                mapM_ (\name -> readFile (source </> name) >>= (@?= "yes")) ["a-ran", "b-ran"]
        , testCase "sample-based tests still run when the real input is absent" $
            withSystemTempDirectory "aoc-sample-only" $ \root -> do
                let day = root </> "2045/day01"
                    source = day </> "haskell"
                writeSource source sampleSolution
                writeFile (day </> "test.txt") "sample A\n"
                writeFile (day </> "test.2.txt") "sample B\n"
                runRunner (settings root) >>= (@?= False)
                readFile (source </> "received") >>= (@?= "sample A\nsample B\n")
        ]

-- | Supply short deadlines and plain output for a single fixture day.
settings :: FilePath -> Options
settings root = Options root (Selection (Just 2045) (Just 1) Nothing) (Just 2) 30 True False

-- | Write a standard day module without needing a Cabal component per fixture.
writeSource :: FilePath -> String -> IO ()
writeSource directory content = do
    createDirectoryIfMissing True directory
    writeFile (directory </> "Solution.hs") content

{- | A framework-independent suite receiving one sample and explicitly reading another.
The test action also verifies it receives no real-input contents and no worker arguments.
-}
sampleSolution :: String
sampleSolution =
    unlines
        [ "module Solution (solution) where"
        , "import qualified AOC.Solution as S"
        , "import Control.Monad (unless)"
        , "import System.Environment (getArgs)"
        , "puzzleTests :: String -> IO ()"
        , "puzzleTests first = do"
        , "  second <- S.readTestInput \"test.2.txt\""
        , "  args <- getArgs"
        , "  unless (first == \"sample A\\n\" && second == \"sample B\\n\" && null args) (fail \"wrong test input or arguments\")"
        , "  writeFile \"received\" (first ++ second)"
        , "solution :: S.Solution"
        , "solution = S.withTestInput \"test.txt\" puzzleTests (S.solution length length)"
        ]
