-- | Selected puzzle tests run without real inputs, parts or benchmark actions.
module TestsOnlySpec (tests) where

import AOC.Runner.CLI (Command (..), commandParser)
import AOC.Runner.Engine (runRunnerTests)
import AOC.Runner.Types
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

-- | Check command routing, sample delivery and unsuccessful test outcomes.
tests :: TestTree
tests = testGroup "tests only"
    [ testCase "test command preserves year and day filters" $
        case execParserPure defaultPrefs (info commandParser mempty) ["test", "--year", "2098", "--day", "1"] of
            Success (Test options) -> selection options @?= Selection (Just 2098) (Just 1) Nothing
            _ -> assertFailure "test command rejected"
    , testCase "sample tests succeed without real input; parts and benchmarks never run" $
        withFixture "writeFile \"test-ran\" sample" $ \root directory -> do
            runRunnerTests (settings root) >>= (@?= True)
            readFile (directory </> "test-ran") >>= (@?= "synthetic sample")
            doesFileExist (directory </> "part-ran") >>= (@?= False)
            doesFileExist (directory </> "bench-ran") >>= (@?= False)
            doesFileExist (directory </> "input.txt") >>= (@?= False)
    , testCase "test failure is propagated without running puzzle parts" $
        withFixture "fail \"deliberate test failure\"" $ \root directory -> do
            runRunnerTests (settings root) >>= (@?= False)
            doesFileExist (directory </> "part-ran") >>= (@?= False)
    , testCase "a puzzle without registered tests fails clearly" $
        withFixture "pure ()" $ \root directory -> do
            writeFile (directory </> "Solution.hs") $ unlines
                [ "module Solution (solution) where"
                , "import qualified AOC.Solution as S"
                , "solution :: S.Solution"
                , "solution = S.solution (length :: String -> Int) length"
                ]
            runRunnerTests (settings root) >>= (@?= False)
    ]

-- | Select one synthetic puzzle with bounded compilation and test deadlines.
settings :: FilePath -> Options
settings root = Options root (Selection (Just 2098) (Just 1) Nothing) (Just 5) 60 True False

-- | Write sample-only fixtures and pass their paths to an assertion action.
withFixture :: String -> (FilePath -> FilePath -> IO ()) -> IO ()
withFixture testAction action = withSystemTempDirectory "aoc-tests-only" $ \root -> do
    let directory = root </> "2098/day01/haskell"
    createDirectoryIfMissing True directory
    writeFile (directory </> "sample.txt") "synthetic sample"
    writeFile (directory </> "Solution.hs") $ unlines
        [ "module Solution (solution) where"
        , "import qualified AOC.Solution as S"
        , "part :: String -> IO String"
        , "part _ = writeFile \"part-ran\" \"unexpected\" >> fail \"part executed\""
        , "solution :: S.Solution"
        , "solution = S.withBenchmarks (\\_ -> writeFile \"bench-ran\" \"unexpected\") $"
        , "  S.withTestInput \"sample.txt\" (\\sample -> " ++ testAction ++ ") $"
        , "  S.Solution (Just part) (Just part) Nothing"
        ]
    action root directory
