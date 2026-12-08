-- | Benchmarks are opt-in, run after normal work and never overlap each other.
module BenchmarkSpec (tests) where

import AOC.Runner.Engine (runRunner, runRunnerWithBenchmarks)
import AOC.Runner.CLI (Command (..), commandParser)
import AOC.Runner.Types
import AOC.Solution qualified as S
import Control.Monad (forM_)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory
import System.FilePath ((</>))
import System.IO (readFile')
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

-- | Exercise registration compatibility, phase barriers, failures and deadlines.
tests :: TestTree
tests = testGroup "benchmarks"
    [ testCase "bench command retains year/day/part filters" $
        case execParserPure defaultPrefs (info commandParser mempty) ["bench", "--year", "2047", "--day", "1", "--part", "a"] of
            Success (Bench options _) -> selection options @?= Selection (Just 2047) (Just 1) (Just A)
            _ -> assertFailure "bench command rejected"
    , testCase "registration preserves existing positional constructors and tests" $ do
        let puzzle = S.withTests (pure ()) $ S.withBenchmarks (const (pure ())) $
                S.Solution (Just pure) Nothing Nothing
        assertBool "part preserved" (present (S.partA puzzle))
        assertBool "tests preserved" (present (S.tests puzzle))
        assertBool "benchmark preserved" (present (S.benchmarks puzzle))
    , testCase "normal runs do not invoke registered benchmarks" $
        withSystemTempDirectory "aoc-benchmark-opt-in" $ \root -> do
            fixture root 1 1 False False 0
            runRunner (settings root) >>= (@?= True)
            doesFileExist (root </> "1-bench") >>= (@?= False)
    , testCase "all tests finish before sequential benchmarks" $
        withSystemTempDirectory "aoc-benchmark-phases" $ \root -> do
            forM_ [1, 2] $ \day -> fixture root day 2 False False 60000
            runRunnerWithBenchmarks True (settings root) >>= (@?= True)
            readFile' (root </> "order") >>= (@?= "1\n2\n")
            mapM_ (\day -> doesFileExist (root </> show day ++ "-bench") >>= (@?= True)) [1 :: Int, 2]
    , testCase "benchmark failures are nonzero and do not cancel later benchmarks" $
        withSystemTempDirectory "aoc-benchmark-failure" $ \root -> do
            fixture root 1 2 False True 0
            fixture root 2 2 False False 0
            runRunnerWithBenchmarks False (settings root) >>= (@?= False)
            doesFileExist (root </> "2-bench") >>= (@?= True)
    , testCase "strict mode skips benchmarks after failed tests" $
        withSystemTempDirectory "aoc-benchmark-test-failure" $ \root -> do
            fixture root 1 1 True False 0
            runRunnerWithBenchmarks True (settings root) >>= (@?= False)
            doesFileExist (root </> "1-bench") >>= (@?= False)
    , testCase "default mode only warns about failed tests and still benchmarks" $
        withSystemTempDirectory "aoc-benchmark-test-warning" $ \root -> do
            fixture root 1 1 True False 0
            runRunnerWithBenchmarks False (settings root) >>= (@?= True)
            doesFileExist (root </> "1-bench") >>= (@?= True)
    , testCase "bench never runs the parts" $
        withSystemTempDirectory "aoc-benchmark-no-parts" $ \root -> do
            fixture root 1 1 False False 0
            runRunnerWithBenchmarks True (settings root) >>= (@?= True)
            mapM_ (\suffix -> doesFileExist (root </> "1" ++ suffix) >>= (@?= False)) ["-a", "-b"]
    , testCase "benchmark workers respect the configured timeout" $
        withSystemTempDirectory "aoc-benchmark-timeout" $ \root -> do
            fixture root 1 1 False False 2000000
            runRunnerWithBenchmarks True ((settings root){runTimeout = Just 0.3}) >>= (@?= False)
            doesFileExist (root </> "1-bench") >>= (@?= False)
    ]

-- | Test availability without evaluating an IO action.
present :: Maybe a -> Bool
present = maybe False (const True)

-- | Select all fixture days with short test deadlines and plain output.
settings :: FilePath -> Options
settings root = Options root (Selection (Just 2047) Nothing Nothing) (Just 5) 60 True False

{- | Write a synthetic day. Its benchmark checks all expected normal-job markers,
uses an exclusive directory to detect overlap, and records execution order.
-}
fixture :: FilePath -> Int -> Int -> Bool -> Bool -> Int -> IO ()
fixture root day total failTests failBenchmark delay = do
    let source = root </> "2047" </> show day </> "haskell"
        marker suffix = root </> show day ++ suffix
        required = [root </> show index ++ suffix | index <- [1 .. total], suffix <- ["-tests"]]
    createDirectoryIfMissing True source
    writeFile (source </> "input.txt") "benchmark input"
    writeFile (source </> "Solution.hs") $ unlines
        [ "module Solution (solution) where"
        , "import qualified AOC.Solution as S"
        , "import Control.Concurrent (threadDelay)"
        , "import Control.Exception (bracket_)"
        , "import Control.Monad (unless, when)"
        , "import System.Directory"
        , "import System.Environment (getArgs)"
        , "-- | Record a finished part."
        , "part :: FilePath -> String -> IO String"
        , "part path _ = writeFile path \"done\" >> pure \"answer\""
        , "-- | Record a test completion or the requested failure."
        , "puzzleTests :: IO ()"
        , "puzzleTests = writeFile " ++ show (marker "-tests") ++ " \"done\" >> when " ++ show failTests ++ " (fail \"test failure\")"
        , "-- | Check phase ordering, clean arguments, input and exclusive execution."
        , "benchRun :: String -> IO ()"
        , "benchRun input = do"
        , "  ready <- and <$> mapM doesFileExist " ++ show required
        , "  args <- getArgs"
        , "  unless (ready && null args && input == \"benchmark input\") (fail \"benchmark started too early or received wrong input/arguments\")"
        , "  bracket_ (createDirectory " ++ show (root </> "active") ++ ") (removeDirectory " ++ show (root </> "active") ++ ") $ do"
        , "    appendFile " ++ show (root </> "order") ++ " " ++ show (show day ++ "\n")
        , "    threadDelay " ++ show delay
        , "    when " ++ show failBenchmark ++ " (fail \"benchmark failure\")"
        , "    writeFile " ++ show (marker "-bench") ++ " \"done\""
        , "-- | Preserve the original three-field Solution constructor."
        , "solution :: S.Solution"
        , "solution = S.withBenchmarks benchRun $ S.withTests puzzleTests $ S.Solution (Just (part " ++ show (marker "-a") ++ ")) (Just (part " ++ show (marker "-b") ++ ")) Nothing"
        ]
