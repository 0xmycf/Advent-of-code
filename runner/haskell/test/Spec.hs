-- | Behavioural tests for discovery, execution, rendering and shared helpers.
module Main (main) where

import AOC.Runner.CLI (Command (..), commandParser, optionsParser)
import AOC.Runner.Discovery
import AOC.Runner.Display
import AOC.Runner.Engine (runRunner)
import AOC.Runner.Guide (guideText)
import AOC.Runner.Process
import AOC.Runner.Types
import AOC.Solution qualified as AOC
import BenchmarkSpec qualified
import Control.Concurrent.Async (concurrently)
import Data.List (isInfixOf, nub)
import Debug qualified
import DependencySpec qualified
import Lib qualified
import Linear.V2 (V2 (V2))
import NewSpec qualified
import ParserSpec qualified
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import Search qualified
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Data.Text qualified as Text
import Test.Tasty
import Test.Tasty.HUnit
import TestInputSpec qualified
import TestsOnlySpec qualified

-- | Run the runner's regression suite; failed assertions produce a nonzero exit.
main :: IO ()
main =
    defaultMain $
        testGroup
            "runner"
            [ TestInputSpec.tests
            , TestsOnlySpec.tests
            , DependencySpec.tests
            , BenchmarkSpec.tests
            , ParserSpec.tests
            , NewSpec.tests
            , testCase "solution tests accept an arbitrary IO action" $ do
                let puzzle = AOC.withTests (pure ()) (AOC.solution length length)
                case AOC.tests puzzle of
                    Just action -> action
                    Nothing -> assertFailure "Test action was not registered"
            , testCase "ts traces a value and returns it unchanged" $
                Debug.ts [1, 2, 3 :: Int] @?= [1, 2, 3]
            , testCase "guide subcommand is parsed independently of puzzle options" $
                case execParserPure defaultPrefs (info commandParser mempty) ["guide"] of
                    Success Guide -> pure ()
                    _ -> assertFailure "guide command rejected"
            , testCase "existing runner flags remain available without a subcommand" $
                case execParserPure defaultPrefs (info commandParser mempty) ["--year", "2026", "--part", "b"] of
                    Success (Run options) -> selection options @?= Selection (Just 2026) Nothing (Just B)
                    _ -> assertFailure "existing flags rejected"
            , testCase "embedded guide contains usage and the solution contract" $ do
                assertBool "guide heading" ("# Haskell Advent of Code runner" `isInfixOf` guideText)
                assertBool "solution contract" ("## Day contract" `isInfixOf` guideText)
            , testCase "future years and language directories, numerical ordering" $
                withSystemTempDirectory "aoc-discovery" $ \root -> do
                    mapM_
                        (fixture root)
                        [ "2031/day10/Solution.hs"
                        , "2026/day04/haskell/Solution.hs"
                        , "2026/day02/main.hs"
                        , "2026/day02/Helper.hs"
                        , "2026/day26/Solution.hs"
                        , "notes/day01/Solution.hs"
                        ]
                    found <- discover root (Selection Nothing Nothing Nothing)
                    map puzzleKey found @?= [(2026, 2), (2026, 4), (2031, 10)]
                    selected <- discover root (Selection (Just 2026) (Just 4) (Just B))
                    map puzzleKey selected @?= [(2026, 4)]
            , testCase "numeric days and nested helper directories are accepted" $
                withSystemTempDirectory "aoc-numeric" $ \root -> do
                    fixture root "2040/04/Solution.hs"
                    fixture root "2040/04/helpers/Util.hs"
                    found <- discover root (Selection (Just 2040) (Just 4) Nothing)
                    map puzzleKey found @?= [(2040, 4)]
                    writeFile (root </> "2040/04/input.txt") "numeric day input"
                    case found of
                        [puzzle] -> loadInput root puzzle >>= (@?= Right "numeric day input")
                        _ -> assertFailure "Expected one numeric day"
            , testCase "part filter selects one or both parts" $ do
                selectedParts (Selection Nothing Nothing Nothing) @?= [A, B]
                selectedParts (Selection Nothing Nothing (Just A)) @?= [A]
            , testCase "short durations retain milliseconds" $ formatDuration 0.001 @?= "1ms"
            , testCase "slow durations are red only when colour is requested" $ do
                durationText True 15 @?= "15.00s"
                durationText True 16 @?= "\ESC[31m16.00s\ESC[0m"
                durationText False 16 @?= "16.00s"
            , testCase "BFS returns the historical goal-to-start path" $
                Search.bfs (\n -> [n + 1 | n < (4 :: Int)]) (== 4) 1 @?= Just [4, 3, 2, 1]
            , testCase "BFS handles cycles and duplicate neighbours" $
                Search.bfs (\n -> if n == (1 :: Int) then [1, 2, 2] else [1]) (== 3) 1 @?= Nothing
            , testCase "missing inputs report attempted paths" $
                withSystemTempDirectory "aoc-input" $ \root -> do
                    fixture root "2026/day01/Solution.hs"
                    [puzzle] <- discover root (Selection Nothing Nothing Nothing)
                    missing <- loadInput root puzzle
                    assertBool "missing input diagnostic" (case missing of Left message -> "Missing input" `isInfixOf` message; _ -> False)
                    writeFile (root </> "2026/day01/input.txt") "complete input"
                    loadInput root puzzle >>= (@?= Right "complete input")
            , testCase "subprocess timeout kills noncooperative code" $ do
                result <- runProcessTimed (Just 0.15) "/tmp" "sh" ["-c", "trap '' TERM; while :; do :; done"] ""
                processExit result @?= Nothing
                assertBool "deadline respected" (processElapsed result < 2)
            , testCase "concurrent jobs overlap rather than queue" $ do
                start <- monotonicSeconds
                (left, right) <-
                    concurrently
                        (runProcessTimed (Just 2) "/tmp" "sleep" ["0.3"] "")
                        (runProcessTimed (Just 2) "/tmp" "sleep" ["0.3"] "")
                end <- monotonicSeconds
                processExit left @?= Just ExitSuccess
                processExit right @?= Just ExitSuccess
                assertBool "overlapping wall time" (end - start < 0.55)
            , testCase "answer and tests execute independently under a part filter" $
                withSystemTempDirectory "aoc-integration" $ \root -> do
                    fixture root "2026/day04/haskell/Solution.hs"
                    let dir = root </> "2026/day04/haskell"
                    writeFile (dir </> "input.txt") "hello"
                    writeFile (dir </> "Solution.hs") $
                        unlines
                            [ "module Solution (solution) where"
                            , "import qualified AOC.Solution as S"
                            , "import Search (bfs)"
                            , "solution :: S.Solution"
                            , "solution = S.withTests (writeFile \"test-ran\" \"yes\" >> fail \"sentinel\") $"
                            , "  S.Solution (Just (\\input -> writeFile \"a-ran\" input >> pure (show (bfs (const []) (const True) (0::Int))))) (Just (\\_ -> writeFile \"b-ran\" \"bad\" >> pure \"bad\")) Nothing"
                            ]
                    result <- runRunner (Options root (Selection (Just 2026) (Just 4) (Just A)) (Just 1) 30 True False)
                    result @?= False
                    readFile (dir </> "a-ran") >>= (@?= "hello")
                    readFile (dir </> "test-ran") >>= (@?= "yes")
                    doesFileExist (dir </> "b-ran") >>= (@?= False)
            , testCase "parts and tests must all start before any can finish" $
                withSystemTempDirectory "aoc-barrier" $ \root -> do
                    fixture root "2032/day01/Solution.hs"
                    let dir = root </> "2032/day01"
                    writeFile (dir </> "input.txt") "input"
                    writeFile (dir </> "Solution.hs") $
                        unlines
                            [ "module Solution (solution) where"
                            , "import qualified AOC.Solution as S"
                            , "import Control.Concurrent (threadDelay)"
                            , "import System.Directory (doesFileExist)"
                            , "import Control.Monad (unless)"
                            , "gate :: String -> IO ()"
                            , "gate name = writeFile name \"started\" >> await (100::Int)"
                            , "await :: Int -> IO ()"
                            , "await 0 = fail \"jobs were serialized\""
                            , "await n = do"
                            , "  ready <- and <$> mapM doesFileExist [\"a-start\",\"b-start\",\"test-start\"]"
                            , "  unless ready (threadDelay 20000 >> await (n-1))"
                            , "solution :: S.Solution"
                            , "solution = S.withTests (gate \"test-start\") $"
                            , "  S.Solution (Just (\\_ -> gate \"a-start\" >> pure \"A\")) (Just (\\_ -> gate \"b-start\" >> pure \"B\")) Nothing"
                            ]
                    runRunner (Options root (Selection Nothing Nothing Nothing) (Just 4) 30 True False) >>= (@?= True)
            , testCase "tests still run when the real input is missing" $
                withSystemTempDirectory "aoc-no-input" $ \root -> do
                    fixture root "2033/day01/Solution.hs"
                    let dir = root </> "2033/day01"
                    writeFile (dir </> "Solution.hs") $
                        unlines
                            [ "module Solution (solution) where"
                            , "import qualified AOC.Solution as S"
                            , "solution :: S.Solution"
                            , "solution = S.withTests (writeFile \"test-ran\" \"yes\") (S.solution length length)"
                            ]
                    runRunner (Options root (Selection Nothing Nothing Nothing) (Just 2) 30 True False) >>= (@?= False)
                    readFile (dir </> "test-ran") >>= (@?= "yes")
            , testCase "progress retains sorted slots and shows combined timings" $ do
                let puzzle y d = Puzzle y d "/tmp" (Standard "/tmp/Solution.hs") []
                    frame =
                        renderProgress
                            False
                            20
                            [ Job (puzzle 2032 10) (PartTask B) (Running 18)
                            , Job (puzzle 2031 2) (PartTask A) (Finished 1 0.1 True "42")
                            , Job (puzzle 2031 2) (PartTask B) (Finished 1 0.2 True "84")
                            ]
                assertBool "completion count" ("1/2 puzzles finished" `isInfixOf` frame)
                assertBool "running slot" ("Part B: running [2.00s]" `isInfixOf` frame)
                assertBool "sum and wall timing" ("Parts total: 300ms; wall: 200ms" `isInfixOf` frame)
                assertBool "ordered slots" (take 2 (filter (\line -> "==" `isInfixOf` line) (lines frame)) == ["== 2031 -- Day 02 ==", "== 2032 -- Day 10 =="])
            , testCase "CLI rejects invalid days and deadlines" $ do
                mapM_
                    ( \args -> case execParserPure defaultPrefs (info optionsParser mempty) args of
                        Failure _ -> pure ()
                        _ -> assertFailure ("Accepted invalid arguments: " ++ show args)
                    )
                    [["--day", "26"], ["--timeout", "0"], ["--timeout", "NaN"], ["--part", "c"]]
            , testCase "CLI accepts unlimited runtime" $
                case execParserPure defaultPrefs (info optionsParser mempty) ["--year", "2026", "--timeout", "none"] of
                    Success options -> runTimeout options @?= Nothing
                    _ -> assertFailure "Valid options rejected"
            , testCase "signed integer parser rejects repeated minus signs" $ do
                Lib.parse (Lib.int :: Lib.Parser' Int) "-123" @?= Right (-123)
                assertBool "malformed sign is a parse failure" (case Lib.parse (Lib.int :: Lib.Parser' Int) "--1" of Left _ -> True; _ -> False)
            , testCase "a timed-out part does not stop its sibling or tests" $
                withSystemTempDirectory "aoc-timeout" $ \root -> do
                    fixture root "2034/day01/Solution.hs"
                    let dir = root </> "2034/day01"
                    writeFile (dir </> "input.txt") "input"
                    writeFile (dir </> "Solution.hs") $
                        unlines
                            [ "module Solution (solution) where"
                            , "import qualified AOC.Solution as S"
                            , "import Control.Concurrent (threadDelay)"
                            , "solution :: S.Solution"
                            , "solution = S.withTests (writeFile \"test-ran\" \"yes\") $"
                            , "  S.Solution (Just (\\_ -> threadDelay 2000000 >> pure \"too late\")) (Just (\\_ -> writeFile \"b-ran\" \"yes\" >> pure \"B\")) Nothing"
                            ]
                    runRunner (Options root (Selection Nothing Nothing Nothing) (Just 0.3) 30 True False) >>= (@?= False)
                    readFile (dir </> "b-ran") >>= (@?= "yes")
                    readFile (dir </> "test-ran") >>= (@?= "yes")
            , testCase "QuickCheck failures fail the test job without cancelling parts" $
                frameworkFailure
                    ["import Test.QuickCheck (quickCheckResult, isSuccess)"]
                    [ "result <- quickCheckResult False"
                    , "unless (isSuccess result) exitFailure"
                    ]
            , testCase "HUnit assertion failures fail the test job without cancelling parts" $
                frameworkFailure
                    ["import qualified Test.HUnit as H"]
                    [ "counts <- H.runTestTT (H.TestCase (H.assertEqual \"deliberate failure\" (1::Int) 2))"
                    , "unless (H.errors counts == 0 && H.failures counts == 0) exitFailure"
                    ]
            , testCase "HUnit exceptions fail the test job without cancelling parts" $
                frameworkFailure
                    ["import qualified Test.HUnit as H"]
                    [ "counts <- H.runTestTT (H.TestCase (ioError (userError \"test error\")))"
                    , "unless (H.errors counts == 0 && H.failures counts == 0) exitFailure"
                    ]
            , testCase "an explicit nonzero test exit does not cancel either part" $
                frameworkFailure [] ["exitFailure"]
            , testCase "2D neighbour names distinguish axes, diagonals and centre" $ do
                let centre = 0 :: Lib.Point
                    axes = Lib.getNeighbors2D centre
                    allNeighbors = Lib.getAllNeighbors2D centre
                    includingCenter = Lib.getAllNeighborsIncludingCenter2D centre
                length axes @?= 4
                length (nub axes) @?= 4
                length (nub allNeighbors) @?= 8
                length (nub includingCenter) @?= 9
                assertBool "axes exclude centre" (centre `notElem` axes)
                assertBool "all neighbours exclude centre" (centre `notElem` allNeighbors)
                assertBool "including-centre variant includes centre" (centre `elem` includingCenter)
                assertBool "all neighbours contain the axis neighbours" (all (`elem` allNeighbors) axes)
                assertBool "including-centre variant contains all neighbours" (all (`elem` includingCenter) allNeighbors)
            , testCase "3D neighbour names preserve the six axes and the full cube" $ do
                let centre = 0 :: Lib.Point3
                    axes = Lib.getNeighbors3D centre
                    includingCenter = Lib.getAllNeighborsIncludingCenter3D centre
                length (nub axes) @?= 6
                length (nub includingCenter) @?= 27
                assertBool "axes exclude centre" (centre `notElem` axes)
                assertBool "full cube includes centre" (centre `elem` includingCenter)
                assertBool "full cube contains the axis neighbours" (all (`elem` includingCenter) axes)
            , testCase "safe chunks handle empty input" $ Lib.groupNs 3 ([] :: [Int]) @?= Just []
            , testCase "base conversion reads digits across bases" $ do
                map (Lib.toBase 8) [0 .. 7] @?= [0 .. 7]
                map (Lib.toBase 8) [8, 9, 10] @?= [10, 11, 12]
                Lib.toBase 2 5 @?= 101
                Lib.fromBase 8 12 @?= Just 10
                Lib.fromBase 8 9 @?= Nothing
                all (\n -> Lib.fromBase 8 (Lib.toBase 8 n) == Just n) [0 .. 200] @?= True
            , testCase "bitmask helpers enumerate and apply masks" $ do
                Lib.bitmask "ab" @?= [[True, True], [True, False], [False, True], [False, False]]
                Lib.applyMask (+ 1) (* 2) [True, False, True] [1, 2, 3 :: Int] @?= [2, 4, 4]
                Lib.applyMaskId (+ 1) [False, True] [1, 2 :: Int] @?= [1, 3]
                Lib.allIndexes 'c' '_' (Text.pack "abcdefchaic") @?= [2, 6, 10]
                Lib.allIndexes 'x' '_' (Text.pack "abc") @?= []
            , testCase "gauss sums one to n and clamps negatives to zero" $ do
                map Lib.gauss [0, 1, 2, 3, 4, 5 :: Int] @?= [0, 1, 3, 6, 10, 15]
                map Lib.gauss [-1, -2 :: Int] @?= [0, 0]
                Lib.gauss (100000000 :: Int) @?= 5000000050000000
            , testCase "contains and containsV2 treat both ends as inside" $ do
                map (`Lib.contains` (3, 5)) [2, 3, 4, 5, 6 :: Int] @?= [False, True, True, True, False]
                map (Lib.containsV2 (V2 3 5)) [2, 3, 4, 5, 6 :: Int] @?= [False, True, True, True, False]
                all (\i -> Lib.contains i (-2, 7) == Lib.containsV2 (V2 (-2) 7) (i :: Int)) [-5 .. 10] @?= True
                Lib.contains (4 :: Int) (5, 3) @?= False
            ]

-- | Create an empty source at a relative fixture path beneath the test root.
fixture :: FilePath -> FilePath -> IO ()
fixture root path = do
    let full = root </> path
    createDirectoryIfMissing True (takeDirectory full)
    writeFile full "module Main where\nmain :: IO ()\nmain = pure ()\n"

{- | Compile a framework-specific failing suite and prove both puzzle parts still run.
Imports and action lines are source snippets; every suite must make the runner fail.
-}
frameworkFailure :: [String] -> [String] -> IO ()
frameworkFailure imports actionLines = withSystemTempDirectory "aoc-framework" $ \root -> do
    fixture root "2042/day01/Solution.hs"
    let directory = root </> "2042/day01"
    writeFile (directory </> "input.txt") "input"
    writeFile (directory </> "Solution.hs") $
        unlines $
            [ "module Solution (solution) where"
            , "import qualified AOC.Solution as S"
            , "import Control.Monad (unless)"
            , "import System.Exit (exitFailure)"
            ]
                ++ imports
                ++ [ "puzzleTests :: IO ()"
                   , "puzzleTests = do"
                   , "  writeFile \"test-ran\" \"yes\""
                   ]
                ++ map ("  " ++) actionLines
                ++ [ "solution :: S.Solution"
                   , "solution = S.withTests puzzleTests $"
                   , "  S.Solution (Just (\\_ -> writeFile \"a-ran\" \"yes\" >> pure \"A\")) (Just (\\_ -> writeFile \"b-ran\" \"yes\" >> pure \"B\")) Nothing"
                   ]
    runRunner (Options root (Selection Nothing Nothing Nothing) (Just 2) 30 True False) >>= (@?= False)
    mapM_ (\name -> readFile (directory </> name) >>= (@?= "yes")) ["a-ran", "b-ran", "test-ran"]
