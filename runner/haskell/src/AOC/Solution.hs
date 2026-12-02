-- | The contract implemented by each year's day-local @Solution.hs@.
module AOC.Solution (Solution (Solution, partA, partB, tests), solution, withTests, withTestInput, readTestInput, withBenchmarks, benchmarks, workerMain) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (filterM)
import Data.Char (isDigit)
import Data.List (nub, stripPrefix)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getArgs, withArgs)
import System.Exit (die)
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, takeFileName, (</>))
import Text.Read (readMaybe)

{- | Input-to-answer actions, optional IO tests and optional input-to-benchmark actions.
Part actions receive complete input and return display text without printing.
Tests and benchmarks may print framework results and run in separate processes.
Missing parts are reported as unavailable.
-}
data Solution
    = Solution
        { partA :: Maybe (String -> IO String)
        , partB :: Maybe (String -> IO String)
        , tests :: Maybe (IO ())
        }
    -- Preserve the original three-field constructor for existing day modules.
    | BenchmarkedSolution
        { partA :: Maybe (String -> IO String)
        , partB :: Maybe (String -> IO String)
        , tests :: Maybe (IO ())
        , benchmarkAction :: String -> IO ()
        }

{- | Build a two-part solution from pure functions; Show formats each answer.
Parsing can be included in each function and is part of its measured runtime.
-}
solution :: (Show a, Show b) => (String -> a) -> (String -> b) -> Solution
solution a b = Solution (Just (pure . show . a)) (Just (pure . show . b)) Nothing

{- | Attach an IO test action, run independently even with a single-part filter.
Normal return means success; throw an exception or exit nonzero on failure.
Frameworks returning results/counts must check them explicitly in this action.
-}
withTests :: IO () -> Solution -> Solution
withTests action puzzle = puzzle{tests = Just action}

{- | Register a framework-independent benchmark action receiving the complete real input.
Only the bench command runs it, after successful parts/tests and without other runner jobs.
Normal return means success; exceptions and nonzero exits fail the command.
-}
withBenchmarks :: (String -> IO ()) -> Solution -> Solution
withBenchmarks action puzzle = BenchmarkedSolution (partA puzzle) (partB puzzle) (tests puzzle) action

-- | Return the registered benchmark callback, or Nothing for an ordinary solution.
benchmarks :: Solution -> Maybe (String -> IO ())
benchmarks Solution{} = Nothing
benchmarks puzzle@BenchmarkedSolution{} = Just (benchmarkAction puzzle)

{- | Read a named test file and pass its complete contents to a test action.
The action may use any framework. A missing/unreadable file fails the test job.
-}
withTestInput :: FilePath -> (String -> IO ()) -> Solution -> Solution
withTestInput path action = withTests (readTestInput path >>= action)

{- | Read a test file beside the solution, falling back to its day directory.
Absolute paths and paths containing .. are read exactly as requested.
Contents are fully read before returning; no real puzzle input is substituted.
-}
readTestInput :: FilePath -> IO String
readTestInput path
    | null path = ioError (userError "Test input filename must not be empty")
    | otherwise = do
        directory <- if isAbsolute path then pure "" else getCurrentDirectory
        let candidates = testInputCandidates directory path
        found <- filterM doesFileExist candidates
        case found of
            [] -> ioError (userError ("Missing test input; tried " ++ show candidates))
            file : _ -> T.readFile file >>= evaluate . force . T.unpack

{- | Prefer the source directory; a language directory can also use day-local samples.
Explicit absolute/parent paths keep their usual file-path meaning.
-}
testInputCandidates :: FilePath -> FilePath -> [FilePath]
testInputCandidates directory path
    | isAbsolute path = [path]
    | ".." `elem` splitDirectories path = [directory </> path]
    | isDayDirectory (takeFileName parent) = nub [directory </> path, parent </> path]
    | otherwise = [directory </> path]
  where
    parent = takeDirectory directory

-- | Recognize supported dayNN and numeric day names, without mistaking a year for a day.
isDayDirectory :: String -> Bool
isDayDirectory name =
    let digits = maybe name id (stripPrefix "day" name)
     in not (null digits) && all isDigit digits && case readMaybe digits :: Maybe Int of
            Just day -> day >= 1 && day <= 25
            Nothing -> False

{- | Internal entry: describe capabilities, run tests/benchmarks, or evaluate a part.
Answers are fully forced before writing; failures use the process exit status.
-}
workerMain :: Solution -> IO ()
workerMain puzzle = do
    args <- getArgs
    case args of
        ["--describe"] -> print (present (partA puzzle), present (partB puzzle), present (tests puzzle), present (benchmarks puzzle))
        ["--tests"] -> withArgs [] $ case tests puzzle of
            Nothing -> pure ()
            Just action -> action >> putStrLn "Passed"
        ["--benchmarks"] -> withArgs [] $ case benchmarks puzzle of
            Nothing -> pure ()
            Just action -> getContents >>= evaluate . force >>= action
        ["a", timingPath] -> run timingPath (partA puzzle)
        ["b", timingPath] -> run timingPath (partB puzzle)
        _ -> die "Internal worker: expected a, b, --describe, --tests or --benchmarks"
  where
    present :: Maybe a -> Bool
    present = maybe False (const True)
    run :: FilePath -> Maybe (String -> IO String) -> IO ()
    run _ Nothing = die "Part unavailable"
    run timingPath (Just action) = do
        input <- getContents >>= evaluate . force
        start <- clock
        answer <- action input >>= evaluate . force
        end <- clock
        writeFile timingPath (show (start, end - start))
        putStrLn answer
    clock :: IO Double
    clock = (/ 1000000000) . fromIntegral <$> getMonotonicTimeNSec
