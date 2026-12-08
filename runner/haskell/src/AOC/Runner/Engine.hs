-- | Preflight, compilation and concurrent execution through a ReaderT environment.
module AOC.Runner.Engine (runRunner, runRunnerTests, runRunnerWithBenchmarks) where

import AOC.Runner.Discovery
import AOC.Runner.Display
import AOC.Runner.Language (languageOptions)
import AOC.Runner.Process
import AOC.Runner.Types
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently, withAsync)
import Control.Concurrent.STM
import Control.Exception (IOException, bracket_, catch, displayException)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Reader
import Data.List (intercalate)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.Console.ANSI (clearScreen, hSupportsANSI, hideCursor, setCursorPosition, showCursor)
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory, makeAbsolute)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO
import System.IO.Temp (withSystemTempDirectory)
import Text.Read (readMaybe)

-- | Prepared executable, its loaded input and supported jobs.
data Prepared = Prepared Puzzle FilePath (Either String String) [Task]

-- | Select normal execution, registered tests alone, or a final benchmark phase.
data RunMode = Solutions | TestsOnly | Benchmarks Bool deriving (Eq)

{- | Discover all requested sources, read every input, then build and run them.
Returns False for missing inputs, unavailable parts, build/test/run failures
or timeouts. Independent puzzles still finish. Temporary builds are removed.
-}
runRunner :: Options -> IO Bool
runRunner = runConfigured Solutions

{- | Compile selected days and run only their registered tests, concurrently.
Never read real puzzle inputs or request downloads. Missing tests, compilation
failures, failing tests and timeouts return False. Test callbacks load samples.
-}
runRunnerTests :: Options -> IO Bool
runRunnerTests = runConfigured TestsOnly

{- | Run the selected days' tests (never their parts), then their benchmarks.
With the strict flag, failed compilation or tests skip the benchmarks and return False;
otherwise they only produce a yellow warning. Benchmarks run one at a time after the
display thread stops; benchmark failures return False.
-}
runRunnerWithBenchmarks :: Bool -> Options -> IO Bool
runRunnerWithBenchmarks strict = runConfigured (Benchmarks strict)

-- | Resolve the puzzle root and execute the chosen solutions/tests/benchmark mode.
runConfigured :: RunMode -> Options -> IO Bool
runConfigured mode options = do
    root <- makeAbsolute (rootDirectory options)
    runReaderT (run mode) (options{rootDirectory = root})

-- | Execute the configured stages; ReaderT keeps configuration explicit and immutable.
run :: RunMode -> ReaderT Options IO Bool
run mode = do
    options <- ask
    liftIO $ withSystemTempDirectory "aoc-runner" $ \tmp -> do
        puzzles <- discover (rootDirectory options) (selection options)
        when (null puzzles) (putStrLn "No matching Haskell puzzles found.")
        inputs <- forM puzzles $ \puzzle -> do
            content <- if mode == TestsOnly then pure (Right "") else loadInput (rootDirectory options) puzzle
            pure (puzzle, content)
        -- Normal runs read inputs before compilation; tests-only skips them entirely.
        forM_ inputs $ \(puzzle, content) -> case content of
            Left problem -> putStrLn (identity puzzle ++ ": " ++ problem)
            Right _ -> pure ()
        builds <- forM (zip [0 :: Int ..] inputs) $ \(index, (puzzle, content)) ->
            prepare mode options (tmp </> show index) puzzle content
        let failures = [(puzzle, problem) | Left (puzzle, problem) <- builds]
            ready = [prepared | Right prepared <- builds]
        mapM_ (\(puzzle, problem) -> putStrLn (identity puzzle ++ ": " ++ problem)) failures
        let normalWork = [(puzzle, binary, input, task) | Prepared puzzle binary input tasks <- ready, task <- tasks, task /= BenchmarksTask]
            benchmarkWork = [(puzzle, binary, input, BenchmarksTask) | Prepared puzzle binary input tasks <- ready, BenchmarksTask <- tasks]
            jobs =
                [Job puzzle task Waiting | (puzzle, _, _, task) <- normalWork]
                    ++ [Job puzzle SetupTask (Rejected problem) | (puzzle, problem) <- failures]
        state <- newTVarIO jobs
        terminal <- (&&) <$> hIsTerminalDevice stdout <*> hSupportsANSI stdout
        let live = terminal && not (plainOutput options)
        good <- bracket_ (when live (putStr "\ESC[?1049h" >> hideCursor)) (when live (showCursor >> putStr "\ESC[?1049l")) $
            withAsync (displayLoop live state) $ \_ -> do
                outcomes <- mapConcurrently (execute options state) normalWork
                pure (and outcomes)
        finalJobs <- readTVarIO state
        now <- monotonicSeconds
        putStr (renderProgress live now finalJobs)
        let normalSuccess = not (null puzzles) && null failures && good
        case mode of
            Benchmarks strict
                | normalSuccess -> runBenchmarkPhase live options benchmarkWork
                | strict -> putStrLn "Benchmarks skipped: compilation or tests failed (--strict)." >> pure False
                | null puzzles -> pure False
                | otherwise -> do
                    putStrLn (yellow live "Warning: compilation or tests failed; running benchmarks anyway (use --strict to skip).")
                    runBenchmarkPhase live options benchmarkWork
            _ -> pure normalSuccess

{- | Execute benchmarks serially, with static announcements before each measurement.
All output rendering happens between workers, with no background display thread.
-}
runBenchmarkPhase :: Bool -> Options -> [(Puzzle, FilePath, Either String String, Task)] -> IO Bool
runBenchmarkPhase colour options work = do
    when (null work) (putStrLn "No benchmarks registered for the selected puzzles.")
    outcomes <- forM (zip [1 :: Int ..] work) $ \(index, item@(puzzle, _, _, task)) -> do
        putStrLn ("Benchmarks " ++ show index ++ "/" ++ show (length work) ++ ": " ++ identity puzzle)
        hFlush stdout
        state <- newTVarIO [Job puzzle task Waiting]
        good <- execute options state item
        jobs <- readTVarIO state
        now <- monotonicSeconds
        putStr (renderProgress colour now jobs)
        hFlush stdout
        pure good
    pure (and outcomes)

-- | Wrap a message in ANSI yellow when colour is enabled.
yellow :: Bool -> String -> String
yellow True message = "\ESC[33m" ++ message ++ "\ESC[0m"
yellow False message = message

-- | Human-readable identity for build and preflight diagnostics.
identity :: Puzzle -> String
identity puzzle = show (puzzleYear puzzle) ++ "/day" ++ show (puzzleDay puzzle)

{- | Compile one worker, excluding build/metadata time from solution timings.
Standard entries provide capabilities through a small, fixed metadata protocol.
-}
prepare :: RunMode -> Options -> FilePath -> Puzzle -> Either String String -> IO (Either (Puzzle, String) Prepared)
prepare mode options directory puzzle input = handleIO $ do
    createDirectoryIfMissing True directory
    (compiler, prefix, compilerDirectory) <- compilerCommand
    let binary = directory </> "puzzle"
        wrapper = directory </> "Worker.hs"
        baseArguments =
            [ "--make"
            , "-O2"
            , "-threaded"
            , "-v0"
            , "-outputdir"
            , directory
            , "-i" ++ puzzleDirectory puzzle
            , "-o"
            , binary
            ] ++ languageOptions
        bad message = Left (puzzle, message)
    case puzzleSource puzzle of
        Legacy entry
            | mode == TestsOnly -> pure (bad "Standalone sources do not register tests; add a Solution.hs adapter.")
            | not (allowLegacy options) -> pure (bad "Standalone Haskell source found; add Solution.hs, or use --legacy for its original combined main.")
            | selectPart (selection options) /= Nothing -> pure (bad "Legacy mains cannot select parts; add a Solution.hs adapter.")
            | otherwise -> do
                putStrLn (identity puzzle ++ ": compiling legacy main")
                built <- runProcessTimed (Just (buildTimeout options)) compilerDirectory compiler (prefix ++ baseArguments ++ [entry]) ""
                pure $
                    if processExit built == Just ExitSuccess
                        then Right (Prepared puzzle binary input [LegacyTask])
                        else bad (buildFailure built)
        Standard _ -> do
            writeFile wrapper "module AOCRunnerWorker (main) where\nimport qualified Solution\nimport AOC.Solution (workerMain)\nmain :: IO ()\nmain = workerMain Solution.solution\n"
            putStrLn (identity puzzle ++ ": compiling")
            built <-
                runProcessTimed
                    (Just (buildTimeout options))
                    compilerDirectory
                    compiler
                    (prefix ++ baseArguments ++ ["-package", "aoc-runner", "-main-is", "AOCRunnerWorker", wrapper] ++ puzzleSources puzzle)
                    ""
            if processExit built /= Just ExitSuccess
                then pure (bad (buildFailure built))
                else do
                    metadata <- runProcessTimed (Just 5) (puzzleDirectory puzzle) binary ["--describe"] ""
                    case (processExit metadata, readMaybe (processOutput metadata)) of
                        (Just ExitSuccess, Just (hasA, hasB, hasTests, hasBenchmarks)) -> do
                            let benching = case mode of Benchmarks _ -> True; _ -> False
                                parts = if mode == TestsOnly || benching then [] else selectedParts (selection options)
                                tasks = map PartTask parts ++ [TestsTask | hasTests] ++ [BenchmarksTask | benching && hasBenchmarks]
                                missing = [show part | part <- parts, not (if part == A then hasA else hasB)]
                            -- Keep unavailable requested parts as jobs: the worker reports failure,
                            -- while implemented parts and all tests still execute independently.
                            unless (null missing) (putStrLn (identity puzzle ++ ": unavailable parts " ++ intercalate ", " missing))
                            pure $ if mode == TestsOnly && not hasTests
                                then bad "No tests registered for this puzzle."
                                else Right (Prepared puzzle binary input tasks)
                        _ -> pure (bad ("Invalid solution metadata: " ++ processOutput metadata))
  where
    handleIO :: IO (Either (Puzzle, String) Prepared) -> IO (Either (Puzzle, String) Prepared)
    handleIO action = action `catch` (\errorValue -> pure (Left (puzzle, displayException (errorValue :: IOException))))

-- | Explain a compilation timeout or compiler failure, including captured diagnostics.
buildFailure :: ProcessResult -> String
buildFailure result = (if processExit result == Nothing then "Compilation timed out. " else "Compilation failed. ") ++ processOutput result

{- | Run one job and atomically publish both state transitions.
I/O failures become job failures; asynchronous cancellation propagates for cleanup.
-}
execute :: Options -> TVar [Job] -> (Puzzle, FilePath, Either String String, Task) -> IO Bool
execute options state (puzzle, binary, input, task) = withSystemTempDirectory "aoc-timing" $ \tmp -> do
    start <- monotonicSeconds
    update (Running start)
    let timingPath = tmp </> "timing"
    result <- case (task, input) of
        (TestsTask, _) -> invoke timingPath ""
        (_, Left problem) -> pure (ProcessResult (Just (ExitFailure 1)) problem 0)
        (_, Right content) -> invoke timingPath content
    let ok = processExit result == Just ExitSuccess
        output = case processExit result of
            Nothing -> "Timed out after " ++ maybe "unlimited" formatDuration (runTimeout options)
            _ -> processOutput result
    end <- monotonicSeconds
    (measuredStart, elapsed) <- readTiming timingPath start end
    update
        ( case (task, input) of
            (TestsTask, _) -> Finished measuredStart elapsed ok output
            (_, Left problem) -> Rejected problem
            _ -> Finished measuredStart elapsed ok output
        )
    pure ok
  where
    invoke :: FilePath -> String -> IO ProcessResult
    invoke timingPath content =
        runProcessTimed (runTimeout options) (puzzleDirectory puzzle) binary (arguments task ++ [timingPath | PartTask _ <- [task]]) content
            `catch` (\errorValue -> pure (ProcessResult (Just (ExitFailure 1)) (displayException (errorValue :: IOException)) 0))
    update :: Status -> IO ()
    update status = atomically $ modifyTVar' state (map (\job -> if jobPuzzle job == puzzle && jobTask job == task then job{jobStatus = status} else job))

-- | Map a job to the fixed worker command-line protocol.
arguments :: Task -> [String]
arguments (PartTask A) = ["a"]
arguments (PartTask B) = ["b"]
arguments TestsTask = ["--tests"]
arguments BenchmarksTask = ["--benchmarks"]
arguments LegacyTask = []
arguments SetupTask = []

{- | Refresh a fixed console region every 100ms; redirected output stays ANSI-free.
Cancellation of this scoped thread stops redraw before final results are printed.
-}
displayLoop :: Bool -> TVar [Job] -> IO ()
displayLoop live state = loop
  where
    loop :: IO ()
    loop = do
        jobs <- readTVarIO state
        now <- monotonicSeconds
        when live $ do
            setCursorPosition 0 0
            clearScreen
            putStr (renderProgress True now jobs)
            hFlush stdout
        threadDelay 100000
        loop

{- | Locate the owning Cabal checkout from this executable, independently of --root.
cabal exec supplies the in-place library and dependency package databases.
An installed runner falls back to its registered aoc-runner package.
-}
compilerCommand :: IO (FilePath, [String], FilePath)
compilerCommand = getExecutablePath >>= findProject . takeDirectory
  where
    findProject :: FilePath -> IO (FilePath, [String], FilePath)
    findProject directory = do
        let config = directory </> "runner/haskell/cabal.config"
            project = directory </> "cabal.project"
        found <- (&&) <$> doesFileExist config <*> doesFileExist project
        if found
            then pure ("cabal", ["--config-file=" ++ config, "exec", "--offline", "--", "ghc"], directory)
            else
                if takeDirectory directory == directory
                    then (\cwd -> ("ghc", [], cwd)) <$> getCurrentDirectory
                    else findProject (takeDirectory directory)

{- | Read worker evaluation timestamps, validating them against the process window.
Missing/invalid timings (tests, crashes and timeouts) use the whole job lifetime.
-}
readTiming :: FilePath -> Double -> Double -> IO (Double, Double)
readTiming path start end = do
    exists <- doesFileExist path
    timing <- if exists then readMaybe . T.unpack <$> T.readFile path else pure Nothing
    pure $ case timing of
        Just (workerStart, elapsed)
            | workerStart >= start && elapsed >= 0 && workerStart + elapsed <= end -> (workerStart, elapsed)
        _ -> (start, end - start)
