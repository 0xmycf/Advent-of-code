-- | Offline tests for scaffolding, input caching and authenticated download transport.
module NewSpec (tests) where

import AOC.Runner.CLI (Command (..), commandParser)
import AOC.Runner.New
import Data.IORef
import Data.List (isInfixOf)
import Data.Time (UTCTime)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.IO (readFile')
import Test.Tasty
import Test.Tasty.HUnit

-- | Verify new-day commands with fake credentials and no real HTTP requests.
tests :: TestTree
tests =
    testGroup
        "new day"
        [ testCase "CLI accepts a Haskell scaffold without downloading" $
            case execParserPure defaultPrefs (info commandParser mempty) ["new", "--year", "2026", "--day", "1", "--no-input"] of
                Success (New options) -> do
                    newYear options @?= 2026
                    newDayNumber options @?= 1
                    noInput options @?= True
                _ -> assertFailure "new command rejected"
        , testCase "CLI requires a year/day and rejects invalid AoC dates" $
            mapM_
                ( \args -> case execParserPure defaultPrefs (info commandParser mempty) args of
                    Failure _ -> pure ()
                    _ -> assertFailure ("Accepted invalid command: " ++ show args)
                )
                [["new"], ["new", "--year", "2014", "--day", "1"], ["new", "--year", "2026", "--day", "26"]]
        , testCase "scaffolding is offline and never overwrites a solution" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                doesFileExist (root </> "2026/day01/haskell/Solution.hs") >>= (@?= True)
                writeFile (root </> "2026/day01/haskell/Solution.hs") "my work"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                readFile (root </> "2026/day01/haskell/Solution.hs") >>= (@?= "my work")
        , testCase "template registers typed parts, sample tests and benchmarks" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options{newDayNumber = 2, noInput = True} >>= (@?= True)
                generated <- readFile' (root </> "2026/day02/haskell/Solution.hs")
                generated @?= unlines
                    [ "-- | Advent of Code 2026, day 02."
                    , "module Solution (solution) where"
                    , ""
                    , "import AOC.Solution qualified as AOC"
                    , ""
                    , "solution :: AOC.Solution"
                    , "solution ="
                    , "  AOC.withBenchmarks"
                    , "    benches"
                    , "    ( AOC.withTestInput"
                    , "        \"./input.test.txt\""
                    , "        tests"
                    , "        (AOC.solution partA partB)"
                    , "    )"
                    , ""
                    , "partA, partB :: String -> Int"
                    , "partA = undefined"
                    , "partB = undefined"
                    , ""
                    , "tests :: String -> IO ()"
                    , "tests = undefined"
                    , ""
                    , "benches :: String -> IO ()"
                    , "benches = undefined"
                    ]
        , testCase "existing test inputs are linked from supported same-day locations" $
            mapM_ (\relative -> sandbox $ \root options -> do
                let sample = root </> relative
                    destination = root </> "2026/day01/haskell/input.test.txt"
                createDirectoryIfMissing True (takeDirectory sample)
                writeFile sample "synthetic sample"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                pathIsSymbolicLink destination >>= (@?= True)
                readFile' destination >>= (@?= "synthetic sample")
                renameDirectory (root </> "2026") (root </> "moved-year")
                readFile' (root </> "moved-year/day01/haskell/input.test.txt") >>= (@?= "synthetic sample"))
                [ "2026/day01/haskell/test.txt"
                , "2026/day01/input.test.txt"
                , "2026/day01/test.txt"
                , "2026/input/day01.test.txt"
                ]
        , testCase "source-local test input wins over day-local and year-local samples" $
            sandbox $ \root options -> do
                createDirectoryIfMissing True (root </> "2026/day01/haskell")
                createDirectoryIfMissing True (root </> "2026/input")
                writeFile (root </> "2026/day01/haskell/test.txt") "local"
                writeFile (root </> "2026/day01/input.test.txt") "parent canonical"
                writeFile (root </> "2026/day01/test.txt") "parent legacy"
                writeFile (root </> "2026/input/day01.test.txt") "year"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                getSymbolicLinkTarget (root </> "2026/day01/haskell/input.test.txt") >>= (@?= "test.txt")
        , testCase "rerunning new links a sample added later without copying it" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                let sample = root </> "2026/day01/test.txt"
                    destination = root </> "2026/day01/haskell/input.test.txt"
                writeFile sample "first"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                getSymbolicLinkTarget destination >>= (@?= "../test.txt")
                writeFile sample "updated"
                readFile' destination >>= (@?= "updated")
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                getSymbolicLinkTarget destination >>= (@?= "../test.txt")
        , testCase "an existing source-local sample is never replaced" $
            sandbox $ \root options -> do
                createDirectoryIfMissing True (root </> "2026/day01/haskell")
                let destination = root </> "2026/day01/haskell/input.test.txt"
                writeFile destination "my sample"
                writeFile (root </> "2026/day01/test.txt") "other sample"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                pathIsSymbolicLink destination >>= (@?= False)
                readFile' destination >>= (@?= "my sample")
        , testCase "an existing dangling sample symlink is preserved" $
            sandbox $ \root options -> do
                createDirectoryIfMissing True (root </> "2026/day01/haskell")
                let destination = root </> "2026/day01/haskell/input.test.txt"
                createFileLink "missing-custom-sample.txt" destination
                writeFile (root </> "2026/day01/test.txt") "other sample"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                getSymbolicLinkTarget destination >>= (@?= "missing-custom-sample.txt")
        , testCase "missing samples leave no empty file or broken generated link" $
            sandbox $ \root options -> do
                createDirectoryIfMissing True (root </> "2026/day02")
                writeFile (root </> "2026/day02/test.txt") "another day"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                names <- listDirectory (root </> "2026/day01/haskell")
                assertBool "no placeholder" ("input.test.txt" `notElem` names)
        , testCase "numeric day-root solutions get a local relative sample link" $
            sandbox $ \root options -> do
                let day = root </> "2026/01"
                createDirectoryIfMissing True day
                writeFile (day </> "Solution.hs") "existing solution"
                writeFile (day </> "test.txt") "numeric day sample"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                getSymbolicLinkTarget (day </> "input.test.txt") >>= (@?= "test.txt")
                readFile' (day </> "input.test.txt") >>= (@?= "numeric day sample")
        , testCase "an existing day-root solution is reused without a second Haskell entry" $
            sandbox $ \root options -> do
                let original = root </> "2026/day01/Solution.hs"
                createDirectoryIfMissing True (takeDirectory original)
                writeFile original "existing solution"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                readFile original >>= (@?= "existing solution")
                doesFileExist (root </> "2026/day01/haskell/Solution.hs") >>= (@?= False)
        , testCase "scaffolding adds a year Makefile beside a root wrapper and preserves edits" $
            sandbox $ \root options -> do
                writeFile (root </> "Makefile") "# Root runner shortcuts\n"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                wrapper <- readFile' (root </> "2026/Makefile")
                assertBool "Year is inferred" ("YEAR ?= $(notdir $(CURDIR))" `isInfixOf` wrapper)
                assertBool "Root shortcuts are included" ("include ../Makefile" `isInfixOf` wrapper)
                writeFile (root </> "2026/Makefile") "# My shortcuts\n"
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                readFile (root </> "2026/Makefile") >>= (@?= "# My shortcuts\n")
        , testCase "standalone puzzle roots do not get a broken Makefile" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                doesFileExist (root </> "2026/Makefile") >>= (@?= False)
        , testCase "legacy standalone work is preserved rather than hidden by a scaffold" $
            sandbox $ \root options -> do
                let original = root </> "2026/day01/day01.hs"
                createDirectoryIfMissing True (takeDirectory original)
                writeFile original "module Main where\nmain = pure ()\n"
                newDayWith released neverFetch options{noInput = True} >>= (@?= False)
                doesFileExist (root </> "2026/day01/haskell/Solution.hs") >>= (@?= False)
        , testCase "a directory at the input destination causes an error and is preserved" $
            sandbox $ \root options -> do
                writeFile (root </> "cookie.txt") "deadbeef"
                let destination = root </> "2026/input/day01.txt"
                createDirectoryIfMissing True destination
                newDayWith released (\_ _ temporary -> writeFile temporary "input" >> pure Downloaded) options >>= (@?= False)
                doesDirectoryExist destination >>= (@?= True)
                listDirectory (root </> "2026/input") >>= (@?= ["day01.txt"])
        , testCase "before unlock no cookie is needed and no request is sent" $
            sandbox $ \root options -> do
                newDayWith (read "2026-12-01 04:59:59 UTC") neverFetch options >>= (@?= True)
                doesFileExist (root </> "2026/input/day01.txt") >>= (@?= False)
        , testCase "at unlock one request downloads the selected input" $
            sandbox $ \root options -> do
                writeFile (root </> "cookie.txt") "session=deadbeef\n"
                calls <- newIORef (0 :: Int)
                let fetch url cookie destination = do
                        url @?= "https://adventofcode.com/2026/day/1/input"
                        cookie @?= "deadbeef"
                        modifyIORef' calls (+ 1)
                        writeFile destination "2\n3\n5\n"
                        pure Downloaded
                newDayWith released fetch options >>= (@?= True)
                readIORef calls >>= (@?= 1)
                readFile (root </> "2026/input/day01.txt") >>= (@?= "2\n3\n5\n")
                newDayWith released neverFetch options >>= (@?= True)
        , testCase "source-local cached inputs suppress downloads too" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options{noInput = True} >>= (@?= True)
                writeFile (root </> "2026/day01/haskell/input.txt") "existing input"
                newDayWith released neverFetch options >>= (@?= True)
                doesFileExist (root </> "2026/input/day01.txt") >>= (@?= False)
        , testCase "missing credentials preserve the scaffold and fail without a request" $
            sandbox $ \root options -> do
                newDayWith released neverFetch options >>= (@?= False)
                doesFileExist (root </> "2026/day01/haskell/Solution.hs") >>= (@?= True)
                doesFileExist (root </> "2026/input/day01.txt") >>= (@?= False)
        , testCase "cookie validation rejects non-token data and header injection" $
            sandbox $ \root options ->
                mapM_
                    ( \cookie -> do
                        writeFile (root </> "cookie.txt") cookie
                        newDayWith released neverFetch options >>= (@?= False)
                    )
                    ["", "test@example.invalid", "deadbeef\nX-Extra: private", "session=deadbeef; other=value"]
        , testCase "unavailable inputs do not create empty or error input files" $
            sandbox $ \root options -> do
                writeFile (root </> "cookie.txt") "deadbeef"
                newDayWith released (\_ _ destination -> writeFile destination "not available" >> pure Unavailable) options >>= (@?= True)
                listDirectory (root </> "2026/input") >>= (@?= [])
        , testCase "failed and invalid downloads never become puzzle inputs" $
            sandbox $ \root options -> do
                writeFile (root </> "cookie.txt") "deadbeef"
                mapM_
                    ( \(body, outcome) -> do
                        newDayWith released (\_ _ destination -> writeFile destination body >> pure outcome) options >>= (@?= False)
                        listDirectory (root </> "2026/input") >>= (@?= [])
                    )
                    [("partial", DownloadFailed "network failure"), ("", Downloaded), ("<!DOCTYPE html><html>login</html>", Downloaded)]
        , testCase "an input created during a download is never overwritten" $
            sandbox $ \root options -> do
                writeFile (root </> "cookie.txt") "deadbeef"
                let fetch _ _ destination = do
                        writeFile (root </> "2026/input/day01.txt") "existing winner"
                        writeFile destination "downloaded loser"
                        pure Downloaded
                newDayWith released fetch options >>= (@?= True)
                readFile (root </> "2026/input/day01.txt") >>= (@?= "existing winner")
        , testCase "curl receives credentials on stdin, generic UA and no redirects" $
            withSystemTempDirectory "aoc-fake-curl" $ \root -> do
                let executablePath = root </> "fake curl"
                    destination = root </> "download"
                shell <- findExecutable "sh" >>= maybe (assertFailure "Missing test shell" >> pure "") pure
                writeFile executablePath $
                    unlines
                        [ "#!" ++ shell
                        , "base=$(dirname \"$0\")"
                        , "printf '%s\\n' \"$@\" > \"$base/args\""
                        , "cat > \"$base/stdin\""
                        , "while [ \"$#\" -gt 0 ]; do"
                        , "  case \"$1\" in --output) shift; printf 'input\\n' > \"$1\" ;; esac"
                        , "  shift"
                        , "done"
                        , "cat \"$base/response\""
                        ]
                writeFile (root </> "response") "200\ntext/plain"
                permissions <- getPermissions executablePath
                setPermissions executablePath permissions{executable = True}
                curlFetcherWith executablePath "https://adventofcode.com/2026/day/1/input" "deadbeef" destination >>= (@?= Downloaded)
                arguments <- readFile (root </> "args")
                assertBool "token omitted from arguments" (not ("deadbeef" `isInfixOf` arguments))
                assertBool "generic User-Agent" ("Mozilla/5.0" `isInfixOf` arguments)
                assertBool "curlrc disabled first" (take 1 (lines arguments) == ["--disable"])
                assertBool "redirect following disabled" (not ("--location" `isInfixOf` arguments))
                readFile (root </> "stdin") >>= (@?= "Cookie: session=deadbeef\n")
                writeFile (root </> "response") "404\ntext/plain"
                curlFetcherWith executablePath "https://adventofcode.com/2026/day/1/input" "deadbeef" destination >>= (@?= Unavailable)
                mapM_
                    ( \response -> do
                        writeFile (root </> "response") response
                        result <- curlFetcherWith executablePath "https://adventofcode.com/2026/day/1/input" "deadbeef" destination
                        case result of
                            DownloadFailed _ -> pure ()
                            _ -> assertFailure "HTTP failure/redirect/HTML was accepted"
                    )
                    ["301\ntext/plain", "403\ntext/plain", "429\ntext/plain", "200\ntext/html"]
                removeFile (root </> "args")
                mapM_
                    ( \(url, token) -> do
                        result <- curlFetcherWith executablePath url token destination
                        case result of
                            DownloadFailed _ -> pure ()
                            _ -> assertFailure "Unsafe request accepted"
                    )
                    [("https://example.invalid/input", "deadbeef"), ("https://adventofcode.com/2026/day/1/input", "deadbeef\nX-Extra: private")]
                doesFileExist (root </> "args") >>= (@?= False)
        ]

-- | Run a test in an isolated root with a standard future-year request.
sandbox :: (FilePath -> NewOptions -> IO ()) -> IO ()
sandbox action = withSystemTempDirectory "aoc-new" $ \root ->
    action root (NewOptions root 2026 1 "cookie.txt" False)

-- | The exact first-day unlock time in UTC, used without depending on the real clock.
released :: UTCTime
released = read "2026-12-01 05:00:00 UTC"

-- | Reject accidental network work in tests that should not issue a request.
neverFetch :: InputFetcher
neverFetch _ _ _ = assertFailure "Unexpected download attempt" >> pure (DownloadFailed "unexpected request")
