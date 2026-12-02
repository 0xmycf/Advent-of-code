{-# LANGUAGE TemplateHaskell #-}

-- | Create day-local Haskell solutions and fetch one authenticated, released input.
module AOC.Runner.New (
    NewOptions (..),
    DownloadResult (..),
    InputFetcher,
    newDay,
    newDayWith,
    curlFetcherWith,
) where

import AOC.Runner.Discovery (discover, inputCandidates, puzzleDayDirectory)
import AOC.Runner.Types
import Control.Exception (IOException, catch, displayException)
import Control.Monad (filterM, unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isHexDigit, isSpace, toLower)
import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import Data.List (isInfixOf, isPrefixOf, nub, stripPrefix)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Time (UTCTime (..), fromGregorian, getCurrentTime, secondsToDiffTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, takeDirectory, (</>))
import System.IO (hClose, hPutStr, hPutStrLn, stderr)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.IO.Temp (withTempFile)
import System.Posix.Files (createLink, createSymbolicLink, getSymbolicLinkStatus)
import System.Process (proc, readCreateProcessWithExitCode)
import Text.Printf (printf)

-- | A selected day, repository root, root-relative cookie path and offline switch.
data NewOptions = NewOptions
    { newRoot :: FilePath
    , newYear :: Integer
    , newDayNumber :: Int
    , cookieFile :: FilePath
    , noInput :: Bool
    }
    deriving (Eq, Show)

-- | A transport outcome; failed bodies are never installed as puzzle inputs.
data DownloadResult = Downloaded | Unavailable | DownloadFailed String
    deriving (Eq, Show)

{- | Fetch URL, session token and temporary destination. Keep tokens out of diagnostics.
Downloaded means HTTP success; the caller still validates and atomically installs the body.
-}
type InputFetcher = String -> String -> FilePath -> IO DownloadResult

{- | Create a scaffold and, unless disabled/cached/unreleased, fetch the selected input.
Returns False for setup/authentication/transport errors; existing work is preserved.
-}
newDay :: NewOptions -> IO Bool
newDay options = getCurrentTime >>= \now -> newDayWith now (curlFetcherWith "curl") options

-- | Inject the clock and transport for deterministic tests without real credentials/network.
newDayWith :: UTCTime -> InputFetcher -> NewOptions -> IO Bool
newDayWith now fetch options = action `catch` reportIO
  where
    action :: IO Bool
    action
        | newYear options < 2015 || newDayNumber options < 1 || newDayNumber options > 25 =
            failure "Expected an Advent of Code year >= 2015 and a day from 1 to 25."
        | otherwise = do
            root <- makeAbsolute (newRoot options)
            createDirectoryIfMissing True root
            found <- discover root (Selection (Just (newYear options)) (Just (newDayNumber options)) Nothing)
            case found of
                [puzzle]
                    | Legacy _ <- puzzleSource puzzle ->
                        failure "Existing standalone Haskell solution found; add its Solution.hs adapter rather than creating a second entry."
                _ -> do
                    let dayDirectory = root </> show (newYear options) </> printf "day%02d" (newDayNumber options)
                        destination = dayDirectory </> "haskell/Solution.hs"
                    createYearMakefile root (newYear options)
                    puzzle <- case found of
                        existing : _ -> do
                            putStrLn ("Keeping existing solution: " ++ sourcePath existing)
                            pure existing
                        [] -> do
                            created <- createScaffold destination (renderTemplate (newYear options) (newDayNumber options))
                            putStrLn ((if created then "Created solution: " else "Keeping existing solution: ") ++ destination)
                            pure (Puzzle (newYear options) (newDayNumber options) (takeDirectory destination) (Standard destination) [destination])
                    linkTestInput puzzle
                    if noInput options
                        then putStrLn "Input download disabled (--no-input)." >> pure True
                        else prepareInput now fetch root options puzzle
    reportIO :: IOException -> IO Bool
    reportIO problem = failure ("New-day setup failed: " ++ displayException problem)

-- | Read the file path stored in either kind of discovered Haskell source.
sourcePath :: Puzzle -> FilePath
sourcePath puzzle = case puzzleSource puzzle of
    Standard path -> path
    Legacy path -> path

-- | Create a complete scaffold without replacing an existing file, even during a race.
createScaffold :: FilePath -> String -> IO Bool
createScaffold destination content = do
    createDirectoryIfMissing True (takeDirectory destination)
    withTempFile (takeDirectory destination) ".aoc-solution" $ \temporary handle -> do
        hPutStr handle content
        hClose handle
        installIfAbsent temporary destination

{- | Add year-local shortcuts when the puzzle root supplies a shared Makefile.
Standalone puzzle roots need no wrapper; existing user Makefiles are preserved.
-}
createYearMakefile :: FilePath -> Integer -> IO ()
createYearMakefile root year = do
    shared <- doesFileExist (root </> "Makefile")
    when shared $ do
        _ <- createScaffold (root </> show year </> "Makefile") yearMakefileTemplate
        pure ()

{- | Link an existing same-day sample to source-local input.test.txt, using a relative target.
Prefer source-local test.txt, then day-local input.test.txt/test.txt, then
year/input/dayNN.test.txt. Existing entries, including dangling links, are preserved.
Missing samples create no placeholder; sample contents and real inputs are never read.
-}
linkTestInput :: Puzzle -> IO ()
linkTestInput puzzle = do
    let source = puzzleDirectory puzzle
        destination = source </> "input.test.txt"
        parent = if source == puzzleDayDirectory puzzle then "." else ".."
        candidates = nub $ filter ((/= "input.test.txt") . normalise)
            [ "test.txt"
            , parent </> "input.test.txt"
            , parent </> "test.txt"
            , parent </> ".." </> "input" </> printf "day%02d.test.txt" (puzzleDay puzzle)
            ]
    occupied <- (True <$ getSymbolicLinkStatus destination) `catch` missingEntry
    unless occupied $ do
        found <- filterM (doesFileExist . (source </>)) candidates
        case found of
            [] -> pure ()
            relative : _ ->
                (createSymbolicLink relative destination >> putStrLn ("Linked test input: " ++ destination ++ " -> " ++ relative))
                    `catch` preserveConcurrentEntry
  where
    -- Distinguish an absent entry from inaccessible paths without following symlinks.
    missingEntry :: IOException -> IO Bool
    missingEntry problem
        | isDoesNotExistError problem = pure False
        | otherwise = ioError problem
    -- Symlink creation is atomic: a concurrently created file/link wins unchanged.
    preserveConcurrentEntry :: IOException -> IO ()
    preserveConcurrentEntry problem
        | isAlreadyExistsError problem = pure ()
        | otherwise = ioError problem

-- | Reuse any supported cached input; check release time before reading credentials.
prepareInput :: UTCTime -> InputFetcher -> FilePath -> NewOptions -> Puzzle -> IO Bool
prepareInput now fetch root options puzzle = do
    cached <- filterM doesFileExist (inputCandidates root puzzle)
    case cached of
        path : _ -> putStrLn ("Keeping existing input: " ++ path) >> pure True
        []
            | now < unlockTime (newYear options) (newDayNumber options) ->
                putStrLn ("Input is not released yet (unlocks " ++ show (unlockTime (newYear options) (newDayNumber options)) ++ "). Run the same command again later.") >> pure True
        [] -> do
            credential <- readSession (root </> cookieFile options)
            case credential of
                Left problem -> failure problem
                Right token -> do
                    destination <- case reverse (inputCandidates root puzzle) of
                        path : _ -> pure path
                        [] -> ioError (userError "No supported input destination for this puzzle")
                    let url = "https://adventofcode.com/" ++ show (newYear options) ++ "/day/" ++ show (newDayNumber options) ++ "/input"
                    createDirectoryIfMissing True (takeDirectory destination)
                    withTempFile (takeDirectory destination) ".aoc-input" $ \temporary handle -> do
                        hClose handle
                        putStrLn ("Downloading input from " ++ url ++ " using session authentication.")
                        result <- fetch url token temporary
                        case result of
                            Unavailable -> putStrLn "Input is not available (HTTP 404); solution kept. Run the same command later to retry." >> pure True
                            DownloadFailed problem -> failure problem
                            Downloaded -> do
                                body <- BS.readFile temporary
                                if BS.null body || looksLikeHtml body
                                    then failure "The server returned an empty input or HTML; no input file was created."
                                    else do
                                        created <- installIfAbsent temporary destination
                                        putStrLn ((if created then "Downloaded input: " else "Keeping input created during download: ") ++ destination)
                                        pure True

-- | AoC releases day N on December N at midnight EST (05:00 UTC).
unlockTime :: Integer -> Int -> UTCTime
unlockTime year day = UTCTime (fromGregorian year 12 day) (secondsToDiffTime (5 * 60 * 60))

{- | Read a raw hexadecimal session token, optionally prefixed by session=.
Reject extra cookies, header injection and non-token data without echoing their contents.
-}
readSession :: FilePath -> IO (Either String String)
readSession path = do
    exists <- doesFileExist path
    if not exists
        then pure (Left ("Missing session cookie file: " ++ path ++ ". Create it with only your session token, or use --no-input."))
        else do
            text <- T.unpack <$> T.readFile path
            let value = trim text
                token = maybe value id (stripPrefix "session=" value)
            pure $
                if validToken token
                    then Right token
                    else Left "Invalid session cookie: provide only the hexadecimal token, optionally prefixed by session=. No request was sent."

-- | Accept only a nonempty ASCII hexadecimal token, without additional headers or cookies.
validToken :: String -> Bool
validToken token = not (null token) && all (\c -> c < '\128' && isHexDigit c) token

-- | Trim surrounding whitespace without allowing embedded header lines.
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Reject common HTML login/error pages even if a server labels them as plain text.
looksLikeHtml :: BS.ByteString -> Bool
looksLikeHtml bytes = any (`isPrefixOf` prefix) ["<!doctype html", "<html"]
  where
    prefix = map toLower (dropWhile isSpace (BSC.unpack (BS.take 512 bytes)))

{- | Install a verified same-filesystem temporary file atomically without replacement.
Hard-link creation fails if the destination already exists; cleanup removes only the temp name.
-}
installIfAbsent :: FilePath -> FilePath -> IO Bool
installIfAbsent temporary destination = (createLink temporary destination >> pure True) `catch` existing
  where
    existing :: IOException -> IO Bool
    existing problem
        | isAlreadyExistsError problem = do
            regular <- doesFileExist destination
            if regular then pure False else ioError problem
        | otherwise = ioError problem

{- | Use curl for HTTPS only, bounded to 30 seconds, with no redirects or curlrc settings.
Credentials travel on stdin as a header, never in argv; error bodies/stderr are not logged.
The executable parameter is a test seam; the CLI always uses curl from PATH.
-}
curlFetcherWith :: FilePath -> InputFetcher
curlFetcherWith executablePath url token destination
    | not ("https://adventofcode.com/" `isPrefixOf` url) = pure (DownloadFailed "Refusing to send a session token outside https://adventofcode.com/.")
    | not (validToken token) = pure (DownloadFailed "Invalid session token; no request was sent.")
    | otherwise = action `catch` unavailableCurl
  where
    action :: IO DownloadResult
    action = do
        (code, metadata, _) <-
            readCreateProcessWithExitCode
                ( proc
                    executablePath
                    [ "--disable"
                    , "--silent"
                    , "--show-error"
                    , "--proto"
                    , "=https"
                    , "--connect-timeout"
                    , "10"
                    , "--max-time"
                    , "30"
                    , "--user-agent"
                    , "Mozilla/5.0"
                    , "--header"
                    , "@-"
                    , "--output"
                    , destination
                    , "--write-out"
                    , "%{http_code}\n%{content_type}"
                    , url
                    ]
                )
                ("Cookie: session=" ++ token ++ "\n")
        pure $ case (code, lines metadata) of
            (ExitFailure number, _) -> DownloadFailed ("Input download failed: curl exited with status " ++ show number ++ "; no input was installed.")
            (ExitSuccess, "200" : contentType : _)
                | "html" `isInfixOf` map toLower contentType -> DownloadFailed "Input download returned HTML; check your session cookie."
                | otherwise -> Downloaded
            (ExitSuccess, ["200"]) -> Downloaded
            (ExitSuccess, "404" : _) -> Unavailable
            (ExitSuccess, status : _) -> DownloadFailed ("Input download rejected (HTTP " ++ status ++ "); check your session cookie or retry later. No input was installed.")
            _ -> DownloadFailed "Input download returned invalid HTTP metadata; no input was installed."
    unavailableCurl :: IOException -> IO DownloadResult
    unavailableCurl _ = pure (DownloadFailed "Could not run curl; ensure it is installed and on PATH.")

-- | Print a non-secret diagnostic and return the command's failing result.
failure :: String -> IO Bool
failure message = hPutStrLn stderr message >> pure False

-- | Embed the scaffold in the binary, so creating days does not require the runner checkout.
scaffoldTemplate :: String
scaffoldTemplate = $(makeRelativeToProject "templates/Solution.hs" >>= embedStringFile)

-- | Embed the year wrapper so future years need no manual Makefile setup.
yearMakefileTemplate :: String
yearMakefileTemplate = $(makeRelativeToProject "templates/YearMakefile" >>= embedStringFile)

-- | Fill in the selected year/day while preserving a framework-independent solution contract.
renderTemplate :: Integer -> Int -> String
renderTemplate year day =
    T.unpack
        ( T.replace
            (T.pack "__DAY__")
            (T.pack (printf "%02d" day))
            (T.replace (T.pack "__YEAR__") (T.pack (show year)) (T.pack scaffoldTemplate))
        )
