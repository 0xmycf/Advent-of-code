-- | Deterministic discovery and strict input preflight, without executing sources.
module AOC.Runner.Discovery (discover, loadInput, inputCandidates, puzzleDayDirectory) where

import AOC.Runner.Types
import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.Char (isDigit, toLower)
import Data.List (groupBy, nub, sort, sortOn, stripPrefix)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.Directory
import System.FilePath
import Text.Read (readMaybe)

{- | Find numeric years and day01..day25 directories, optionally one language deep.
Solution.hs is the standard entry. Other Haskell sources are legacy candidates.
Multiple entries for the same day are rejected rather than silently choosing one.
-}
discover :: FilePath -> Selection -> IO [Puzzle]
discover root chosen = do
    years <- directories root
    puzzles <- forM years $ \yearName -> case decimal yearName of
        Just year | matches (selectYear chosen) year -> do
            days <- directories (root </> yearName)
            fmap concat $ forM days $ \dayName -> case dayNumber dayName of
                Just day | day >= 1 && day <= 25 && matches (selectDay chosen) day -> do
                    let directory = root </> yearName </> dayName
                    nested <- directories directory
                    let locations = directory : map (directory </>) nested
                    standards <- filterM (doesFileExist . (</> "Solution.hs")) locations
                    candidates <- fmap concat $ mapM (entries year day) (if null standards then locations else standards)
                    case candidates of
                        [] -> pure []
                        [puzzle] -> pure [puzzle]
                        _ -> ioError (userError ("Ambiguous Haskell entries for " ++ directory ++ ": " ++ show (map puzzleDirectory candidates)))
                _ -> pure []
        _ -> pure []
    let ordered = sortOn puzzleKey (concat puzzles)
        duplicates = filter ((> 1) . length) (groupBy (\a b -> puzzleKey a == puzzleKey b) ordered)
    if null duplicates then pure ordered else ioError (userError "Duplicate numeric year/day identities; use one directory per puzzle")

-- | List immediate directories in stable order; filesystem failures are reported.
directories :: FilePath -> IO [FilePath]
directories directory = sort <$> (listDirectory directory >>= filterM (doesDirectoryExist . (directory </>)))

-- | Parse a nonempty decimal name without accepting signs or surrounding whitespace.
decimal :: (Read a) => String -> Maybe a
decimal name
    | not (null name) && all isDigit name = readMaybe name
    | otherwise = Nothing

-- | Test an optional equality restriction against a discovered value.
matches :: (Eq a) => Maybe a -> a -> Bool
matches wanted actual = maybe True (== actual) wanted

-- | Identify one compilation entry and its helper sources in a source directory.
entries :: Integer -> Int -> FilePath -> IO [Puzzle]
entries year day directory = do
    names <- sort . filter ((== ".hs") . takeExtension) <$> listDirectory directory
    sources <- filterM doesFileExist (map (directory </>) names)
    let standard = directory </> "Solution.hs"
        mains = filter ((`elem` ["main.hs", "day" ++ pad day ++ ".hs"]) . map toLower . takeFileName) sources
        make source = [Puzzle year day directory source sources]
        ambiguous = ioError (userError ("Ambiguous standalone Haskell entries in " ++ directory ++ "; add Solution.hs"))
    if standard `elem` sources
        then pure (make (Standard standard))
        else case mains of
            [entry] -> pure (make (Legacy entry))
            [] -> case sources of
                [entry] -> pure (make (Legacy entry))
                [] -> pure []
                _ -> ambiguous
            _ -> ambiguous

-- | Render a day number with at least two digits for historical input names.
pad :: Int -> String
pad n = (if n < 10 then "0" else "") ++ show n

{- | Ordered input locations: source-local, day-local, then year/input/dayNN.txt.
Existing sample/test files are deliberately never used as real puzzle inputs.
-}
inputCandidates :: FilePath -> Puzzle -> [FilePath]
inputCandidates _root puzzle =
    nub
        [ puzzleDirectory puzzle </> "input.txt"
        , dayDirectory </> "input.txt"
        , takeDirectory dayDirectory </> "input" </> ("day" ++ pad (puzzleDay puzzle) ++ ".txt")
        ]
  where
    dayDirectory = puzzleDayDirectory puzzle

-- | Locate a puzzle's day directory, with or without a language subdirectory.
puzzleDayDirectory :: Puzzle -> FilePath
puzzleDayDirectory puzzle =
    if dayNumber (takeFileName (puzzleDirectory puzzle)) == Just (puzzleDay puzzle)
        then puzzleDirectory puzzle
        else takeDirectory (puzzleDirectory puzzle)

{- | Read and force the first existing input before any build/run jobs are started.
Missing files and read errors are returned as diagnostics, never empty inputs.
-}
loadInput :: FilePath -> Puzzle -> IO (Either String String)
loadInput root puzzle = do
    let candidates = inputCandidates root puzzle
    found <- filterM doesFileExist candidates
    case found of
        [] -> pure (Left ("Missing input; tried " ++ show candidates))
        path : _ -> do
            result <- try (T.readFile path) :: IO (Either IOException T.Text)
            pure $ either (Left . show) (Right . T.unpack) result

-- | Accept dayNN or a plain numeric day directory; bounds are checked by discovery.
dayNumber :: String -> Maybe Int
dayNumber name = decimal (maybe name id (stripPrefix "day" name))
