-- | Validated command-line parsing for the year-independent runner.
module AOC.Runner.CLI (Command (..), commandParser, readCommand, optionsParser, readOptions) where

import AOC.Runner.New (NewOptions (..))
import AOC.Runner.Types
import Options.Applicative
import Text.Read (readMaybe)

-- | Print the guide, scaffold a day, run puzzles/tests or request benchmarks.
data Command = Guide | New NewOptions | Run Options | Test Options | Bench Options Bool deriving (Eq, Show)

-- | Parse guide/new/test/bench commands or the flag-only puzzle invocation.
commandParser :: Parser Command
commandParser =
    hsubparser
        ( command "guide" (info (pure Guide <**> helper) (progDesc "Print the complete runner guide"))
            <> command "new" (info ((New <$> newOptionsParser) <**> helper) (progDesc "Create a Haskell day and download its available input"))
            <> command "bench" (info ((Bench <$> optionsParser <*> switch (long "strict" <> help "Skip benchmarks when compilation or tests fail (default: warn)")) <**> helper) (progDesc "Run registered tests (not parts), then registered benchmarks sequentially"))
            <> command "test" (info ((Test <$> optionsParser) <**> helper) (progDesc "Run only registered puzzle tests; never read or download puzzle inputs"))
        )
        <|> (Run <$> optionsParser)

-- | Read a user command and handle usage errors/help before doing any work.
readCommand :: IO Command
readCommand = execParser (info (commandParser <**> helper) (fullDesc <> progDesc "Run, scaffold and test Haskell Advent of Code solutions"))

-- | Parse CLI flags, defaults and help; invalid values are rejected before I/O.
readOptions :: IO Options
readOptions = execParser (info (optionsParser <**> helper) (fullDesc <> progDesc "Run Haskell Advent of Code parts and their tests in parallel"))

-- | Reusable options parser; absent filters select all years, days and parts.
optionsParser :: Parser Options
optionsParser =
    Options
        <$> strOption (long "root" <> value "." <> metavar "DIR" <> help "Puzzle repository root")
        <*> ( Selection
                <$> optional (option (eitherReader (boundedNumber 1 999999999)) (long "year" <> metavar "YEAR"))
                <*> optional (option (eitherReader (boundedNumber 1 25)) (long "day" <> metavar "DAY"))
                <*> optional (option (eitherReader parsePart) (long "part" <> metavar "a|b"))
            )
        <*> option (eitherReader deadline) (long "timeout" <> value (Just 60) <> metavar "SECONDS|none" <> help "Per-part and per-test-suite limit (default: 60s)")
        <*> option (eitherReader positiveSeconds) (long "build-timeout" <> value 120 <> metavar "SECONDS" <> help "Per-puzzle compilation limit (default: 120s)")
        <*> switch (long "plain" <> help "Disable live redraw and ANSI colours")
        <*> switch (long "legacy" <> help "Allow standalone Main programs; combined output only")

-- | Read an inclusive integer range, returning a useful diagnostic on failure.
boundedNumber :: (Read a, Integral a) => a -> a -> String -> Either String a
boundedNumber low high input = case readMaybe input of
    Just number | number >= low && number <= high -> Right number
    _ -> Left ("Expected an integer from " ++ show (toInteger low) ++ " to " ++ show (toInteger high))

-- | Accept a positive finite duration small enough for the platform timer.
positiveSeconds :: String -> Either String Double
positiveSeconds input = case readMaybe input of
    Just number | number > 0 && number <= 86400 -> Right number
    _ -> Left "Expected positive seconds, at most 86400"

-- | Parse the optional deadline override; @none@ explicitly disables the limit.
deadline :: String -> Either String (Maybe Double)
deadline "none" = Right Nothing
deadline input = Just <$> positiveSeconds input

-- | Decode the user-facing names of the two puzzle parts.
parsePart :: String -> Either String Part
parsePart "a" = Right A
parsePart "b" = Right B
parsePart _ = Left "Expected part a or b"

-- | Parse a selected AoC day; file paths are relative to the chosen repository root.
newOptionsParser :: Parser NewOptions
newOptionsParser =
    NewOptions
        <$> strOption (long "root" <> value "." <> metavar "DIR" <> help "Puzzle repository root")
        <*> option (eitherReader (boundedNumber 2015 999999999)) (long "year" <> metavar "YEAR")
        <*> option (eitherReader (boundedNumber 1 25)) (long "day" <> metavar "DAY")
        <*> strOption (long "cookie-file" <> value "cookie.txt" <> metavar "FILE" <> help "Root-relative session-token file; sent only to adventofcode.com")
        <*> switch (long "no-input" <> help "Create the scaffold without reading credentials or downloading input")
