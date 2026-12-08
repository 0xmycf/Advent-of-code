-- | Cabal executable entry point.
module Main (main) where

import AOC.Runner.CLI (Command (..), readCommand)
import AOC.Runner.Engine (runRunner, runRunnerTests, runRunnerWithBenchmarks)
import AOC.Runner.Guide (guideText)
import AOC.Runner.New (newDay)
import Control.Exception (IOException, catch, displayException)
import Control.Monad (unless)
import System.Exit (die, exitFailure)

-- | Parse a command and use a failing exit code on errors.
main :: IO ()
main =
    (readCommand >>= executeCommand)
        `catch` (\problem -> die (displayException (problem :: IOException)))

-- | Dispatch the guide, new-day, puzzle and benchmark commands.
executeCommand :: Command -> IO ()
executeCommand Guide = putStr guideText
executeCommand (New options) = newDay options >>= flip unless exitFailure
executeCommand (Run options) = runRunner options >>= flip unless exitFailure
executeCommand (Test options) = runRunnerTests options >>= flip unless exitFailure
executeCommand (Bench options strict) = runRunnerWithBenchmarks strict options >>= flip unless exitFailure
