-- | Cabal executable entry point.
module Main (main) where

import AOC.Runner.CLI (readOptions)
import AOC.Runner.Engine (runRunner)
import Control.Exception (IOException, catch, displayException)
import Control.Monad (unless)
import System.Exit (die, exitFailure)

-- | Parse puzzle filters, run selected parts/tests and fail on any unsuccessful job.
main :: IO ()
main =
    (readOptions >>= runRunner >>= flip unless exitFailure)
        `catch` (\problem -> die (displayException (problem :: IOException)))
