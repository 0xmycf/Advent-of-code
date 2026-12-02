-- | Shared discovery, configuration and progress data, independent of any year.
module AOC.Runner.Types (
    Part (..),
    Selection (..),
    selectedParts,
    Source (..),
    Puzzle (..),
    puzzleKey,
    Options (..),
    Task (..),
    Status (..),
    Job (..),
    terminalStatus,
) where

-- | A puzzle part, ordered A before B.
data Part = A | B deriving (Eq, Ord, Show, Read)

-- | Optional year, day and part restrictions; absent fields match everything.
data Selection = Selection
    { selectYear :: Maybe Integer
    , selectDay :: Maybe Int
    , selectPart :: Maybe Part
    }
    deriving (Eq, Show)

-- | Return the requested parts, in presentation order.
selectedParts :: Selection -> [Part]
selectedParts selection = maybe [A, B] pure (selectPart selection)

-- | A standard Solution module or an opt-in, standalone historical program.
data Source = Standard FilePath | Legacy FilePath deriving (Eq, Show)

-- | One discovered puzzle and all local sources needed to compile its entry.
data Puzzle = Puzzle
    { puzzleYear :: Integer
    , puzzleDay :: Int
    , puzzleDirectory :: FilePath
    , puzzleSource :: Source
    , puzzleSources :: [FilePath]
    }
    deriving (Eq, Show)

-- | Numeric year/day ordering, independent of directory spelling.
puzzleKey :: Puzzle -> (Integer, Int)
puzzleKey puzzle = (puzzleYear puzzle, puzzleDay puzzle)

-- | Validated CLI settings; time limits are positive seconds, Nothing disables them.
data Options = Options
    { rootDirectory :: FilePath
    , selection :: Selection
    , runTimeout :: Maybe Double
    , buildTimeout :: Double
    , plainOutput :: Bool
    , allowLegacy :: Bool
    }
    deriving (Eq, Show)

-- | Parts/tests run concurrently; optional benchmarks form a separate serial phase.
data Task = PartTask Part | TestsTask | BenchmarksTask | LegacyTask | SetupTask deriving (Eq, Ord, Show)

{- | Job state with monotonic seconds. Finished stores start, elapsed, success and
output; Rejected stores a pre-execution failure without claiming a runtime.
-}
data Status = Waiting | Rejected String | Running Double | Finished Double Double Bool String
    deriving (Eq, Show)

-- | A task belonging to a puzzle, with its current observable state.
data Job = Job {jobPuzzle :: Puzzle, jobTask :: Task, jobStatus :: Status}
    deriving (Eq, Show)

-- | True exactly when the job has finished, successfully or otherwise.
terminalStatus :: Status -> Bool
terminalStatus (Rejected _) = True
terminalStatus (Finished _ _ _ _) = True
terminalStatus _ = False
