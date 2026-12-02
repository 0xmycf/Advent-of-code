-- | Pure, stable progress rendering shared by interactive and redirected output.
module AOC.Runner.Display (formatDuration, durationText, renderProgress) where

import AOC.Runner.Types
import Data.List (groupBy, sortOn)
import Numeric (showFFloat)
import Text.Printf (printf)

-- | Format nonnegative seconds using microseconds, milliseconds, seconds or minutes.
formatDuration :: Double -> String
formatDuration seconds
    | seconds < 0.001 = show (round (seconds * 1000000) :: Integer) ++ "us"
    | seconds < 1 = show (round (seconds * 1000) :: Integer) ++ "ms"
    | seconds < 60 = showFFloat (Just 2) seconds "s"
    | otherwise = printf "%dm %.2fs" (floor (seconds / 60) :: Integer) (seconds - fromIntegral (floor (seconds / 60) :: Integer) * 60)

-- | Colour elapsed times strictly above 15 seconds red when ANSI is enabled.
durationText :: Bool -> Double -> String
durationText colour seconds =
    if colour && seconds > 15
        then "\ESC[31m" ++ formatDuration seconds ++ "\ESC[0m"
        else formatDuration seconds

{- | Render all jobs in numeric year/day order with completion and running counts.
Each puzzle retains its place as its parts and tests transition to final output.
-}
renderProgress :: Bool -> Double -> [Job] -> String
renderProgress colour now jobs =
    unlines $
        [show completed ++ "/" ++ show total ++ " puzzles finished; " ++ show (total - completed) ++ " remaining; " ++ show running ++ " jobs running"]
            ++ concatMap renderPuzzle groups
  where
    groups = groupBy (\a b -> puzzleKey (jobPuzzle a) == puzzleKey (jobPuzzle b)) (sortOn (\job -> (puzzleKey (jobPuzzle job), jobTask job)) jobs)
    total = length groups
    completed = length (filter (all (terminalStatus . jobStatus)) groups)
    running = length [() | Job _ _ (Running _) <- jobs]
    renderPuzzle :: [Job] -> [String]
    renderPuzzle [] = []
    renderPuzzle group@(first : _) =
        let puzzle = jobPuzzle first
            parts = [elapsed | Job _ (PartTask _) (Finished _ elapsed _ _) <- group]
            partStarts = [start | Job _ (PartTask _) (Finished start _ _ _) <- group]
            partEnds = [start + elapsed | Job _ (PartTask _) (Finished start elapsed _ _) <- group]
            allParts = [state | Job _ (PartTask _) state <- group]
            combined =
                if null parts || null allParts || not (all terminalStatus allParts)
                    then []
                    else
                        ["Parts total: " ++ durationText colour (sum parts) ++ "; wall: " ++ durationText colour (maximum partEnds - minimum partStarts)]
         in ["", printf "== %d -- Day %02d ==" (puzzleYear puzzle) (puzzleDay puzzle)] ++ map renderJob group ++ combined
    renderJob :: Job -> String
    renderJob (Job _ task state) =
        label task ++ case state of
            Waiting -> "waiting"
            Rejected reason -> "FAILED: " ++ clean reason
            Running start -> "running [" ++ durationText colour (now - start) ++ "]"
            Finished _ elapsed ok output -> (if ok then "" else "FAILED: ") ++ clean output ++ " [took " ++ durationText colour elapsed ++ "]"
    label :: Task -> String
    label (PartTask A) = "Part A: "
    label (PartTask B) = "Part B: "
    label TestsTask = "Tests: "
    label BenchmarksTask = "Benchmarks: "
    label SetupTask = "Setup: "
    label LegacyTask = "Legacy (combined): "

{- | Escape control characters in child output while preserving multiline answers.
This prevents solution diagnostics from injecting terminal control sequences.
-}
clean :: String -> String
clean = concatMap (\c -> if c == '\n' then "\n  " else if c >= ' ' && c /= '\DEL' then [c] else "?") . reverse . dropWhile (`elem` ("\n\r" :: String)) . reverse
