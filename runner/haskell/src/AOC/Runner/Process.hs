-- | Subprocess isolation with monotonic deadlines and process-group cleanup.
module AOC.Runner.Process (ProcessResult (..), runProcessTimed, monotonicSeconds) where

import Control.Exception (IOException, bracket, catch)
import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Clock (getMonotonicTimeNSec)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Posix.Types (ProcessID)
import System.Process
import System.Timeout (timeout)

-- | Exit status (Nothing means deadline exceeded), captured output and elapsed seconds.
data ProcessResult = ProcessResult
    { processExit :: Maybe ExitCode
    , processOutput :: String
    , processElapsed :: Double
    }
    deriving (Eq, Show)

-- | Read monotonic wall-clock seconds; values are meaningful only as differences.
monotonicSeconds :: IO Double
monotonicSeconds = (/ 1000000000) . fromIntegral <$> getMonotonicTimeNSec

{- | Run a command with optional deadline, cwd and already-loaded stdin text.
Output goes to temporary files, avoiding full-pipe deadlocks. On timeout or
cancellation the entire process group is killed and the direct child reaped.
No shell is involved; arguments and paths are passed without interpolation.
-}
runProcessTimed :: Maybe Double -> FilePath -> FilePath -> [String] -> String -> IO ProcessResult
runProcessTimed limit directory command arguments input = withSystemTempDirectory "aoc-process" $ \tmp -> do
    let inputFile = tmp </> "stdin"
        outputFile = tmp </> "stdout"
        errorFile = tmp </> "stderr"
    BS.writeFile inputFile (T.encodeUtf8 (T.pack input))
    withFile inputFile ReadMode $ \stdinHandle ->
        withFile outputFile WriteMode $ \stdoutHandle ->
            withFile errorFile WriteMode $ \stderrHandle -> do
                start <- monotonicSeconds
                result <-
                    bracket
                        ( do
                            child@(_, _, _, handle) <-
                                createProcess
                                    (proc command arguments)
                                        { cwd = Just directory
                                        , std_in = UseHandle stdinHandle
                                        , std_out = UseHandle stdoutHandle
                                        , std_err = UseHandle stderrHandle
                                        , create_group = True
                                        }
                            pid <- getPid handle
                            pure (child, pid)
                        )
                        cleanup
                        ( \((_, _, _, handle), _) -> case limit of
                            Nothing -> Just <$> waitForProcess handle
                            Just seconds -> timeout (max 1 (ceiling (seconds * 1000000))) (waitForProcess handle)
                        )
                end <- monotonicSeconds
                out <- BS.readFile outputFile
                err <- BS.readFile errorFile
                pure (ProcessResult result (decode out ++ decode err) (end - start))
  where
    decode :: BS.ByteString -> String
    decode = T.unpack . T.decodeUtf8With lenientDecode
    cleanup :: ((Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle), Maybe ProcessID) -> IO ()
    cleanup ((_, _, _, handle), pid) = do
        -- Keep the original pid: descendants may remain even when the leader exits.
        case pid of
            Nothing -> pure ()
            Just group -> signalProcessGroup sigKILL group `catch` ignoreMissing
        void (waitForProcess handle)
    ignoreMissing :: IOException -> IO ()
    ignoreMissing _ = pure ()
