{- | Hie-bios bridge: reuse Cabal's package environment for each independent day.
Uses only GHC-bundled libraries and never obtains dependencies from the network.
-}
module Main (main) where

import Control.Monad (filterM, unless)
import Data.List (isPrefixOf, sort)
import LanguageOptions (readLanguageOptions)
import System.Directory
import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (die)
import System.FilePath
import System.IO (hClose, hPutStr, openTempFile, readFile')
import System.Process (callProcess)

-- | Produce compiler flags for a source, or copy Cabal's temporary package environment.
main :: IO ()
main = do
    args <- getArgs
    case args of
        [_, "--environment", destination] -> saveEnvironment destination
        [root, source] -> canonicalizePath root >>= \absoluteRoot -> configure absoluteRoot source
        _ -> die "EditorCradle: expected ROOT SOURCE"

-- | Copy the active Cabal environment atomically, keeping its path stable across sessions.
saveEnvironment :: FilePath -> IO ()
saveEnvironment destination = do
    environment <- getEnv "GHC_ENVIRONMENT"
    content <- readFile' environment
    exists <- doesFileExist destination
    previous <- if exists then readFile' destination else pure ""
    unless (content == previous) $ do
        (temporary, handle) <- openTempFile (takeDirectory destination) "environment"
        hPutStr handle content
        hClose handle
        renameFile temporary destination

{- | Build the local library offline, capture its package environment, and emit day targets.
HIE_BIOS_OUTPUT receives one compiler argument per line; HIE_BIOS_DEPS tracks reloads.
-}
configure :: FilePath -> FilePath -> IO ()
configure root source = do
    absoluteSource <- canonicalizePath source
    setCurrentDirectory root
    let config = "--config-file=" ++ root </> "runner/haskell/cabal.config"
        cache = root </> "dist-newstyle/aoc-hls"
        environment = cache </> "environment"
        script = root </> "runner/haskell/tools/EditorCradle.hs"
        cabal arguments = callProcess "cabal" (config : arguments)
    createDirectoryIfMissing True cache
    -- Compile only our own local package; the repository-free config prevents downloads.
    cabal ["build", "lib:aoc-runner", "--offline", "-v0"]
    cabal ["exec", "--offline", "--", "runghc", "-package=Cabal-syntax", "-i" ++ root </> "runner/haskell/tools", script, root, "--environment", environment]
    directory <- componentDirectory root absoluteSource
    sources <- haskellFiles (directory == root </> "runner/haskell/src") directory
    aliases <- mainAlias root cache directory sources
    language <- readLanguageOptions (root </> "runner/haskell/aoc-runner.cabal")
    let localLibrary = directory == root </> "runner/haskell/src"
        flags = language ++ ["-i", "-i" ++ directory, "-i" ++ root </> "runner/haskell/tools", "-i" ++ aliases, "-package-env", environment]
    output <- getEnv "HIE_BIOS_OUTPUT"
    writeFile output (unlines (flags ++ (if localLibrary then ["-hide-package", "aoc-runner"] else ["-package", "aoc-runner"]) ++ sources))
    dependencies <- lookupEnv "HIE_BIOS_DEPS"
    librarySources <- haskellFiles True (root </> "runner/haskell/src")
    let tracked = [root </> "cabal.project", root </> "cabal.project.local", root </> "runner/haskell/cabal.config", root </> "runner/haskell/aoc-runner.cabal", root </> "runner/haskell/README.md", root </> "runner/haskell/templates/Solution.hs", root </> "runner/haskell/hie-bios", root </> "runner/haskell/tools/LanguageOptions.hs", script] ++ librarySources ++ sources
    maybe (pure ()) (\path -> writeFile path (unlines tracked)) dependencies

{- | Select the runner component or nearest Solution.hs directory, isolating module names.
Future numeric year/day directories require no registration in a Cabal file or YAML.
-}
componentDirectory :: FilePath -> FilePath -> IO FilePath
componentDirectory root source
    | within (root </> "runner/haskell/src") source = pure (root </> "runner/haskell/src")
    | otherwise = findSolution (takeDirectory source)
  where
    findSolution :: FilePath -> IO FilePath
    findSolution directory = do
        found <- doesFileExist (directory </> "Solution.hs")
        if found
            then pure directory
            else
                if directory == root || takeDirectory directory == directory
                    then pure (takeDirectory source)
                    else findSolution (takeDirectory directory)

-- | Test directory ancestry using path components, so similarly prefixed paths stay distinct.
within :: FilePath -> FilePath -> Bool
within directory path = splitDirectories directory `isPrefixOf` splitDirectories path

-- | List sorted Haskell source targets, descending into library module directories if requested.
haskellFiles :: Bool -> FilePath -> IO [FilePath]
haskellFiles recursive directory = do
    paths <- map (directory </>) . sort <$> listDirectory directory
    files <- filterM doesFileExist paths
    nested <- if recursive then filterM doesDirectoryExist paths >>= mapM (haskellFiles True) else pure []
    pure (filter ((== ".hs") . takeExtension) files ++ concat nested)

{- | Give historical module Main sources their conventional filename for GHC imports.
Aliases stay in the ignored build tree and point to the original editable source.
-}
mainAlias :: FilePath -> FilePath -> FilePath -> [FilePath] -> IO FilePath
mainAlias root cache directory sources = do
    let aliases = cache </> "aliases" </> makeRelative root directory
        alias = aliases </> "Main.hs"
    createDirectoryIfMissing True aliases
    mains <- filterM declaresMain sources
    case mains of
        [source] -> do
            exists <- doesFileExist alias
            target <- if exists then canonicalizePath alias else pure ""
            unless (target == source) $ do
                (temporary, handle) <- openTempFile aliases "main-alias"
                hClose handle
                removeFile temporary
                createFileLink source temporary
                renameFile temporary alias
        [] -> pure ()
        _ -> die ("Multiple Main modules in editor component: " ++ directory)
    pure aliases
  where
    declaresMain :: FilePath -> IO Bool
    declaresMain path = any ((== ["module", "Main"]) . take 2 . words) . lines <$> readFile' path
