{-# LANGUAGE TemplateHaskell #-}

-- | Embed the Cabal language profile so installed runners need no source checkout.
module AOC.Runner.Language (languageOptions) where

import Data.FileEmbed (makeRelativeToProject)
import Language.Haskell.TH.Syntax (addDependentFile, lift, runIO)
import LanguageOptions (readLanguageOptions)

-- | GHC language/extension flags, shared with Cabal builds and the editor cradle.
languageOptions :: [String]
languageOptions = $(do
    path <- makeRelativeToProject "aoc-runner.cabal"
    addDependentFile path
    options <- runIO (readLanguageOptions path)
    lift options)
