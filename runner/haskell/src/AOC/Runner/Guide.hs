{-# LANGUAGE TemplateHaskell #-}

-- | The user guide embedded at compile time, independent of the working directory.
module AOC.Runner.Guide (guideText) where

import Data.FileEmbed (embedStringFile, makeRelativeToProject)

-- | Complete Markdown guide; Cabal rebuilds this module when the source guide changes.
guideText :: String
guideText = $(makeRelativeToProject "README.md" >>= embedStringFile)
