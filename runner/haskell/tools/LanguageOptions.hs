-- | Read the solution language profile using Cabal's own manifest parser.
module LanguageOptions (readLanguageOptions) where

import Data.ByteString qualified as BS
import Distribution.PackageDescription (condLibrary, defaultExtensions, defaultLanguage, libBuildInfo)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Pretty (prettyShow)
import Distribution.Types.CondTree (condTreeData)

{- | Read a Cabal manifest and return the library's language and extension GHC flags.
Common stanzas are resolved by Cabal; malformed files or missing libraries fail clearly.
-}
readLanguageOptions :: FilePath -> IO [String]
readLanguageOptions path = do
    contents <- BS.readFile path
    case parseGenericPackageDescriptionMaybe contents >>= condLibrary of
        Nothing -> ioError (userError ("Cannot read library language options from " ++ path))
        Just library -> do
            let build = libBuildInfo (condTreeData library)
                language = maybe [] (pure . ("-X" ++) . prettyShow) (defaultLanguage build)
                extensions = map (("-X" ++) . prettyShow) (defaultExtensions build)
            pure (language ++ extensions)
