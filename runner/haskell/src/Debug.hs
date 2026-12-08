-- | Small debugging helpers retained from earlier years.
module Debug (joinTraceShow, ghciSol) where

import Control.Monad (join)
import Debug.Trace qualified

-- | Trace a shown value to stderr and return that same value.
joinTraceShow :: (Show a) => a -> a
joinTraceShow = join Debug.Trace.traceShow
{-# INLINABLE joinTraceShow #-}

-- | Read the given input path, apply a pure solver and print its shown result.
ghciSol :: (Show b) => FilePath -> (String -> b) -> IO ()
ghciSol fp hof = readFile fp >>= print . hof
