-- | Small debugging helpers retained from earlier years.
module Debug (js, ghciSol) where

import Control.Monad (join)
import Debug.Trace qualified

-- | Trace a shown value to stderr and return that same value.
js :: (Show a) => a -> a
js = join Debug.Trace.traceShow

-- | Read the given input path, apply a pure solver and print its shown result.
ghciSol :: (Show b) => FilePath -> (String -> b) -> IO ()
ghciSol fp hof = readFile fp >>= print . hof
