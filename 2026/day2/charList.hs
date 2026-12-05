module CharList (readChars) where

import Data.Char (isSpace)
import Control.Concurrent (readChan)

readChars :: FilePath -> IO [Char]
readChars path = do
    contents <- readFile path
    return (filter (not . isSpace) contents)
