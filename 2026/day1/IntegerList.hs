module IntegerList (readIntegers) where

import Text.Read (readMaybe)

-- Read whitespace-separated integers from a file.
-- Use in a do block: numbers <- readIntegers "numbers.txt"
readIntegers :: FilePath -> IO [Int]
readIntegers filePath = do
  contents <- readFile filePath
  case parseIntegers contents of
    Left message -> ioError (userError message)
    Right numbers -> pure numbers

parseIntegers :: String -> Either String [Int]
parseIntegers contents = traverse parseToken (zip [1 :: Int ..] (words contents))
  where
    parseToken (position, token) =
      case readMaybe token of
        Just number -> Right number
        Nothing -> Left ("Expected an integer at item " ++ show position ++ ", but found " ++ show token)

