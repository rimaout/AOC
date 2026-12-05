import Data.List (group, sort, sortOn)
import Data.Ord (Down(..))
import IntegerList (readIntegers)

main :: IO ()
main = do
  numbers <- readIntegers "input.txt"
  print (top3Product numbers)

top3Product :: [Int] -> Int
top3Product = product . map head . take 3 . sortOn (Down . length) . group . sort
