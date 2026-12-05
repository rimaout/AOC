import Data.List (group, sort, sortOn)
import Data.Ord (Down(..))
import IntegerList (readIntegers)

main :: IO ()
main = do
  numbers <- readIntegers "input.txt"
  print (top3Product numbers)
  print (bot3Product numbers)

top3Product :: [Int] -> Int
top3Product = product . map head . take 3 . sortOn (Down . length) . group . sort

bot3Product :: [Int] -> Int
bot3Product = product . map head . take 3 . sortOn length . group . sort
