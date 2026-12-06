import IntegerList (readIntegers)
import Data.List (group, sort, sortOn)
import Data.Ord (Down(..))

main :: IO ()
main = do
  numbers <- readIntegers "input.txt"
  print $ top3ProductV1 numbers
  print $ top3ProductV2 numbers
  print $ bot3ProductV1 numbers
  print $ bot3ProductV2 numbers

top3ProductV1 :: [Int] -> Int
top3ProductV1 = product . map fst  . take 3 . sortOn (Down . snd) . top

top3ProductV2 :: [Int] -> Int
top3ProductV2 = product . map head . take 3 . sortOn (Down . length) . group . sort

bot3ProductV1 :: [Int] -> Int
bot3ProductV1 = product . map fst  . take 3 . sortOn snd . top

bot3ProductV2 :: [Int] -> Int
bot3ProductV2 = product . map head . take 3 . sortOn length . group . sort

-- Counts occurrences of each distinct integer in the list.
-- Returns a list of (value, count) pairs.
top :: [Int] -> [(Int, Int)]
top nums = topAux (sort nums)
  where
    topAux :: [Int] -> [(Int, Int)]
    topAux []     = []
    topAux (n:ns) = acc : topAux rest
      where
        (acc, rest) = collect ns (n, 1)

        -- Counts consecutive matching values at the start of the sorted list.
        -- Returns the (value, count) pair and the remaining unconsumed elements.
        collect :: [Int] -> (Int, Int) -> ((Int, Int), [Int])
        collect []     (val, reps) = ((val, reps), [])
        collect (x:xs) (val, reps)
          | x == val  = collect xs (val, reps + 1)
          | otherwise = ((val, reps), x:xs)
