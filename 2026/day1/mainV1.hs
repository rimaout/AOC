import IntegerList (readIntegers)
import Data.List (sort, sortOn)
import Data.Ord (Down(..))

main :: IO ()
main = do
  numbers <- readIntegers "input.txt"
  print (product (best  (top numbers)))
  print (product (worse (top numbers)))

top :: [Int] -> [(Int, Int)]
top nums = topAux (sort nums)
  where
    topAux :: [Int] -> [(Int, Int)]
    topAux []     = []
    topAux (n:ns) = acc : topAux rest
      where
        (acc, rest) = collect ns (n, 1)

        collect :: [Int] -> (Int, Int) -> ((Int, Int), [Int])
        collect []     (val, reps) = ((val, reps), [])
        collect (x:xs) (val, reps)
          | x == val  = collect xs (val, reps + 1)
          | otherwise = ((val, reps), x:xs)

best :: [(Int, Int)] -> [Int]
best valReps = map fst (take 3 (sortOn (Down . snd) valReps))

worse :: [(Int, Int)] -> [Int]
worse valReps = map fst (take 3 (sortOn snd valReps))
