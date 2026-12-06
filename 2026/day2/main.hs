import CharList (readChars)
import Data.List (sortBy, elemIndex)

main :: IO ()
main = do
    program <- readChars "input.txt" -- the robot's input program
    print $ robot program track
    print $ robot (rearrange program) track

-- Infinite repeating waypoint track (`roygbv`).
-- Starts at 'o' because the robot is already standing on the first 'r'.
track :: [Char]
track = "oygbvr" ++ track -- Apparently I could have used: cycle "oygbvr"

-- Follows the program along the track and returns the total distance traveled.
robot :: [Char] -> [Char] -> Int
robot program track = robotAux program track 0
  where
    robotAux :: [Char] -> [Char] -> Int -> Int
    robotAux  [ ]   track totalDist = totalDist
    robotAux (w:ws) track totalDist = robotAux ws remainingTrack (totalDist + dist)
      where
        (remainingTrack, dist) = walkTo w track

-- Walks along the track until `target` is reached.
-- Returns a tuple with the remaining track and the distance walked (number of consumed chars).
walkTo :: Char -> [Char] -> ([Char], Int)
walkTo target track = walkToAux target track 0
  where
    walkToAux :: Char -> [Char] -> Int -> ([Char], Int)
    walkToAux target  [ ]   dist = ([], dist)
    walkToAux target (x:xs) dist
      | x == target = (xs, dist + 1)
      | otherwise = walkToAux target xs (dist + 1)


-- Rearranges the program to maximize total distance traveled.
-- Sorts waypoints in reverse track order (`rvbgyo`) so each step moves as far as possible.
rearrange :: [Char] -> [Char]
rearrange program = sortBy distComparator program
  where
    distComparator :: Char -> Char -> Ordering
    distComparator a b = compare (getDist a) (getDist b)

    getDist :: Char -> Maybe Int
    getDist a = elemIndex a (reverse "oygbvr")

  -- Apparently I could have used: rearrange = sortOn (`elemIndex` reverse "oygbvr")
