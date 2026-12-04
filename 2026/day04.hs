import Data.List (intersect, nub)

valid :: String -> Int -> Bool
valid s l = let
    is = flip concatMap "roygbv" $ \c
      -> nub 
      $ map (flip mod l)
      $ [i | i <- [0 .. (pred $ length s)], s !! i == c]
  in
    length is == (length $ nub is)

shortest :: String -> Int
shortest s = (filter (valid s) [1..]) !! 0

main :: IO ()
main = do
  i <- readFile "day04.input.txt"
  putStr "Part 1: "
  print $ sum $ map shortest $ lines i
  putStr "Part 2: "
  print $ shortest $ filter (/= '\n') i
