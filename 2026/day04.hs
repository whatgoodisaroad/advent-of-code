import Data.List (nub)

valid :: String -> Int -> Bool
valid s l = if l == length s then True else v 0
  where
    v i = if i == l then True else color s l i && v (succ i)

color :: String -> Int -> Int -> Bool
color s m b
  = (<=1)
  $ length
  $ filter (/= '?')
  $ nub
  $ map (s !!)
  $ takeWhile(< length s)
  $ map (\j -> j * m + b) [0..]

shortest :: String -> Int
shortest s = (filter (valid s) [1..]) !! 0

main :: IO ()
main = do
  i <- readFile "day04.input.txt"
  putStr "Part 1: "
  print $ sum $ map shortest $ lines i
  putStr "Part 2: "
  print $ shortest $ filter (/= '\n') i
