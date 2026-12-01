import Data.List (sortBy)
import Data.Function (on)
import Data.Map.Strict (Map, alter, assocs, empty)
import Data.Maybe (fromMaybe)

f :: Bool -> [Int] -> Int
f most
  = product
  . map fst
  . take 3
  . (if most then reverse else id)
  . (sortBy (on compare snd))
  . assocs
  . foldr (alter (return . succ . fromMaybe 0)) empty

main :: IO ()
main = do
  ns <- (map (read :: String -> Int) . lines) <$> readFile "day01.input.txt"
  putStr "Part 1: "
  print $ f True ns
  putStr "Part 2: "
  print $ f False ns
