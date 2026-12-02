import Data.List (cycle, partition, span)

colors = "roygbv"

dist :: String -> Int
dist = fst . foldr f (0, cycle colors) . reverse
  where
    f w (d, c) = let (t, f) = span (/= w) $ drop 1 c in
      (d + length t + 1, f)

rearrange :: Char -> String -> String
rearrange _ [] = []
rearrange w p = p' ++ rearrange (last p') p''
  where
    group (r:rs) p = let (t, f) = partition (==r) p in
      if null t then group rs p else (t, f)
    (p', p'') = group (w : (reverse $ filter (/=w) colors)) p

main :: IO ()
main = do
  p <- readFile "day02.input.txt"
  putStr "Part 1: "
  print $ dist p
  putStr "Part 2: "
  print $ dist $ rearrange 'r' p