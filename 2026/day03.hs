import Control.Monad (guard)

t :: [String] -> Int -> Int -> Bool
t m r c
  = r >= 0
  && c >= 0
  && length m > r
  && (length $ m !! 0) > c
  && m !! r !! c == '#'

ortho :: [String] -> Int
ortho m = length $ do
  let (h, w) = (length m, length $ m !! 0)
  r <- [0 .. pred h]
  c <- [0 .. pred w]
  guard $ t m r c
  s <- [1 .. (pred $ w - c)]
  guard
    $ t m r (c + s)
    && t m (r + s) c
    && t m (r + s) (c + s)
  return True

rot :: [String] -> Int
rot m = length $ do
  let (h, w) = (length m, length $ m !! 0)
  r <- [0 .. pred h]
  c <- [0 .. pred w]
  guard $ t m r c
  r' <- [0 .. (pred $ h - r)]
  c' <- [1 .. (pred $ w - c)]
  guard
    $ t m (r + r') (c + c')
    && t m (r + c') (c - r')
    && t m (r + c' + r') (c - r' + c')
  return True

main :: IO ()
main = do
  m <- lines <$> readFile "day03.input.txt"
  putStr "Part 1: "
  print $ ortho m
  putStr "Part 2: "
  print $ rot m
