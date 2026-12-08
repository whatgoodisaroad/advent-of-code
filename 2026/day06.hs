step :: Int -> String -> String
step n i = i ++ (reverse $ take n $ drop (pred n) i)

iter :: Int -> Int -> Int -> String -> String
iter n s l i = if length i > s + l
  then take l $ drop (pred s) i
  else iter (succ n) s l $ step n i

main :: IO ()
main = do
  let start = 1679
  let length = 16
  putStr "Part 1: "
  print $ iter 1 start length "snfmqphd"
  putStr "Part 2: "
  print $ iter 1 (start + 100000000000000) length "snfmqphd"
  