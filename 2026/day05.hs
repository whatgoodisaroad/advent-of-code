import Control.Monad (guard)
import Control.Monad.Identity (Identity)
import Data.Char (digitToInt, intToDigit)
import Data.List (nub)
import Numeric (showOct)
import Text.Parsec (ParsecT, sepBy)
import Text.ParserCombinators.Parsec (char, digit, parse, try, string, (<|>))

data Cmd = Type Int | Mult Int | Div Int | Map Int Int | Oct | Bksp | Noop
  deriving Show

divP, multP, typeP, mapP, cmdP :: ParsecT String u Identity Cmd
divP = do
  string "[/"
  n <- (read . return) <$> digit
  char ']'
  return $ Div n
multP = do
  string "[*"
  n <- (read . return) <$> digit
  char ']'
  return $ Mult n
typeP = do
  string "["
  n <- (read . return) <$> digit
  char ']'
  return $ Type n
mapP = do
  string "["
  n <- (read . return) <$> digit
  string "->"
  m <- (read . return) <$> digit
  char ']'
  return $ Map n m
cmdP
  = try (string "[bksp]" >> return Bksp)
  <|> try (string "[oct]" >> return Oct)
  <|> try mapP
  <|> try multP
  <|> try divP
  <|> try typeP

eval1 :: Cmd -> Int -> Int
eval1 (Type i) r = if r == 0 then i else r * 10 + i
eval1 (Mult i) r = r * i
eval1 (Div i) r = r `div` i
eval1 (Map i j) r
  = read
  $ map (\c -> if c == intToDigit i then intToDigit j else c)
  $ show r
eval1 Oct r = read $ showOct r ""
eval1 Bksp r = read $ ('0':) $ init $ show r
eval1 Noop r = r

safeEval1 :: Cmd -> Int -> Int
safeEval1 c r = let r' = eval1 c r in if (length $ show r') > 4 then r else r'

reachable3 :: [Cmd] -> [Int]
reachable3 cs = do
  c1 <- cs
  let cs' = Noop : cs
  c2 <- cs'
  c3 <- cs'
  return $ foldr eval1 0 [c1, c2, c3]

reachableN :: [Cmd] -> [Int]
reachableN cs = 0 : dp !! 0
  where
    dp :: [[Int]]
    dp = [ f i | i <- [0..] ]
    f :: Int -> [Int]
    f r = do
      c <- cs
      let r' = safeEval1 c r
      guard $ r /= r'
      nub $ r' : dp !! r'

main :: IO ()
main = do
  -- f <- readFile "day05.input.txt"
  let f = "[9] [*9] [/2] [1->9] [oct] [bksp]"
  let Right cs = parse (sepBy cmdP $ char ' ') "" f
  putStr "Part 1: "
  print $ sum $ nub $ reachable3 cs
  putStr "Part 2: "
  print $ reachableN cs
