import Control.Monad.Identity (Identity)
import Data.Char (digitToInt, intToDigit)
import Data.List (nub)
import Data.Set (Set, empty, insert, member, singleton, toList)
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
reachableN cs = toList $ s (singleton 0) [0]
  where
    s :: Set Int -> [Int] -> Set Int
    s vs [] = vs
    s vs (f:fs) = let
        vs' = insert f vs
        ns = filter (not . flip member vs') $ map (flip safeEval1 f) cs
        fs' = fs ++ ns
      in s vs' fs'

main :: IO ()
main = do
  f <- readFile "day05.input.txt"
  let Right cs = parse (sepBy cmdP $ char ' ') "" f
  putStr "Part 1: "
  print $ sum $ nub $ reachable3 cs
  putStr "Part 2: "
  print $ sum $ reachableN cs
