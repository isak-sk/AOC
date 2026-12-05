module Day5 where
import Data.Char (isDigit, intToDigit)
import Data.List (nub, isPrefixOf, isInfixOf)
import Numeric (showOct)

data Button
  = Digit Integer
  | Mul Integer
  | Div Integer
  | Replace Integer Integer
  | Oct
  | Bksp
  deriving (Show, Eq)

readDigit :: String -> Integer
readDigit s = case s of
  [c] | isDigit c -> read [c]
  _               -> error "invalid"

readRepl :: String -> (Integer, Integer)
readRepl [a, '-', '>', b] = (read [a], read [b])

parseButton :: String -> Button
parseButton tok
  | tok == "oct"         = Oct
  | tok == "bksp"        = Bksp
  | "/" `isPrefixOf` tok = Div $ readDigit (drop 1 tok)
  | "*" `isPrefixOf` tok = Mul $ readDigit (drop 1 tok)
  | "->" `isInfixOf` tok = Replace a b
  | otherwise            = Digit (read tok)
  where
    (a,b) = readRepl tok

stripContent :: String -> [String]
stripContent s = words (map (\c -> if c `elem` "[]" then ' ' else c) s )

intRepl :: Button -> Integer -> Integer
intRepl (Replace a b) v =
  read (map (\c -> if c == intToDigit (fromInteger a)
                   then intToDigit (fromInteger b)
                   else c) (show v))

apply :: Button -> Integer -> Integer
apply (Digit d) 0     = d
apply (Digit d) v     = v * 10 + d
apply (Mul n)   v     = v * n
apply (Div n)   v     = v `div` n
apply (Replace a b) v = intRepl (Replace a b) v
apply Oct v           = read (showOct v "")
apply Bksp v          = v `div` 10

step :: [Button] -> [Integer] -> [Integer]
step bts vs = [apply bt v | bt <- bts, v <- vs]

reachable :: [Button] -> [Integer]
reachable bts = nub (concat (take 4 (iterate (step bts) [0])))

valid :: Integer -> Bool
valid v = length (show v) <= 4

validStep :: [Button] -> [Integer] -> [Integer]
validStep bts vs =
  [ if valid result then result else v
  | v <- vs
  , bt <- bts
  , let result = apply bt v
  ]

exploreAll :: [Button] -> [Integer]
exploreAll bts = go [0]
  where
    go xs =
      let next = validStep bts xs
          newNums = nub (filter(`notElem` xs) next)
      in if null newNums
        then xs
        else go (xs ++ newNums)

main :: IO ()
main = do
  content <- readFile "../inputs/d5.txt"
  let p1 = sum $ reachable $ map parseButton $ stripContent content
  let p2 = sum $ exploreAll $ map parseButton $ stripContent content
  putStrLn $ "Part 1: " ++ show p1
  putStrLn $ "Part 2: " ++ show p2
