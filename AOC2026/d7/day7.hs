module Day7 where
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust)

type Coordinates = (Integer, Integer)
type Id          = String

data Instruction
  = At Coordinates
  | Offset Coordinates Id
  | Between Id Id
  deriving Show

type IMap = Map Id Instruction

parseRow :: String -> (Id, Instruction)
parseRow s
  | "at"      `elem` rest = (first, At coord)
  | "from"    `elem` rest = (first, Offset (toSign leftOff, toSign rightOff) (last rest))
  | "between" `elem` rest = (first, Between (rest !! 2) (rest !! 4))
  where
    (first:rest)          = words s
    (left, _:right)       = break (==',') (last rest)
    coord                 = (read left, read right)
    (leftOff, _:rightOff) = break (==',') (rest !! 1)

    toSign :: String -> Integer
    toSign ('+':n) = read n
    toSign ('-':n) = - read n

bet :: Coordinates -> Coordinates -> Coordinates
bet (x1,y1) (x2,y2) = (x,y)
  where
    x = (x1 + x2) `div` 2
    y = (y1 + y2) `div` 2

solve :: IMap -> Instruction -> Coordinates
solve im instruction = case instruction of
  At c        -> c
  Between a b -> bet aCord bCord
    where
      Just ia = Map.lookup a im
      aCord     = solve im ia
      Just ib = Map.lookup b im
      bCord     = solve im ib
  Offset (x,y) a -> (x+xa, y+ya)
    where
      Just ia = Map.lookup a im
      (xa,ya)     = solve im ia

main :: IO ()
main = do
  contents <- lines <$> readFile "../inputs/d7.txt"
  let parsed = Map.fromList $ map parseRow contents
  print parsed
  print $ solve parsed (fromJust (Map.lookup "SHOVEL" parsed))
