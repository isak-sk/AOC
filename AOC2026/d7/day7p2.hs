module Day7 where
import Data.Map (Map)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Maybe (fromJust, fromMaybe, isJust)
import Data.List (find)
import Control.Monad (msum)

type Coordinates = (Integer, Integer)
type Id          = String

data Instruction
  = At Coordinates
  | Offset Coordinates Id
  | Between Id Id
  deriving Show

type IMap = Map Id [Instruction]

parseRow :: String -> [(Id, [Instruction])]
parseRow s
  | "at"      `elem` rest = [(first, [At coord])]
  | "from"    `elem` rest = [(first, [Offset (toSign leftOff, toSign rightOff) (last rest)]), (last rest, [Offset (toSignL, toSignR) first])]
  | "between" `elem` rest = [(first, [Between (rest !! 2) (rest !! 4)])]
  where
    (first:rest)          = words s
    (left, _:right)       = break (==',') (last rest)
    coord                 = (read left, read right)
    (leftOff, _:rightOff) = break (==',') (rest !! 1)

    toSign :: String -> Integer
    toSign ('+':n) = read n
    toSign ('-':n) = - read n

    toSignL = toSign leftOff
    toSignR = toSign rightOff

calcBetween :: Coordinates -> Coordinates -> Coordinates
calcBetween (x1,y1) (x2,y2) = (x,y)
  where
    x = (x1 + x2) `div` 2
    y = (y1 + y2) `div` 2

solve :: IMap -> Set Id -> Instruction -> Maybe Coordinates
solve im before instruction = case instruction of
  At c        -> Just c
  Between a b -> do
    aRes <- solve' im a before
    bRes <- solve' im b before
    return (calcBetween aRes bRes)
  Offset (x,y) a -> do
    if Set.member a before then Nothing else do
      (ax, ay) <- solve' im a before
      return (ax+x, ay+y)

solve' :: IMap -> Id -> Set Id -> Maybe Coordinates
solve' im from before = do
  paths <- Map.lookup from im
  msum $ map (solve im (Set.insert from before)) paths

main :: IO ()
main = do
  contents <- lines <$> readFile "../inputs/d7.txt"
  let parsed = Map.fromListWith (++) $ concatMap parseRow contents
  --print parsed
  print $ solve' parsed "SHOVEL" Set.empty
