module Day11 where
import Data.List (foldl')

type Acc = Int

data Expr = Expr
  { val        :: String
  , comparison :: Maybe [String]
  } deriving Show

parseLine :: String -> Expr
parseLine s = Expr
  { val = value
  , comparison = comp
  }
  where
    sL = words s
    (expr, cond) = break (== "if") sL
    comp = case cond of
      "if" : rest  -> Just rest
      _            -> Nothing
    value = unwords (drop 2 expr)

evalComp :: Acc -> Expr -> Bool
evalComp a Expr { comparison = comp }
  = case comp of
    Nothing -> True
    Just [_, "<", v] -> a < read v
    Just [_, ">", v] -> a > read v

evalVal :: Acc -> Expr -> Acc
evalVal a Expr { val = v } =
  case words v of
    ["acc", op, v] -> case op of
                      "+" -> a + read v
                      "-" -> a - read v
    [v, op, "acc"] -> case op of
                      "+" -> read v + a
                      "-" -> read v - a

evalExpr :: Acc -> Expr -> Acc
evalExpr acc e@Expr { val = v, comparison = comp }
  = if comparison then evalVal acc e else acc
  where
    comparison = evalComp acc e

solveP1 :: Acc -> [Expr] -> Acc
solveP1 start = foldl' step start
  where
    step :: Acc -> Expr -> Acc
    step acc ex = evalExpr acc ex

main :: IO ()
main = do
  input <- lines <$> readFile "exd11.txt"
  let parsed = map parseLine input
  let initAcc :: Int = 412
  let res = solveP1 initAcc parsed
  print res
