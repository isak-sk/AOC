module Day4 where
import Data.List (sortOn, groupBy, nub)
import Data.Function (on)

mapIndex :: String -> [(Int, Char)]
mapIndex s = zip [0..] s

keyByMod :: Int -> [(Int, Char)] -> [(Int, Char)]
keyByMod k  = map (\(i,c) -> (i `mod` k,c))

groupByKey :: [(Int,Char)] -> [[(Int, Char)]]
groupByKey = groupBy ((==) `on`fst) . sortOn fst

validGroup :: [(Int,Char)] -> Bool
validGroup xs = length (nub (filter (/= '?') (map snd xs))) <= 1

validGroups :: [[(Int, Char)]] -> Bool
validGroups = all validGroup

findK :: [(Int, Char)] -> Int
findK xs = head [k | k <- [1..], validGroups (groupByKey (keyByMod k xs)) ]

main :: IO ()
main = do
  p1 <- lines <$> readFile "../inputs/d4.txt"
  p2 <- filter (/= '\n') <$> readFile "../inputs/d4.txt"
  let p2sol = findK $ mapIndex p2
  let p1sol = sum $ map findK (map mapIndex p1)
  putStrLn $ "part 1: " ++ show p1sol
  putStrLn $ "part 2: " ++ show p2sol
