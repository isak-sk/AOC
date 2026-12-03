module Day1 where
import Data.List (sortOn, group, sort)
import Data.Ord (Down(Down))

toInt :: [String] -> [Int]
toInt = map read

transformP1 :: [Int] -> Int
transformP1 = product . map head . take 3 . sortOn (Down . length) . group . sort

transformP2 :: [Int] -> Int
transformP2 = product . map head . take 3 . sortOn length . group . sort

main :: IO ()
main = do
  input <- readFile "inputs/d1.txt"
  let p1 = transformP1 $ toInt $ words input
  let p2 = transformP2 $ toInt $ words input
  putStrLn $ "Part 1: " ++ show p1
  putStrLn $ "Part 2: " ++ show p2
