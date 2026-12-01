module Day1 where
import Data.List (sortOn, group, sort)
import Data.Ord (Down(Down))

-- from list of strings
-- to list of ints
toInt :: [String] -> [Int]
toInt = map read

-- part 1:
-- group the sorted list
-- sort on the lengths
-- taking the longest lists
-- take 3 heads and product them
transformP1 :: [Int] -> Int
transformP1 = product
             . map head
             . take 3
             . sortOn (Down . length)
             . group
             . sort

-- part 2:
-- same as above just sorting
-- on length, which goes from smallest
-- to largest
transformP2 :: [Int] -> Int
transformP2 = product
            . map head
            . take 3
            . sortOn length
            . group
            . sort

-- entry
main :: IO ()
main = do
  input <- readFile "inputs/d1.txt"
  let p1 = transformP1 $ toInt $ words input
  let p2 = transformP2 $ toInt $ words input
  putStrLn $ "Part 1: " ++ show p1
  putStrLn $ "Part 2: " ++ show p2
