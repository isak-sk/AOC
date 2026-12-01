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
transformP1 xs = product
             . map head
             . take 3
             . sortOn (Down . length)
             . group $ sort xs

-- part 2:
-- same as above just sorting
-- on length, which goes from smallest
-- to largest
transformP2 :: [Int] -> Int
transformP2 xs = product
            . map head
            . take 3
            . sortOn length
            . group $ sort xs


-- part 1 entry
p1 :: IO ()
p1 = do
  input <- readFile "inputs/d1.txt"
  print $ transformP1 $ toInt $ words input

-- part 2 entry
p2 :: IO ()
p2 = do
  input <- readFile "inputs/d1.txt"
  print $ transformP2 $ toInt $ words input
