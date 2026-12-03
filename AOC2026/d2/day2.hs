import Data.Maybe (fromMaybe)
import Data.List (permutations)

colors :: String
colors = "roygbv"

getIndex :: Char -> Int
getIndex c = fromMaybe 0 (lookup c (zip colors [0..]))

maxDistFast :: String -> Int
maxDistFast xs
  | null idxs        = 0
  | all (== 0) idxs  = 6 * n
  | otherwise        = minimum (filter (/= 0) idxs) + 6 * (n - 1)
    where
      idxs = map getIndex xs
      n    = length xs

walk :: String -> Int -> Int
walk []     _    = 0
walk (x:xs) curr = steps + walk xs dest
  where
    dest = getIndex x
    steps = if step /= 0 then step else 6
    step = (dest - curr) `mod` 6

parse :: String -> Int
parse xs = walk xs 0

main :: IO ()
main = do
  content <- readFile "inputs/d2.txt"
  let p1 = parse $ filter (/= '\n') content
  let p2 = maxDistFast $ filter (/= '\n') content
  putStrLn $ "part 1: " ++ show p1
  putStrLn $ "part 2: " ++ show p2
