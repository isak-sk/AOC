import Data.Maybe (fromMaybe)
import Data.List (sortOn)
import Data.Ord (Down(..))

colors :: String
colors = "roygbv"

getIndex :: Char -> Int
getIndex c = fromMaybe 0 (lookup c (zip colors [0..]))

keyOf :: Char -> Int
keyOf c = case getIndex c of
  0 -> 6
  i -> i

maxDist :: String -> Int
maxDist xs = walk (sortOn (Down . keyOf) xs) 0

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
  let p2 = maxDist $ filter (/= '\n') content
  putStrLn $ "part 1: " ++ show p1
  putStrLn $ "part 2: " ++ show p2
