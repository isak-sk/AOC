module Day9 where
import Data.Maybe (fromMaybe)
import Data.Map (Map)
import qualified Data.Map as M

type Matrix = M.Map (Int, Int) Char
type Pos    = (Int, Int)

shapes :: [Char]
shapes = "|-F7LJ"

above, right, under, left :: Pos
above = (-1, 0)
right = (0, 1)
under = (1, 0)
left  = (0, -1)

adj :: [Pos]
adj = [above, right, under, left]

checkDir :: Char -> Pos -> Bool
checkDir c p = case c of
  'F' -> p `elem` [right, under]
  '7' -> p `elem` [left,  under]
  'L' -> p `elem` [above, right]
  'J' -> p `elem` [left,  above]
  '|' -> p `elem` [above, under]
  '-' -> p `elem` [left,  right]
  _   -> False

add :: Pos -> Pos -> Pos
(x1,y1) `add` (x2, y2) = (x1 + x2, y1 + y2)

getNeighbors :: Matrix -> Pos -> [(Pos,Char)]
getNeighbors m p = [ (p `add` d, M.findWithDefault '#' (p `add` d) m) | d <- adj]

compatible :: Char -> Pos -> (Pos, Char) -> Bool
compatible shape p (neighborPos, neighborChar) =
  let direction = (fst neighborPos - fst p, snd neighborPos - snd p)
      connects = checkDir shape direction
      neighborConnects = checkDir neighborChar (negate (fst direction),negate (snd direction))
  in
    if connects
      then neighborConnects || neighborChar == '.'
      else not neighborConnects

buildCandidates :: Matrix -> Pos -> [Char]
buildCandidates m p = filter valid shapes
  where
    neighbors = getNeighbors m p
    valid shape = all (compatible shape p) neighbors

deduce :: Matrix -> Matrix
deduce m = let updates = [ (p, candidate) | (p, '.') <- M.toList m, let candidates = buildCandidates m p, [candidate] <- [candidates]]
               m' = foldr (uncurry M.insert) m updates
           in
            if m' == m
              then m
            else deduce m'

baseTime :: Char -> Int
baseTime c = case c of
  '|' -> 2
  '-' -> 3
  'F' -> 5
  '7' -> 7
  'L' -> 11
  'J' -> 13
  _   -> 0

printTime :: Matrix -> Int
printTime m = sum [ baseTime c * (1 + row + 1000 * col)| ((row,col),c) <- M.toList m ]

main :: IO ()
main = do
    contents <- lines <$> readFile "../inputs/d9.txt"
    let rows = zip [0..] contents
    let matrix :: Matrix = M.fromList [ ((row, col), c)| (row, line) <- rows, (col, c) <- zip [0..] line]
    let repaired = deduce matrix
    mapM_ print [ [ M.findWithDefault '#' (r, c) repaired | c <- [0 .. length (head contents) - 1]] | r <- [0 .. length contents - 1] ]
    putStrLn $ "Print time: " ++ show (printTime repaired)
