import qualified Data.Set as Set

getCoords :: [String] -> [(Int, Int)]
getCoords grid = [(r,c) | (r,row) <- zip [0..] grid
                        , (c,cell) <- zip [0..] row
                        , cell == '#']

countSquares :: [(Int, Int)] -> Int
countSquares pts = length
  [ ()
  | (x1, y1) <- ps
  , (x2, y2) <- ps
  , y1 == y2
  , x2 > x1
  , let d = x2 - x1
  , Set.member (x1, y1 + d) s
  , Set.member (x2, y1 + d) s
  ]
  where
    s = Set.fromList pts
    ps = Set.toList s


countSquaresRotated :: [(Int, Int)] -> Int
countSquaresRotated pts = length (filter isSquare pairs) `div` 4
  where
    s     = Set.fromList pts
    ps    = Set.toList s
    pairs = [(p, q) | p <- ps, q <- ps, p /= q]

    isSquare ((x1, y1), (x2, y2)) =
      let dx = x2 - x1
          dy = y2 - y1
          c3 = (x2 - dy, y2 + dx)
          c4 = (x1 - dy, y1 + dx)
      in Set.member c3 s && Set.member c4 s


main :: IO ()
main = do
  content <- lines <$> readFile "inputs/d3.txt"
  print $ countSquares $ getCoords content
  print $ countSquaresRotated $ getCoords content
