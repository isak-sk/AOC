module Day6 where
import qualified Data.IntMap.Strict as M
import qualified Data.IntSet as S
import Data.List (foldl', minimumBy, permutations, nub, sort)
import Data.Ord (comparing)

type Node = Int
type Edge = (Node,Node)

parse :: [String] -> [Edge]
parse = concatMap go
  where
    go s = case break (== '-') s of
      (a, '-':rest) -> [ (read a, read b) | b <- splitOn ',' rest]
      _             -> error "invalid"

splitOn :: Char -> String -> [String]
splitOn d s = case break (== d) s of
  (chunk, [])     -> [chunk]
  (chunk,_:rest)  -> chunk : splitOn d rest

-- Build an undirected adjacency map once
buildAdj :: [Edge] -> M.IntMap [Node]
buildAdj = foldl' add M.empty
  where
    add m (u, v) = M.insertWith (++) v [u] (M.insertWith (++) u [v] m)

-- find corners, only the nodes that have only 2 neighbors
corners :: M.IntMap [Node] -> [Node]
corners adj = [ n | (n,ns) <- M.toList adj, S.size (S.fromList ns) == 2 ]


-- bfs from one corner to every other node
distances :: M.IntMap [Node] -> Node -> M.IntMap Int
distances adj start = go [start] (M.singleton start 0) 0
  where
    go [] dist _ = dist
    go front dist d =
      let next = S.toList $ S.fromList [ v | u <- front, v <- M.findWithDefault [] u adj, not (M.member v dist) ]
          dist' = foldl' (\m v -> M.insert v (d + 1) m) dist next
      in go next dist' (d + 1)

-- Centre = light whose farthest corner is as close as possible
findCenter :: [Edge] -> Node
findCenter es = fst $ minimumBy (comparing snd) [ (n, maximum [ ds M.! n | ds <- cornerDists ]) | n <- M.keys adj ]
  where
    adj         = buildAdj es
    cornerDists = map (distances adj) (corners adj)


part2 :: [Edge] -> (Int, Int)
part2 es = case nub solutions of
    [p] -> p
    ps  -> error ("expected 1 solution, got: " ++ show ps)
  where
    adj   = buildAdj es
    dist  = distances adj
    ds    = dist 2026
    cs    = corners adj
    cDist = M.fromList [ (c, dist c) | c <- cs ]

    manh (x1,y1) (x2,y2) = abs (x1-x2) + abs (y1-y2)
    known = [ (1,(47,30)), (2,(29,59)), (3,(56,35)) ]
    [a, b, _] = sort [ cDist M.! head cs M.! c | c <- tail cs ]

    consistent lay = and [ cDist M.! c M.! n == manh p cp | (c, cp) <- lay, (n, p) <- known ]

    xs = map (fst . snd) known
    ys = map (snd . snd) known

    layouts =
      [ zip cs ps
      | (w, h) <- [(a, b), (b, a)]
      , ox <- [maximum xs - w .. minimum xs]
      , oy <- [maximum ys - h .. minimum ys]
      , ps <- permutations [(ox,oy), (ox+w,oy), (ox,oy+h), (ox+w,oy+h)]
      ]

    solutions =
      [ (x, y)
      | lay <- filter consistent layouts
      , let pxs = map (fst . snd) lay
            pys = map (snd . snd) lay
            anchors = [ (p, ds M.! n) | (n, p) <- known ]
                   ++ [ (cp, ds M.! c) | (c, cp) <- lay ]
      , x <- [minimum pxs .. maximum pxs]
      , y <- [minimum pys .. maximum pys]
      , all (\(p, d) -> manh (x,y) p == d) anchors
      ]


main :: IO ()
main = do
  content <- words <$> readFile "../inputs/d6.txt"
  let parsed = parse content
  let p1 = findCenter parsed
  putStrLn $ "Part 1: " ++ show p1
  let p2 = part2 parsed
  putStrLn $ "Part 2: " ++ show p2
