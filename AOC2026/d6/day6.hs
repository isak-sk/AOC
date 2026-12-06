module Day6 where
import qualified Data.IntMap.Strict as M
import qualified Data.IntSet as S
import Data.List (foldl', minimumBy)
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

-- number of BFS levels beyond the start node
eccentricity :: M.IntMap [Node] -> Node -> Int
eccentricity adj start = go [start] (S.singleton start) 0
  where
    go front vis d =
      let next  = S.toList $ S.fromList
                    [ v | u <- front
                        , v <- M.findWithDefault [] u adj
                        , not (S.member v vis) ]
      in if null next
            then d
            else go next (foldl' (flip S.insert) vis next) (d + 1)

findCenter :: [Edge] -> Node
findCenter es = fst $ minimumBy (comparing snd)
                  [ (n, eccentricity adj n) | n <- M.keys adj ]
  where
    adj = buildAdj es

main :: IO ()
main = do
  content <- words <$> readFile "../inputs/d6.txt"
  let parsed = parse content
  let p1 = findCenter parsed
  putStrLn $ "Part 1: " ++ show p1
