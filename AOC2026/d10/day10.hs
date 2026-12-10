module Day10 where
import Data.Set (Set)
import qualified Data.Set as S
import Data.Map (Map)
import qualified Data.Map as M
import Data.Bits (setBit, testBit)
import Data.Maybe (fromMaybe)

type Pos  = (Int, Int)
type Visited = S.Set Pos

neighbors :: Pos -> [Pos]
neighbors (x,y) = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]

validNeighbors :: Region -> Pos -> [Pos]
validNeighbors r p = filter ((flip S.member) walk) nb
  where
    nb   = neighbors p
    walk = walkable r

data Region = Region
  { walkable :: S.Set Pos
  , shelters :: S.Set Pos
  , robots   :: [Pos]
  } deriving Show

splitRegions :: String -> [String]
splitRegions = map unlines . go . lines . filter (/= '\r')
  where
    go [] = []
    go xs =
      let (region, rest) = break null xs
      in region : go (dropWhile null rest)

parseGrid :: String -> Region
parseGrid raw = foldr step (Region S.empty S.empty []) coords
  where
    coords = [((r, c), ch) | (r, line) <- zip [0..] (lines raw), (c, ch) <- zip [0..] line]

    step (pos, ch) reg = case ch of
      '.' -> reg { walkable = S.insert pos (walkable reg) }
      '@' -> reg { walkable = S.insert pos (walkable reg)
                 , robots   = pos : robots reg }
      'S' -> reg { walkable = S.insert pos (walkable reg)
                 , shelters = S.insert pos (shelters reg) }
      _   -> reg

parseAll :: String -> [Region]
parseAll input = map parseGrid $ splitRegions input

bfs :: Region -> S.Set Pos -> Pos -> Maybe Int
bfs region goals start = go 0 (S.singleton start) (S.singleton start)
  where
    go :: Int -> Visited -> S.Set Pos -> Maybe Int
    go steps visited frontier
      | S.null frontier                  = Nothing
      | not (S.disjoint frontier goals)  = Just steps
      | otherwise                        = go (steps + 1) (visited `S.union` next) next
      where
        next = S.fromList (concatMap (validNeighbors region) (S.toList frontier)) `S.difference` visited


minTotal :: Region -> [Pos] -> [Pos] -> Maybe Int
minTotal region rs ss
  | M.null final = Nothing
  | otherwise    = Just (minimum (M.elems final))
  where
    table :: [[Maybe Int]]
    table = [[bfs region (S.singleton s) r | s <- ss] | r <- rs]

    step :: Map Int Int -> [Maybe Int] -> Map Int Int
    step m row = M.fromListWith min [ (setBit mask j, cost + d) | (mask, cost) <- M.toList m, (j, Just d)  <- zip [0..] row, not (testBit mask j)]

    final = foldl step (M.singleton 0 0) table

solve :: [Region] -> [Maybe Int]
solve = map (\r -> minTotal r (robots r) (S.toList (shelters r)))

main :: IO ()
main = do
  input <- readFile "../inputs/d10.txt"
  let regions = parseAll input
  let res = sequenceA $ solve regions
  let prod = product <$> res
  print prod
