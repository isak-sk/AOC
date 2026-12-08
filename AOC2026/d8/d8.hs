type Seed    = String
type Start   = Integer
type Length  = Int

data Password = Password
  { seed :: Seed
  , start :: Start
  , len :: Length
  }
  deriving Show

parseRow :: [String] -> Password
parseRow s = Password {seed = stsd, start = read st, len = read lt}
  where
    stsd     = filter (/= ' ') sd
    (_,_:sd) = break (==':') (s !! 0)
    (_,_:st) = break (==':') (s !! 1)
    (_,_:lt) = break (==':') (s !! 2)

charAt :: String -> Integer -> Char
charAt seed p
  | p <= toInteger (length seed) = seed !! fromInteger (p - 1)
  | otherwise = charAt seed previous
  where
    m = toInteger (length seed)
    n = findBlock m p
    oldLen = m + n * (n - 1) `div` 2
    previous = 2 * n - 1 - (p - oldLen - 1)

    findBlock :: Integer -> Integer -> Integer
    findBlock m p = search 1
      where
        search n
          | m + n * (n + 1) `div` 2 >= p = n
          | otherwise = search (n + 1)

buildPw :: Password -> String
buildPw Password {seed = se, start = st, len = ln } =
  [charAt se (st + offset) | offset <- [0.. toInteger ln - 1]]

main :: IO ()
main = do
  content <- lines <$> readFile "../inputs/d8.txt"
  let parsed = parseRow content
  let p1     = buildPw parsed
  let p2     = buildPw parsed { start = start parsed + 100000000000000 }
  putStrLn $ "Part 1: " ++ show p1
  putStrLn $ "Part 2: " ++ show p2
