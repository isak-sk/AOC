type Seed    = String
type Start   = Int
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

buildPw :: Password -> String
buildPw Password {seed = se, start = st, len = ln } =
  takeAt (go se 1) st ln
  where
    go s acc | length s > st + ln = s
    go s acc = go newS (acc + 1)
      where
        newS = s ++ reverse ((take acc) (drop (acc - 1) s))

    takeAt :: String -> Int -> Int -> String
    takeAt s sta ind = take ind $ drop (sta - 1) s

main :: IO ()
main = do
  content <- lines <$> readFile "exd8.txt"
  let parsed = parseRow content
  let p1     = buildPw parsed
  let p2     = parsed { start = start parsed + 100000000000000 }
  putStrLn $ "Part 1: " ++ show p1
