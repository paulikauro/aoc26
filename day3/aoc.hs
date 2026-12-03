import Data.Array qualified as A
--import Debug.Trace (traceWith)

traceWith :: (a -> String) -> a -> a
traceWith _ = id

type Map = A.Array (Int, Int) Bool

parse :: String -> Map
parse s = A.listArray ((1, 1), (h, w)) $ map (== '#')  $ concat l
  where
  l = lines s
  h = length l
  w = length (head l)

solve1 :: Map -> Int
solve1 m = sum $ map hasSq $ A.indices m
  where
  hasSq p = sum $ map (hasSq' p) $ dists p
  dists p = [1..maxDist p]
  maxDist (y, x) = max 0 (min (h - y) (w - x))
  hasSq' (y, x) a = fromEnum $ allTru [(y, x), (y + a, x), (y, x + a), (y + a, x + a)]
  allTru = and . map (m A.!)
  (_, (h, w)) = A.bounds m

solve2 :: Map -> Int
solve2 m = sum $ map hasSq $ A.indices m
  where
  hasSq p = sum $ map (hasSq' p) $ dists
  dists = [(i, j - i) | j <- [1..maxDist], i <- [0..j-1]]
  maxDist = max h w
  (_, (h, w)) = A.bounds m
  hasSq' (y, x) (ay, ax) = traceWith (\b -> show (y, x) <> " " <> show (ay, ax) <> ": " <> show b) $ fromEnum $ allTru [(y, x), (y + ay, x + ax), (y + ax, x - ay), (y + ax + ay, x + ax - ay)]
  allTru = and . map get
  get idx = if A.inRange (A.bounds m) idx then m A.! idx else False

add (a, b) (c, d) = (a + c, b + d)

