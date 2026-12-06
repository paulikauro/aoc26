{-# LANGUAGE ViewPatterns #-}
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Tuple (swap)
import Data.Maybe (fromMaybe)
import Control.Arrow (second)
import Data.List (singleton)
import Control.Monad (guard)
import Debug.Trace (traceShowId)

shitsplit :: Char -> String -> [String]
shitsplit c = words . replace c ' '

replace x y = map (\z -> if z == x then y else z)

parse :: String -> M.Map Int [Int]
parse = M.fromListWith (++) . map (second singleton) . concatMap parseLine . lines
  where
  parseLine l = pairs ++ revPairs
    where
    [(read -> n), nss] = shitsplit '-' l
    ns = map read $ shitsplit ',' nss
    pairs = map (n,) ns
    revPairs = map swap pairs

solve1 m = head . S.toList . snd . head . filter ((== 1) . S.size . snd) $ layers m

layers m = takeWhile (not . S.null . snd) $ iterate f (S.empty, S.fromList border)
  where
  border = map fst . filter ((< 4) . length . snd) $ M.toList m
  f (visited, frontier) = (visited', ns `S.difference` visited')
    where
    ns = S.fromList $ concatMap neighbors $ S.toList frontier
    visited' = S.union visited frontier
  neighbors v = m M.! v

lights = M.fromList [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]

subgraph = M.restrictKeys

solve2 m = ls
  where
  ls = layers m
  orthos (vs, l) = filter ((== 1) . neighborCount) $ S.toList l
    where
    neighborCount v = length $ filter (`S.member` vs) (m M.! v)
  os = reverse $ map orthos ls
  dirs = os !! 1
  tryBases = do
    y <- dirs
    x <- dirs
    let firstLayer = snd $ reverse ls !! 1
    guard $ dist (subgraph m firstLayer) x y == 2
    pure (x, y)
  tgt = 2026
  [(x1, y1), (x2, y2), (x3, y3)] = [(47, 30), (29, 59), (56, 35)]
  --[(x1, y1), (x2, y2), (x3, y3)] = [(11, 20), (10, 22), (12, 20)]
  --tgt = 7
  [d1, d2, d3] = map (dist m tgt) [1, 2, 3]
  answer = [(x, y) | x <- [0..1000], y <- [0..1000], isOk (x, y)]
  isOk (x, y) = and
    [ abs (x1 - x) + abs (y1 - y) == d1
    , abs (x2 - x) + abs (y2 - y) == d2
    , abs (x3 - x) + abs (y3 - y) == d3
    ]

corners :: M.Map Int [Int] -> [Int]
corners = map fst . filter ((== 2). length . snd) . M.toList

borderPaths' m z = borderPaths m z (s1, s2)
  where
  [s1, s2] = m M.! z

borderPaths :: M.Map Int [Int] -> Int -> (Int, Int) -> ([Int], [Int])
borderPaths m z starts = go (S.singleton z) starts [(z, z)]
  where
  go visited p@(x, y) ps
    | deg x == 2 = unzip (p:ps)
    | otherwise = go visited' (x', y') (p:ps)
    where
    (x', y') = (nb x, nb y)
    visited' = S.insert y (S.insert x visited)
    nb x = head $ filter (\y -> deg y < 4 && y `S.notMember` visited') $ m M.! x
  deg x = length $ m M.! x

realLights, fakeLights :: [(Int, Int)]
realLights = [(47, 30), (29, 59), (56, 35)]
fakeLights = [(11, 20), (10, 22), (12, 20)]

solve2' :: [(Int, Int)] -> Int -> M.Map Int [Int] -> [(Int, Int)]
solve2' lights target m = do
  myCoords <- allCoords m
  let (mx1, my1) = myCoords 1
  let (dx, dy) = (x1 - mx1, y1 - my1)
  let (mx2, my2) = myCoords 2
  guard $ x2 - mx2 == dx
  guard $ y2 - my2 == dy
  let (mx3, my3) = myCoords 3
  guard $ x3 - mx3 == dx
  guard $ y3 - my3 == dy
  let (mxt, myt) = myCoords target
  pure $ (mxt + dx, myt + dy)
  where
  [(x1, y1), (x2, y2), (x3, y3)] = lights

allCoords m = map (uncurry $ mkCoords m) $ concatMap (\c -> [(c, id), (c, swap)]) $ corners m

mkCoords m corner f = \n -> (xs M.! n, ys M.! n)
  where
  [s1, s2] = m M.! corner
  (p1, p2) = borderPaths m corner (f (s1, s2))
  (xdir, ydir) = (bfs' m p1, bfs' m p2)
  tupleUp dir = M.fromList $ concatMap (\(ds, i) -> map (,i) ds) $ zip dir [0..]
  xs = tupleUp xdir
  ys = tupleUp ydir
  coords n = (xs M.! n, ys M.! n)

bfs' m = map S.toList . bfs m . S.fromList

bfs :: M.Map Int [Int] -> S.Set Int -> [S.Set Int]
bfs m start = takeWhile (not . S.null) $ map snd $ iterate f (S.empty, start)
  where
  f (visited, frontier) = (visited', frontier')
    where
    visited' = S.union visited frontier
    ns = S.fromList $ concatMap (m M.!) $ S.toList frontier
    frontier' = S.difference ns visited'

-- doesnt terminate if not found
dist :: M.Map Int [Int] -> Int -> Int -> Int
dist m x y = thd . head . filter (S.member y . snd) $ iterate f (S.empty, S.singleton x, 0)
  where
  f (visited, frontier, d) = (visited', frontier', d + 1)
    where
    neighbors v = fromMaybe [] $ m M.!? v
    visited' = S.union visited frontier
    ns = S.fromList $ concatMap neighbors $ S.toList frontier
    frontier' = S.difference ns visited'
  snd (_, a, _) = a
  thd (_, _, a) = a


