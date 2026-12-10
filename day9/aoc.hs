{-# LANGUAGE LambdaCase, PatternSynonyms #-}
import Data.Array qualified as A
import Control.Arrow (second, (***), (&&&))
import Data.Maybe (fromMaybe, mapMaybe, fromJust)
import Control.Monad (guard)
import Data.List qualified as L
import Data.Map.Strict qualified as M
--import Debug.Trace (trace)
import Data.Tuple (swap)
import Linear.V2
import Linear.Affine

trace = flip const

type Vec = V2 Int
type Poi = Point V2 Int

pattern P2 a b = P (V2 a b)

type Board = A.Array Poi Char

both f = f *** f

parse s = A.listArray (origin, P2 h w) $ filter (/= '\n') s
  where
  ls = lines s
  h = length ls
  w = length (ls !! 0)
  origin = P2 1 1

chunksOf n = \case
  [] -> []
  xs -> uncurry (:) . second (chunksOf n) . splitAt n $ xs

unparse b = unlines $ chunksOf w $ A.elems b
  where
  (_, P2 h w) = A.bounds b

baseCosts = zip "|-F7LJ" [2,3,5,7,11,13]
baseCost = fromMaybe 0 . flip L.lookup baseCosts

cost :: Board -> Int
cost b = sum . map (uncurry (*) . (posFactor *** baseCost)) . A.assocs $ b
  where
  posFactor = (+ 1) . sum . (* V2 1 1000) . (.-. o)
  (o, P2 h w) = A.bounds b

(!) :: Board -> Poi -> Char
b ! i = if A.inRange (A.bounds b) i then b A.! i else '#'

-- also, my y and x are flipped from the V2 convention
u, d, l, r :: Vec
u = V2 (-1) 0
d = V2 1 0
l = V2 0 (-1)
r = V2 0 1

connMap :: M.Map Char [Vec]
connMap = M.fromList $ map (second L.sort)
  [ ('|', [u, d])
  , ('-', [l, r])
  , ('F', [d, r])
  , ('7', [d, l])
  , ('L', [u, r])
  , ('J', [u, l])
  ]

revConnMap :: M.Map [Vec] Char
revConnMap = M.fromList $ map swap $ M.toList connMap

connections :: Char -> [Vec]
connections k = M.findWithDefault [] k connMap

connectionsAllowDot = \case
  '.' -> L.sort [u, d, l, r]
  k -> connections k

deduceOne :: [Vec] -> Maybe Char
deduceOne k = M.lookup (L.sort k) revConnMap

connectableNeighbors :: Board -> Poi -> [Poi]
connectableNeighbors b p = map (p .+^) $ connectionsAllowDot (b ! p)

neighbors :: Poi -> [Poi]
neighbors p = map (p .+^) [u, d, l, r]

fits :: Board -> Poi -> Char -> Bool
fits b p c = L.all connOk conns && nbConnsOk
  where
  conns = connections c
  connOk v = negate v `L.elem` connectionsAllowDot (b ! (p .+^ v))
  nbConnsOk = all (`L.elem` conns) nbRequiredConns
  --nbRequiredConns = map ((connections . (b !)) &&& id) $ neighbors p
  nbRequiredConns = concatMap f $ neighbors p
  f nb = map negate . filter ((== p) . (nb .+^)) $ connections (b ! nb)

allFits :: Board -> Poi -> [Char]
allFits b p = filter (fits b p) "|-F7LJ"

--deduce :: Board -> Poi -> Maybe Char
deduce' b pos = {-deduceOne $ -} map (.-. pos) nsThatCouldConnectToThis
  where
  ns = neighbors pos
  nsThatCouldConnectToThis = map fst $ filter (\(_, l) -> pos `L.elem` l) $ map (id &&& connectableNeighbors b) ns

deduce b p = case allFits b p of
  [c] -> Just c
  _ -> Nothing

solve1 = cost . solve1'
solve1' b = snd . head . filter (L.null . fst) $ iterate g ([undefined], b)
  where
  g (_, b) = (new, b')
    where
    new = f b
    b' = b A.// new
  f b = mapMaybe (\(i, e) -> (i,) <$> deduce b i) . filter ((== '.') . snd) $ A.assocs b


type UF = M.Map Poi Poi

-- unsafe
--new :: UF -> Poi -> UF
new uf p = M.insert p p uf

-- why can't it infer this?
fromList :: Ord a => [a] -> M.Map a a
fromList = M.fromList . map (\x -> (x, x))

-- interesting recurring pattern here: swap args based on some comparison
--union :: UF -> Poi -> Poi -> UF
union uf p1 p2
  | l1 <= l2 = M.insert r2 r1 uf
  | otherwise = M.insert r1 r2 uf
  where
  (l1, r1) = lenRepr uf p1
  (l2, r2) = lenRepr uf p2

lenRepr uf p = (length &&& last) $ path uf p
-- this is fin(e|d)
repr uf p = last $ path uf p
len uf p = length $ path uf p
path uf p = iterFix (uf M.!) p
reprs :: Eq a => M.Map a a -> [a]
reprs = map fst . filter (uncurry (==)) . M.toList

iterFix f x = x : go x
  where
  go x
    | x' == x = []
    | otherwise = x' : go x'
    where
    x' = f x

repr' uf p = repr uf <$> (uf M.!? p)

-- this is broken af
takeUntilFixPoint :: Eq a => [a] -> [a]
takeUntilFixPoint = \case
  [] -> []
  [x] -> [x]
  [x, y] | x == y -> [x]
  xs -> unzipNext . takeWhile (uncurry (/=)) . zipNext $ xs
zipNext = uncurry zip . (id &&& drop 1)

unzipNext :: [(a, a)] -> [a]
unzipNext = \case
  [] -> []
  x:xs -> fst x : map snd (x:xs)

ufFromBoard :: Board -> UF
ufFromBoard b = doUnions $ fromList traces
  where
  traces = filter (isTrace . (b !)) $ A.indices b
  toUnion = concatMap f $ A.indices b
  doUnions uf = foldl' (\acc (x, y) -> union acc x y) uf toUnion
  f p = filter (isTrace . (b !) . snd) $ map (\v -> (p, p .+^ v)) $ connections (b ! p)
  isTrace c = c /= '.' && c /= '#'

visualUf b uf = A.array (A.bounds b) $ map (\i -> (i, f i)) $ A.indices b
  where
  rs = M.fromList $ zip (reprs uf) ['a'..'z']
  f i = case uf M.!? i of
    Just i' -> rs M.! (repr uf i')
    Nothing -> ' '

(f .: g) x y = f (g x y)

visualUf' = unparse .: visualUf

unionPairs :: Ord a => M.Map a a -> [(a, a)] -> M.Map a a
unionPairs uf = foldl' (\acc (x, y) -> union acc x y) uf

unions :: Ord a => M.Map a a -> [a] -> M.Map a a
unions uf = unionPairs uf . zipNext

solve2' b = go (ufFromBoard b) b dotIndices
  where
  dotIndices = map fst . filter ((== '.') . snd) $ A.assocs b
  go uf b [p] = pure $ b A.// [(p, fromJust $ deduce b p)] -- :D
  go uf b (p:ps) = do
    c <- allFits b p
    let rs = mapMaybe (repr' uf . (p .+^)) $ connections c
    let ok = length rs == length (L.nub $ L.sort rs)
    guard $ trace (show p <> " <- " <> show c <> " rs " <> show rs <> "\n" <> visualUf' b uf <> "\n") $ ok
    go (unions (new uf p) (p:rs)) (b A.// [(p, c)]) ps

solve2 = cost . head . solve2' . solve1'
