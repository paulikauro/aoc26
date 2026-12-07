{-# LANGUAGE LambdaCase, BlockArguments, ViewPatterns #-}

import Control.Arrow (first, second, (***), (>>>), (&&&))
import Data.Monoid (Sum(..))
import Data.Map.Strict qualified as M
import Data.List qualified as L
import Data.List.NonEmpty qualified as NEL
import Data.Tuple (swap)
import Data.Maybe (mapMaybe, catMaybes)
import Control.Applicative (asum)
import Debug.Trace (trace)
import Data.Ratio

--trace = flip const

both f = f *** f

equationize (a, i) = both M.fromList case i of
  -- a = p
  Abs p -> ([("", fst p), ('x':a, 1)], [("", snd p), ('y':a, 1)])
  -- a = b + p <=> a - b = p
  Rel b p -> ([("", fst p), ('x':a, 1), ('x':b, -1)], [("", snd p), ('y':a, 1), ('y':b, -1)])
  -- a = (b + c)/2 <=> 2a - b - c = 0
  Between b c -> ([('x':a, 2), ('x':b, -1), ('x':c, -1)], [('y':a, 2), ('y':b, -1), ('y':c, -1)])

eqToRational :: M.Map String Int -> M.Map String Rational
eqToRational = fmap fromIntegral

safeHead = fmap fst . L.uncons

eqVars = map fst . M.toList

doGjs = both (gj . map eqToRational) . unzip . map equationize

gj eqs = elim [] eqs
  where
  elim pivots eqs
    | Just ((v, k), eq) <- findPivotEq eqs =
      let
        eq' = fmap (/ k) eq
        eqs' = L.delete eq eqs
      in elim (eq' : map (elimRow v eq') pivots) $ map (elimRow v eq') eqs'
    | otherwise = pivots ++ eqs
  findPivotEq = safeHead . mapMaybe (\eq -> (, eq) <$> findPivot eq)
  findPivot = safeHead . filter (\(k, v) -> k /= "" && v /= 0) . M.toList
  handlePivot k eq = fmap (/ k) eq
  elimRow v pivot eq = case M.findWithDefault 0 v eq of
    0 -> eq
    k -> sumEq eq $ fmap (negate k *) pivot
  sumEq = M.unionWith (+)

solve2'' = (f "xX" *** f "yX") . doGjs . parse
  where
  f x = (M.! "") . head . filter ((== 1) . M.findWithDefault 0 x)

data Inst = Abs (Int, Int) | Rel String (Int, Int) | Between String String
  deriving (Show, Eq, Ord)

mkBetween = mkB Between
mkB :: (Ord a) => (a -> a -> c) -> a -> a -> c
mkB b m l = uncurry b $ sort2 (m, l)

normalizeOld insts = foldl' rename insts eqvs
  where
  rename insts' xs = map (renameInst xs) insts'
  renameInst (x:xs) = \case
    (a, Abs p) -> (ren a, Abs p)
    (a, Rel b p) -> (ren a, Rel (ren b) p)
    (a, Between b c) -> (ren a, mkBetween (ren b) (ren c))
    where
    ren n = if elem n xs then x else n
  eqvs = filter ((> 1) . length) . map snd $ M.toList $ M.fromListWith (++) $ mapMaybe processBetween insts
  processBetween = \case
    (x, Between y z) -> Just ((y, z), [x])
    _ -> Nothing

data T a = TA (Int, Int) | TR String (Int, Int) | Tbetween a a | Tetwee a a
  deriving (Show, Eq, Ord, Functor)

explode :: [(String, Inst)] -> [(String, T String)]
explode = concatMap expl
  where
  expl :: (String, Inst) -> [(String, T String)]
  expl = \case
    (a, Abs p) -> [(a, TA p)]
    (a, Rel b p) -> [(a, TR b p), (b, TR a (negateCoord p))]
    -- dont sort Tetwee inputs... it is not commutative :facepalm:
    (a, Between b c) -> [(a, mkB Tbetween b c), (b, Tetwee a c), (c, Tetwee a b)]

normalizeNew :: [(String, Inst)] -> [(String, Inst)] 
normalizeNew = loop
  where
  loop is = case nextMatch is of
    Nothing -> is
    Just (a, b) -> loop $ nobosort $ trace ("rewriting " <> a <> "->" <> b) $ map (renameP a b) is
  nobosort = L.nub . L.sort . map canon
  findMatches is = catMaybes $ matchInsts <$> is <*> is
  nextMatch = fmap fst . L.uncons . findMatches
  rename a b x = if x == a then b else x
  renameP a b (t, i) = (rename a b t, renameInst a b i)
  renameInst a b = \case
    i@(Abs _) -> i
    Rel t p -> Rel (rename a b t) p
    Between x y -> Between (rename a b x) (rename a b y)
  canon (a, i) = case i of
    Abs _ -> (a, i)
    Rel b p -> if a <= b then (a, i) else (b, Rel a (negateCoord p))
    Between b c -> if b <= c then (a, i) else (a, Between c b)
  matchInsts = curry \case
    ((a, Rel b p), (a', Rel b' p'))
      | p == p' && a == a' && b /= b' -> Just (b, b')
      | p == p' && b == b' && a /= a' -> Just (a, a')
      | p == negateCoord p' && a == b' && b /= a' -> Just (b, a')
      | p == negateCoord p' && b == a' && a /= b' -> Just (a, b')
    ((a, Between b c), (a', Between b' c'))
      | a == a' && b == b' && c /= c' -> Just (c, c')
      | a == a' && b /= b' && c == c' -> Just (b, b')
      | a == a' && b == c' && c /= b' -> Just (c, b')
      | a == a' && b /= c' && c == b' -> Just (b, c')
      | a /= a' && b == b' && c == c' -> Just (a, a')
      | a /= a' && b == c' && c == b' -> Just (a, a')
    _ -> Nothing

solve2new :: [(String, Inst)] -> [M.Map String (Int, Int)]
solve2new is = iterate go M.empty
  where
  go m = foldl' f m is
  f m = \case
    (a, Abs p) -> case m M.!? a of
      Nothing -> M.insert a p m
      _ -> m
    (a, Rel b p) -> case (m M.!? a, m M.!? b) of
      (Just ap, Nothing) -> M.insert b (displace (negateCoord p) ap) m
      (Nothing, Just bp) -> M.insert a (displace p bp) m
      _ -> m
    (a, Between b c) -> case (m M.!? a, m M.!? b, m M.!? c) of
      (Just ap, Just bp, Nothing) -> M.insert c (etwee ap bp) m
      (Just ap, Nothing, Just cp) -> M.insert b (etwee ap cp) m
      (Nothing, Just bp, Just cp) -> M.insert a (between bp cp) m
      _ -> m

-- this isn't guaranteed to preserve X but it worked on my machine.
normalize ts = (rm, map (renameP rm) is)
  where
  eqvs = M.toList $ M.fromListWith NEL.append $ map (second NEL.singleton . swap) ts
  (rm, is) = foldl' f (M.empty, []) eqvs
  f (rm, is) (i, names) = (rm', renameP rm' (name, i):is)
    where
    name :: String
    name = head $ NEL.filter (`M.notMember` rm) names
    rm' = M.union rm $ M.fromList $ map (, name) (NEL.toList names)
  rename rm x = M.findWithDefault x x rm
  renameP rm (a, b) = (rename rm a, fmap (rename rm) b)

part2prep = normalize . explode . parse

solve2' rules = iterate f M.empty
  where
  f m = foldl' g m rules
  g m (a, inst) = case inst of
    TA p -> M.insert a p m
    TR b p -> case m M.!? b of
      Nothing -> m
      Just bp -> trace ("rule: " <> a <> "(" <> show (displace p bp) <> ")" <> " <- " <> show inst <> " (" <> show bp <> ")") $ M.insert a (displace p bp) m
    Tbetween b c -> case (,) <$> m M.!? b <*> m M.!? c of
      Nothing -> m
      Just (bp, cp) -> trace ("rule: " <> a <> "(" <> show (between bp cp) <> ")" <> " <- " <> show inst <> " (" <> show bp <> " " <> show cp <> ")") $ M.insert a (between bp cp) m
    Tetwee b c -> case (,) <$> m M.!? b <*> m M.!? c of
      Nothing -> m
      Just (bp, cp) -> trace ("rule: " <> a <> "(" <> show (etwee bp cp) <> ")" <> " <- " <> show inst <> " (" <> show bp <> " " <> show cp <> ")") $ M.insert a (etwee bp cp) m

parse = map parseInst . lines
  where
  parseInst = words >>> \case
    [n, "is", "at", coords] -> (n, Abs $ parseCoords coords)
    [n, "is", displ, "from", m] -> (n, Rel m $ parseCoords displ)
    [n, "is", "between", m, "and", l] -> (n, mkBetween m l)

parseCoords :: String -> (Int, Int)
parseCoords = both read . second tail . break (== ',') . filter (/= '+')

displace (x, y) (a, b) = (x + a, y + b)
-- no overflow risk
between (x, y) (a, b) = ((x + a) `div` 2, (y + b) `div` 2)
-- s(tart), b(etween), e(end)
etween b e = etwee b e
betwee b s = etwee b s
etwee (bx, by) (x, y) = (2*bx - x, 2*by - y)

solve1 (M.fromList -> m) = go "SHOVEL"
  where
  go n = case m M.! n of
    Abs p -> p
    Rel v p -> displace p (go v)
    Between v u -> between (go v) (go u)

{-
solve2' (M.fromList -> m) = go "X"
  where
  go n = case m M.! n of
    Abs p -> pure p
    Rel v p -> displace p <$> (go v)
    Between v u ->
-}
zipWithNext = uncurry zip . (id &&& drop 1)

sort2 p@(a, b)
  | a <= b = p
  | otherwise = (b, a)

negateCoord = both negate
{-
-- this drops the initial iteration :/
solve2 insts = map snd . takeWhile (uncurry (/=) . both M.size) . zipWithNext $ iterate next init
  where
  insts' = concatMap processInst insts ++ betweens
  betweens = map (\((y, z), xs) -> (head xs, Between' y z xs)) $ M.toList $ M.fromListWith (++) $ mapMaybe processBetween insts
  processBetween = \case
    (x, Between y z) -> Just ((y, z), [x])
    _ -> Nothing
  processInst = \case
    i@(x, Rel y p) -> [i, (y, Rel x (negateCoord p))]
    i -> pure i
  (facts, rules) = L.partition (isAbs . snd) insts'
  isAbs = \case
    Abs _ -> True
    _ -> False
  init = M.fromList $ map (\(x, Abs p) -> (x, p)) facts
  next m = foldl' tryInst m rules
  tryInst :: M.Map String (Int, Int) -> (String, Inst) -> M.Map String (Int, Int)
  tryInst m = \case
    (t, Rel v p) -> case m M.!? v of
      Nothing -> m
      Just coords -> M.insert t (displace coords p) m
    (t, Between' v u xs) -> case (,) <$> (m M.!? v) <*> (m M.!? u) of
      Just (v', u') -> M.union m $ M.fromList $ map (\x -> (x, between v' u')) xs
      Nothing -> case asum $ map (m M.!?) xs of
        Nothing -> m
        Just k -> let m' = M.union m $ M.fromList $ map (\x -> (x, k)) xs in case (m M.!? v, m M.!? u) of
          (Just v', _) -> M.insert u (betwee k v') m'
          (_, Just u') -> M.insert v (etween k u') m'
          _ -> m'
    _ -> m
-}
