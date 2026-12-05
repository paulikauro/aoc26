{-# LANGUAGE LambdaCase, BlockArguments #-}
import Data.List (unfoldr, sortOn)
import Control.Monad (replicateM)
import Data.Foldable (traverse_)
import Data.Set qualified as S
import Control.Arrow ((&&&))

data Button = Append Integer | Mul Integer | Div Integer | Replace Integer Integer | Oct | Bksp
  deriving (Show)

parse :: String -> [Button]
parse = map parseBtn . map strip . words
  where
  parseBtn = \case
    n:[] -> Append (r n)
    '*':n:[] -> Mul (r n)
    '/':n:[] -> Div (r n)
    a:'-':'>':b:[] -> Replace (r a) (r b)
    "oct" -> Oct
    "bksp" -> Bksp
    _ -> error "bad input"
  r = read . pure
  strip = drop 1 . dropLast 1
  dropLast n = reverse . drop n . reverse -- :rofl:

digits' :: Integer -> Integer -> [Integer]
digits' base = unfoldr \case
  0 -> Nothing
  n -> Just (n `mod` base, n `quot` base)

digits b = \case
  0 -> [0]
  n -> digits' b n

undigits :: Integer -> [Integer] -> Integer
undigits base = foldr (\x acc -> base * acc + x) 0

runBtn :: Integer -> Button -> Integer
runBtn n = \case
  Append x -> 10 * n + x
  Mul x -> n * x
  Div x -> n `quot` x
  Replace a b -> undigits 10 . map (\x -> if x == a then b else x) . digits 10 $ n
  Oct -> undigits 10 . digits 8 $ n
  Bksp -> undigits 10 . drop 1 . digits 10 $ n

f .: g = \x y -> f (g x y)
runBtn' = min 9999 .: runBtn

runBtns :: [Button] -> Integer
runBtns = foldl' runBtn' 0

nButtons btns n = replicateM n btns
allButtons btns = map (nButtons btns) [0..]

solve1 = sum . S.toList . S.fromList . map runBtns . concat . take 4 . allButtons

iter2 btns (all, new) = (all', new')
  where
  all' = S.union all new
  new' = (S.fromList $ runBtn' <$> S.toList new <*> btns) `S.difference` all'

solve2 btns = sum . S.toList . fst . head . filter (S.null . snd) $ iterate (iter2 btns) (S.empty, S.singleton 0)



