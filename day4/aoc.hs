{-# LANGUAGE LambdaCase, BlockArguments, ViewPatterns #-}
import Control.Arrow ((&&&), second)
import Data.List (transpose, nub)

matches, matchesProg :: String -> String -> Bool
matches broken = and . zipWith (\b g -> b == '?' || b == g) broken
matchesProg broken = matches broken . cycle

insts :: String
insts = "roygbv"

genProgsN :: Integer -> [String]
genProgsN = \case
  0 -> pure ""
  n -> (:) <$> insts <*> genProgsN (n - 1)

allProgs :: [(Integer, String)]
allProgs = concatMap (\n -> map (n,) $ genProgsN n) [1..]

parse1 = lines

solve1barcode :: String -> Integer
solve1barcode broken = fst . head . filter (matchesProg broken . snd) $ allProgs

solve1 = sum . map solve1barcode . parse1

parse2 = filter (/= '\n')

windows :: Int -> [a] -> [[a]]
windows n [] = []
windows n xs = uncurry (:) $ second (windows n) $ splitAt n xs

instsCompatible :: String -> Bool
instsCompatible = (<= 1) . length . nub . filter (/= '?')

isOk :: Int -> String -> Bool
isOk n = all instsCompatible . transpose . windows n

solve2 :: String -> Int
solve2 (parse2 -> s) = head $ filter (flip isOk s) [1..]

-- much faster than solve1 xd
solve1' = sum . map solve2 . parse1

