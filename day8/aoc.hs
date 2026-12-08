{-# LANGUAGE ViewPatterns #-}
import Control.Arrow ((***), second)
import Data.List (tails)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)

both f = f *** f

parse :: String -> (String, (Int, Int))
parse = (\[a, b, c] -> (a, both read (b, c))) . map (last . words) . lines

solve1 (seed, (start, len)) = take len $ drop (start - 1) s
  where
  s = seed ++ concat (map reverse $ zipWith take [1..] (tails s))

part2offset :: Integer
part2offset = 100000000000000
lim = part2offset + 5000

triNums :: M.Map Integer Integer
triNums = M.fromAscList $ takeWhile ((< lim) . fst) $ zip (scanl (+) 0 [1..]) [0..]

reduceIdx :: Integer -> Integer -> Integer
reduceIdx seedLen i
  | i < seedLen = i
  | otherwise = reduceIdx seedLen reduced
  where
  triIdx = i - seedLen
  -- inc input idx because it is 0-based
  (binStart, binIdx) = fromJust . (`M.lookupLT` triNums) $ triIdx + 1
  idxInBin = triIdx - binStart
  -- binIdx 0-based <=> binIdx = binLen - 1
  revInBin = binIdx - idxInBin
  reduced = binIdx + revInBin

solve2 (seed, (start, len)) = map ((seed !!) . fromIntegral . reduceIdx seedLen) $ take len $ [fromIntegral start+part2offset-1..]
  where
  seedLen = fromIntegral $ length seed


