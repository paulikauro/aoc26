{-# LANGUAGE TupleSections #-}
import Data.Map.Strict qualified as M
import Data.List (sortBy)
import Data.Ord (comparing, Down(..))

-- hahahahaha
solve2 = product . map fst . take 3 . reverse . solveCommon
solve1 = product . map fst . take 3 . solveCommon
solveCommon = sortBy (comparing (Down . snd)) . M.toList . M.fromListWith (+) . map (, 1)
parse = map (read :: String -> Int) . lines
main = interact (show . solve1 . parse)

