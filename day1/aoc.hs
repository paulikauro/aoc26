{-# LANGUAGE TupleSections #-}
import Data.Map.Strict qualified as M
import Data.List (sortOn)
import Data.Ord (comparing, Down(..))

parse = map (read :: String -> Int) . lines
solve f = product . map fst . take 3 . sortOn (f . snd) . tally
tally = M.toList . M.fromListWith (+) . map (, 1)

solve1 = solve Down
solve2 = solve id

