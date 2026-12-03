{-# LANGUAGE LambdaCase, BlockArguments #-}
import Data.List (cycle, sortBy)
import Data.Ord (comparing)
import Data.Map.Strict qualified as M
import Control.Arrow ((&&&))

-- better solution starts here

roygbv = "roygbv"
-- mmmmodulus
mmm = length roygbv
intFromColor = (M.!) $ M.fromList $ zip roygbv [0..]

betterParse = filter (/= '\n')

betterRobot :: String -> Int
betterRobot = foldl' f 0 . map intFromColor
  where
  f waypoint instruction = waypoint + dist waypoint instruction

-- distance from [waypoint] to the next [color]-colored waypoint
dist waypoint color = z $ (color - waypoint) `mod` mmm
  where
  z x = if x == 0 then mmm else x

betterPart1 = betterRobot . betterParse

-- couldn't bother to optimize it further
betterPart2 input = betterRobot prog
  where
  colors = "rvbgyo"
  progMap = M.fromListWith (+) $ map (, 1) . betterParse $ input
  prog = concatMap (\c -> replicate (M.findWithDefault 0 c progMap) c) colors

-- trash solution starts here

-- starts at o because that's the next one
waypoint = "oygbvr"
waypoints = cycle waypoint

robot :: (String, String) -> Int
robot = \case
  (_, []) -> 0
  (w:ws, p:ps) -> 1 + robot if w == p then (ws, ps) else (ws, p:ps)
  ([], _) -> error "finite waypoint string"

solve1 = robot . (waypoints,) . filter (/= '\n')

revpoint = reverse waypoint

-- hyi
rotAt c acc = \case
  [] -> acc
  x:xs -> if c == x then (x:xs) ++ acc else rotAt c (x:acc) xs

options = M.fromList $ map (\w -> (w, rotAt w [] revpoint)) waypoint

-- bad, doesn't even work
solve2 = go waypoints 0 . M.fromListWith (+) . map (, 1) . filter (/= '\n')
  where
  go _ n m | M.null m = n
  go (w:ws) n m = select 6 (options M.! w) m
    where
    select d (o:os) m = case m M.!? o of
      Just k -> go ws d (dec k m o)
      Nothing -> select (d - 1) os m
  dec 1 m o = M.delete o m
  dec k m o = M.insert o (k - 1) m

-- rvbgyo
-- easy
solve2' = solve1 . sortBy (comparing i) . filter (/= '\n')
  where
  i = \case
    'r' -> 1
    'v' -> 2
    'b' -> 3
    'g' -> 4
    'y' -> 5
    'o' -> 6

