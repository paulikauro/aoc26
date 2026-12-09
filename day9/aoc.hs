{-# LANGUAGE LambdaCase #-}
import Data.Array qualified as A
import Control.Arrow (second, (***))
import Data.Maybe (fromMaybe)
import Data.List qualified as L
import Linear.V2

type Coord = V2 Int

type Board = A.Array Coord Char

both f = f *** f


parse s = A.listArray (origin, V2 h w) $ filter (/= '\n') s
  where
  ls = lines s
  h = length ls
  w = length (ls !! 0)
  origin = V2 1 1

chunksOf n = \case
  [] -> []
  xs -> uncurry (:) . second (chunksOf n) . splitAt n $ xs

unparse b = unlines $ chunksOf w $ A.elems b
  where
  (_, (h, w)) = A.bounds b

baseCosts = zip "|-F7LJ" [2,3,5,7,11,13]
baseCost = fromMaybe 0 . flip L.lookup baseCosts

cost :: Board -> Int
cost b = sum . map (uncurry (*) . (posFactor *** baseCost)) . A.assocs $ b
  where
  posFactor = (+ 1) . sum . (* V2 1 1000) . subtract o
  (o, V2 h w) = A.bounds b

(!) :: Board -> Coord -> Char
b ! i = if A.inRange (A.bounds b) i then b A.! i else '#'


