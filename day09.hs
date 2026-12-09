#!/usr/bin/env runghc
module Main where

import Control.Monad
import Data.List
import Data.Map qualified as M
import Data.Maybe
import Data.Set (Set (..))
import Data.Set qualified as S

data Dir = A | R | B | L deriving (Eq, Ord, Show, Enum, Bounded)

data Trace = Broken | Trace {symb :: Char, conn :: Set Dir, ms :: Int}
  deriving (Show, Eq)

type Graph = M.Map (Int, Int) Trace

main = interact (unlines . sequence [part1] . graph . lines)

part1 = ("Part 1: " ++) . show . sum . M.mapWithKey factor . improve

improve g = if g == g' then g else improve g'
  where
    g' = M.mapWithKey (\p t -> case t of Broken -> fromMaybe t $ fill p; _ -> t) g

    fill p = case filter fits traces of
      [t] -> Just t
      _ -> Nothing
      where
        fits t = all (fitsDir t) [minBound .. maxBound]
        fitsDir t dir = case move p dir `M.lookup` g of
          Nothing -> dir `S.notMember` conn t
          Just Broken -> True
          Just neighbor ->
            (dir `S.member` conn t) == (opposite dir `S.member` conn neighbor)

factor (x, y) t = case t of
  Broken -> 0
  t -> ms t * (1 + y + x * 1000)

-- . is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
traces =
  [ -- \| is a vertical trace. It connects to the tiles above and below it.
    Trace '|' (A ~ B) 2,
    -- - is a horizontal trace. It connects to its left and right.
    Trace '-' (L ~ R) 3,
    -- The last four types of tiles are all corner-shaped traces:
    --   F connects to the tile below it and the tile to the right.
    Trace 'F' (B ~ R) 5,
    --   7 connects to the tile below it and the tile to the left.
    Trace '7' (B ~ L) 7,
    --   L connects to the tile above it and the tile to the right.
    Trace 'L' (A ~ R) 11,
    --   J connects to the tile above it and the tile to the left.
    Trace 'J' (A ~ L) 13
  ]

trace '.' = Broken
trace c = fromJust (find ((== c) . symb) traces)

opposite d = toEnum ((fromEnum d + 2) `mod` 4)

move (x, y) d = case d of
  A -> (x, y - 1)
  R -> (x + 1, y)
  B -> (x, y + 1)
  L -> (x - 1, y)

(~) :: Dir -> Dir -> Set Dir
a ~ b = S.fromList [a, b]

-- # is an obstruction; no traces can pass through this tile.
graph :: [String] -> Graph
graph rows = M.fromList [((x, y), trace c) | (y, row) <- zip [0 ..] rows, (x, c) <- zip [0 ..] row, c /= '#']
