#!/usr/bin/env runghc
module Main where

import Data.Bifunctor (second)
import Data.Char (isDigit)
import Data.List (minimumBy)
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Ord (comparing)
import Data.Set qualified as Set

main = interact (unlines . sequence [part1] . Map.unionsWith (++) . map parse . lines)

part1 = ("Part 1: " ++) . show . center

center grid = minimumBy (comparing snd) dists
  where
    nodes = Map.keys grid
    dists = [(node, maxDist (Set.singleton node) [(node, 0)] 0) | node <- nodes]
    maxDist _ [] md = md
    maxDist seen ((node, dist) : queue) md =
      let nbrs = [n | n <- Map.findWithDefault [] node grid, n `Set.notMember` seen]
          seen' = seen <> Set.fromList nbrs
       in maxDist seen' (queue ++ [(n, dist + 1) | n <- nbrs]) (max md dist)

parse :: String -> Map.Map String [String]
parse = toGrid . second (splitOn "," . tail) . break (== '-')
  where
    toGrid (x, ys) = Map.fromListWith (++) $ concat [[(x, [y]), (y, [x])] | y <- ys]
