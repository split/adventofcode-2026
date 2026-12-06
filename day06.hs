#!/usr/bin/env runghc
module Main where

import Data.Bifunctor (second)
import Data.List (minimumBy)
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Ord (comparing)
import Data.Set qualified as Set

main = interact (unlines . sequence [part1, part2] . Map.unionsWith (++) . map parse . lines)

part1 = ("Part 1: " ++) . fst . minimumBy (comparing snd) . maxDists
  where
    maxDists grid = [(node, maximum (map snd $ dists node grid)) | node <- Map.keys grid]

part2 = ("Part 2: " ++) . show . head . triangulate

triangulate grid = [target | target <- locate (constraints target), all (possibleCorner target) (corners grid)]
  where
    (target, known) = if Map.size grid > 10 then ("2026", knownR) else ("7", knownE)
    constraints node = [(point, ds Map.! node) | (point, ds) <- anchors]
    anchors = [(point, Map.fromList (dists node grid)) | (point, node) <- known]
    targetDists = Map.fromList (dists target grid)
    possibleCorner target corner = not . null $ locate ((target, targetDists Map.! corner) : constraints corner)
    corners = Map.keys . Map.filter ((== 2) . length)

locate [] = []
locate bs@(((x, y), d) : _) =
  [ (x', y')
    | x' <- [x - d .. x + d],
      y' <- [y - d .. y + d],
      all (\(p, n) -> manhattan (x', y') p == n) bs
  ]

manhattan (x, y) (x', y') = abs (x - x') + abs (y - y')

dists node grid = go (Set.singleton node) [(node, 0)] []
  where
    go _ [] md = md
    go seen (s@(node, dist) : queue) md =
      let nbrs = [n | n <- Map.findWithDefault [] node grid, n `Set.notMember` seen]
          seen' = seen <> Set.fromList nbrs
       in go seen' (queue ++ [(n, dist + 1) | n <- nbrs]) (s : md)

parse :: String -> Map.Map String [String]
parse = toGrid . second (splitOn "," . tail) . break (== '-')
  where
    toGrid (x, ys) = Map.fromListWith (++) $ concat [[(x, [y]), (y, [x])] | y <- ys]

knownE, knownR :: [((Int, Int), String)]
knownE = [((11, 20), "1"), ((10, 22), "2"), ((12, 20), "3")]
knownR = [((47, 30), "1"), ((29, 59), "2"), ((56, 35), "3")]
