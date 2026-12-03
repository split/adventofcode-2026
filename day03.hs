#!/usr/bin/env runghc
module Main where
import Data.Set (Set)
import qualified Data.Set as Set

main = interact (unlines . sequence [part1, part2] . trees)

part1 = ("Part 1: " ++) . show . length . squares (const 0)
part2 = ("Part 2: " ++) . show . length . squares pred

squares fn forest = [sq | p <- Set.toList forest, s <- [1 .. size], sq <- corners p s fn, sq `Set.isSubsetOf` forest]
  where
    size = foldr (max . uncurry max) 0 forest

corners p@(x, y) s fn = [Set.fromList [p, (x + s - r, y + r), (x + s - 2 * r, y + s), (x - r, y + s - r)] | r <- [0 .. fn s]]

trees input = Set.fromList [(x, y) | (y, cols) <- zip [0..] (lines input), (x, v) <- zip [0..] cols, v == '#']
