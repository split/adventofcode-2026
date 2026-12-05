#!/usr/bin/env runghc
module Main where

import Data.List (find, intercalate)
import Data.Maybe (mapMaybe, maybe)
import Data.Set qualified as Set

main = interact (unlines . sequence [part1, part2] . lines)

part1 = ("Part 1: " ++) . show . sum . map length . mapMaybe cost

part2 = ("Part 2: " ++) . show . maybe 0 length . cost . intercalate ""

cost = find match . map (map (Set.fromList . filter (/= '?'))) . partitions
  where
    match = all (<= 1) . map Set.size

partitions xs = [[takeEvery n (drop i xs) | i <- [0 .. n - 1]] | n <- [1 .. length xs]]
  where
    takeEvery _ [] = []
    takeEvery n (x : xs) = x : takeEvery n (drop (n - 1) xs)
