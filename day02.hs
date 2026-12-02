#!/usr/bin/env runghc
module Main where
import Control.Monad (ap)
import Data.List (elemIndex, sortOn)
import Data.Ord (Down(..))
import Data.Maybe (mapMaybe)

waypoints = "roygbv"
n = length waypoints

main = interact (unlines . sequence [part1, part2] . mapMaybe (`elemIndex` waypoints))

part1 = ("Part 1: " ++) . show . dist
part2 = ("Part 2: " ++) . show . dist . sortOn (Down . follow 0)


dist = sum . ap (zipWith follow . (0:)) id
follow s e = (e - s - 1) `mod` n + 1
