#!/usr/bin/env runghc
module Main where
import Control.Arrow ((&&&))
import Data.List (group, sort, sortOn)
import Data.Ord (Down(..))

main = interact (unlines . sequence [part1, part2] . lines)

part1 = ("Part 1: " ++) . show . product . take 3 . common Down

part2 = ("Part 2: " ++) . show . product . take 3 . common id

common ord = map fst . sortOn (ord . snd) . map ((read . head) &&& length) . group . sort
