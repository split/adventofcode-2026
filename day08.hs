#!/usr/bin/env runghc
module Main where

import Data.Bifunctor (first)

main = interact (unlines . sequence [part1, part2] . parse)

part1, part2 :: (String, Int, Int) -> String
part1 = ("Part 1: " ++) . pw
part2 = ("Part 2: " ++) . pw . first (+ 100000000000000)

pw (seed, start, len) = [at (start + p - 1) | p <- [0 .. len - 1]]
  where
    n = length seed
    at i
      | i < n = seed !! i
      | otherwise = at (2 * k - j - 2)
      where
        (k, j) = chunk (i - n) 1

    chunk j k
      | j < k = (k, j)
      | otherwise = chunk (j - k) (k + 1)

parse :: String -> (String, Int, Int)
parse input = (a, read b, read c)
  where
    [a, b, c] = drop 2 . dropWhile (/= ':') <$> lines input
