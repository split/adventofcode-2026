#!/usr/bin/env runghc
module Main where

main = interact (unlines . sequence [part1] . parse)

part1 = ("Part 1: " ++) . pw

pw (seed, start, len) = take len . drop (start - 1) $ grow 1 seed
  where
    grow step s
      | length s > start + len = s
      | otherwise = grow (step + 1) (s ++ reverse (take step (drop (step - 1) s)))

parse :: String -> (String, Int, Int)
parse input = (a, read b, read c)
  where
    [a, b, c] = drop 2 . dropWhile (/= ':') <$> lines input
