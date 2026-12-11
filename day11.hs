#!/usr/bin/env runghc
module Main where

import Debug.Trace

main = interact (unlines . sequence [part1] . map words . lines)

part1 = ("Part 1: " ++) . show . foldl exec 2026

exec :: Int -> [String] -> Int
exec acc cmd = case drop 2 cmd of
  [_, _, _, "if", _, ">", y] -> if acc > read y then exec acc (take 5 cmd) else acc
  [_, _, _, "if", _, "<", y] -> if acc < read y then exec acc (take 5 cmd) else acc
  [_, "+", x] -> acc + read x
  [x, "-", _] -> read x - acc
  o -> traceShow ("WTF", o) acc
