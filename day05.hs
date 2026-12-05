#!/usr/bin/env runghc
module Main where

import Data.Char (isDigit)
import Data.Maybe (catMaybes)
import Data.Set (Set (..))
import Data.Set qualified as Set
import Numeric (showOct)
import Text.Read (readMaybe)

main = interact (unlines . sequence [part1, part2] . words . filter (`notElem` "[]"))

part1, part2 :: [String] -> String
part1 = ("Part 1: " ++) . show . buttonPresses 3
part2 = ("Part 2: " ++) . show . buttonPresses (-1)

buttonPresses limit buttons = sum $ catMaybes (readMaybe <$> go [(0, "0")] Set.empty)
  where
    go [] seen = []
    go ((n, disp) : xs) seen
      | disp `Set.member` seen = go xs seen
      | n == limit = disp : go xs seen'
      | otherwise = disp : go (xs ++ [(n + 1, button disp b) | b <- buttons]) seen'
      where
        seen' = disp `Set.insert` seen

button disp cmd
  | length output > 4 = disp
  | otherwise = output
  where
    value = if disp == "" then 0 else read disp
    output = case span isDigit cmd of
      (_, "oct") -> showOct value ""
      (_, "bksp") -> if disp == "" then "" else init disp
      (_, '*' : b) -> show (value * read b)
      (_, '/' : b) -> show (value `div` read b)
      (a : _, '-' : '>' : b : _) -> map (\a' -> if a == a' then b else a') disp
      (b, _) -> if disp == "0" then b else disp ++ b
