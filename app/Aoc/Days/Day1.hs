module Aoc.Days.Day1 (day1) where

import Aoc.Answer (Day (..), Parser, mkPart)
import Control.Arrow ((&&&))
import Data.List (group, sort, sortBy)
import Data.Ord (Down (Down), comparing)
import Text.Megaparsec (sepEndBy)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer (decimal)

data FrequencyOrder = Least | Most

part1 :: [Int] -> Int
part1 = topKMultiplied Most

part2 :: [Int] -> Int
part2 = topKMultiplied Least

topKMultiplied :: FrequencyOrder -> [Int] -> Int
topKMultiplied order = foldl' (*) 1 . map fst . take 3 . sortBy cmp . frequencies
  where
    cmp = case order of
      Least -> comparing snd
      Most -> comparing (Down . snd)

frequencies :: [Int] -> [(Int, Int)]
frequencies = map (head &&& length) . group . sort

parser :: Parser [Int]
parser = decimal `sepEndBy` char '\n'

day1 :: Day
day1 =
  Day
    1
    "data/day1.txt"
    [ mkPart 1 parser part1,
      mkPart 2 parser part2
    ]
