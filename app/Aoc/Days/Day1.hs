module Aoc.Days.Day1 (day1) where

import Aoc.Answer (Day (..), Parser, mkPart)
import Control.Arrow ((&&&))
import Data.List (group, sort, sortOn)
import Data.Ord (Down (Down))
import Text.Megaparsec (sepEndBy)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer (decimal)

part1 :: [Int] -> Int
part1 = productOfTop3 . sortOn (Down . snd) . frequencies

part2 :: [Int] -> Int
part2 = productOfTop3 . sortOn snd . frequencies

productOfTop3 :: [(Int, Int)] -> Int
productOfTop3 = product . map fst . take 3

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
