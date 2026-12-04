module Aoc.Days.Day2 (day2) where

import Aoc.Answer (Day (Day), Parser, mkPart)
import Data.Foldable (maximumBy)
import Data.Map (Map)
import Data.Map qualified as M
import Data.Map qualified as Map
import Data.Ord (comparing)
import Text.Megaparsec (choice, eof, many)
import Text.Megaparsec.Char (char, space)

data Color = R | O | Y | G | B | V
  deriving (Eq, Enum, Ord)

-- Note on this: The general formula for the forward distance in a circular set of values is
-- (end - start + set size) % set size. However in this specific case, if end and start are the same we count that as a
-- full forward rotation.
distance :: Color -> Color -> Int
distance c1 c2 =
  if c1 == c2
    then 6
    else
      (fromEnum c2 - fromEnum c1 + 6) `mod` 6

part1 :: [Color] -> Int
part1 colors = sum $ zipWith distance (R : colors) colors

part2 :: [Color] -> Int
part2 = getLongestPath . frequencyMap

getLongestPath :: Map Color Int -> Int
getLongestPath = getLongestPath' 0 R
  where
    getLongestPath' :: Int -> Color -> Map Color Int -> Int
    getLongestPath' x cur m
      | M.null m = x
      | otherwise = getLongestPath' (x + distance cur furthest) furthest (M.update (\n -> if n <= 1 then Nothing else Just $ n - 1) furthest m)
      where
        furthest = maximumBy (comparing $ distance cur) $ M.keys m

frequencyMap :: [Color] -> Map Color Int
frequencyMap = foldl' (\m c -> Map.insertWith (+) c 1 m) M.empty

parser :: Parser [Color]
parser = many color <* space <* eof

color :: Parser Color
color =
  choice
    [ R <$ char 'r',
      O <$ char 'o',
      Y <$ char 'y',
      G <$ char 'g',
      B <$ char 'b',
      V <$ char 'v'
    ]

day2 :: Day
day2 =
  Day
    2
    "data/day2.txt"
    [ mkPart 1 parser part1,
      mkPart 2 parser part2
    ]
