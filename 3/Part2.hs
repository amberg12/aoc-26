module Main where

import qualified Data.Set as S

import Data.List (maximumBy)
import Data.Ord (comparing)

isSquare :: S.Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Bool
isSquare m (ox, oy) (dx, dy) =
  let
    a = (ox, oy)
    b = (ox + dx, oy + dy)
    c = (ox - dy, oy + dx)
    d = (ox + dx - dy, oy + dy + dx)
    lookup = (flip S.member) m
  in
    (lookup a) && (lookup b) && (lookup c) && (lookup d)

solve :: S.Set (Int, Int) -> Int
solve m =
  let
    squares = S.toList m
    maxX = fst $ maximumBy (comparing fst) squares
    maxY = snd $ maximumBy (comparing snd) squares
    vectors = liftA2 (,) [1 .. maxX] [0 .. maxY]
  in
    sum $ map (\square -> sum $ map (fromEnum . isSquare m square) vectors) squares

parseMap :: [[Char]] -> S.Set (Int, Int)
parseMap rows = S.fromList
  [ (x, y)
  | (y, row) <- zip [0 ..] rows
  , (x, '#') <- zip [0 ..] row
  ]

main :: IO ()
main = interact $ show . solve . parseMap . lines