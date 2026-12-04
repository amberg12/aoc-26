module Main where

import qualified Data.Map.Strict as M

import Data.List (sortOn)

incMap :: Int -> M.Map Int Int -> M.Map Int Int
incMap x m = case M.lookup x m of
  Just num -> M.insert x (num + 1) m
  Nothing  -> M.insert x 1 m

frequencyMap :: [Int] -> M.Map Int Int
frequencyMap = foldl (flip incMap) M.empty

topN :: Int -> M.Map Int Int -> [Int]
topN n = map fst . take n . reverse . sortOn snd . M.toList

main :: IO ()
main = interact $ show . product . topN 3 . frequencyMap . map read . lines