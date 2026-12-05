module Main where

import Data.List (elemIndex)
import Data.Maybe (fromJust)

sample1 = "roygbv"

sample2 = "vbgyor"

sample3 = "vvvvvv"

roygbv :: [Char]
roygbv = "roygbv"

distance :: Char -> Char -> Int
distance src dst = case (dstIndex - srcIndex + length roygbv) `mod` length roygbv of
    0 -> 6
    n -> n
  where
    srcIndex = fromJust $ elemIndex src roygbv
    dstIndex = fromJust $ elemIndex dst roygbv

solve :: [Char] -> Int
solve xs = sum $ zipWith distance ys (drop 1 ys)
  where
    ys = 'r':xs

main :: IO ()
main = interact $ show . solve