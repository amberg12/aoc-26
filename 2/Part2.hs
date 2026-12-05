module Main where

roygbv = "roygbv"

countElem1 :: Eq a => [a] -> a -> Int
countElem1 xs e = length $ filter (== e) xs

solve :: [Char] -> Int
solve xs = 31 + 6 * instructionSum
  where
    instructionSum = sum $ map (\x -> (countElem1 xs x) - 1) roygbv

main = interact $ show . solve