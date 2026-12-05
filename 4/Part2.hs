module Main where

data BarcodeChar
  = Legible Char
  | Illegible
  deriving (Show)

instance Eq BarcodeChar where
  (Legible a) == (Legible b) = a == b
  _ == _                     = True

isIllegible :: BarcodeChar -> Bool
isIllegible Illegible = True
isIllegible _         = False

type BarcodeString = [BarcodeChar]

parseBarcode :: String -> BarcodeString
parseBarcode = map convert
  where
    convert '?' = Illegible
    convert c   = Legible c

isValidBarcode :: BarcodeString -> BarcodeString -> Bool
isValidBarcode base test = (==) base $ take baseLength $ cycle test
  where
    baseLength = length base

findSolution :: BarcodeString -> Int
findSolution input = head $ dropWhile (\l -> (==) False $ hasSolution l) [1 ..]
  where
    hasSolution :: Int -> Bool
    hasSolution cycleLength = isValidBarcode input $ map (\n -> findNth n cycleLength) [0 .. cycleLength - 1]

    findNth :: Int -> Int -> BarcodeChar
    findNth n cycleLength = if isIllegible (input !! n)
      then findNth (n + cycleLength) cycleLength
      else input !! n

main :: IO ()
main = interact $ show . findSolution . parseBarcode . concat . lines