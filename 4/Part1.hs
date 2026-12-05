module Main where

data BarcodeChar
  = Legible Char
  | Illegible
  deriving (Show)

instance Eq BarcodeChar where
  (Legible a) == (Legible b) = a == b
  _ == _                     = True

type BarcodeString = [BarcodeChar]

potentialChars :: [Char]
potentialChars = "roygbv"

potentialInstructions :: [BarcodeString]
potentialInstructions = concatMap potentialInstructionsN [1 ..]
  where
    potentialInstructionsN :: Int -> [BarcodeString]
    potentialInstructionsN 0 = [[]]
    potentialInstructionsN n = liftA2 (++) (map (pure . Legible) potentialChars) (potentialInstructionsN $ n - 1)

parseBarcode :: String -> BarcodeString
parseBarcode = map convert
  where
    convert '?' = Illegible
    convert c   = Legible c

isValidBarcode :: BarcodeString -> BarcodeString -> Bool
isValidBarcode base test = (==) base $ take baseLength $ cycle test
  where
    baseLength = length base

findSolution :: BarcodeString -> BarcodeString
findSolution input
  | isValidBarcode input [Legible 'r'] = [Legible 'r']
  | otherwise = head $ dropWhile (\candidate -> (isValidBarcode input candidate) == False) potentialInstructions 

main :: IO ()
main = interact $ show . sum . map (length . findSolution . parseBarcode) . lines