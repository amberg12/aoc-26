data MapTile
  = Tree
  | EmptyTile
  deriving (Eq)

type Map = [[MapTile]]

map1 = parseMap $ "#.#.#\n" ++ ".....\n" ++ "#.#.#\n" ++ ".....\n" ++ "#.#.#\n"

parseMap :: String -> Map
parseMap = map (map parseTile) . lines
  where
    parseTile '#' = Tree
    parseTile '.' = EmptyTile
    parseTile _   = undefined

isSquare :: Map -> (Int, Int) -> Int -> Bool
isSquare m (x, y) size
  | x + size >= mapLength = False
  | y + size >= mapHeight = False
  | otherwise = a && b && c && d
  where
    mapLength = length $ m !! 0
    mapHeight = length m
    a = (m !! y !! x) == Tree
    b = (m !! y !! (x + size)) == Tree
    c = (m !! (y + size) !! x) == Tree
    d = (m !! (y + size) !! (x + size)) == Tree

solve :: Map -> Int
solve m = 
  sum $ map (\(x, y, s) -> fromEnum $ isSquare m (x, y) s) xys
  where xys = [(x, y, s) | x <- [0 .. length m]
                         , y <- [0 .. length $ head m]
                         , s <- [1 .. (max (length m) (length $ head m))]]

main :: IO ()
main = interact $ show . solve . parseMap