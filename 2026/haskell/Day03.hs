import qualified Data.Array.Unboxed as A
import Common (buildCharArray)

type Coord = (Int, Int)
type Grid = A.UArray Coord Char

main = do
    grid <- buildCharArray <$> readFile "inputs/03.txt"
    print $ sum $ map (countSquares grid 1) $ corners grid

corners :: Grid -> [Coord]
corners = map fst . filter ((== '#') . snd) . A.assocs

countSquares :: Grid -> Int -> Coord -> Int
countSquares grid size (x, y) = length $ filter (all (== Just '#') . map (grid A.!?) . (`square` (x, y))) [1..b]
    where (_, (b, _)) = A.bounds grid

square :: Int -> Coord -> [Coord]
square size (x, y) = [(x, y), (x + size, y), (x, y + size), (x + size, y + size)]
