import qualified Data.Array.Unboxed as A
import Data.Maybe (mapMaybe)
import Common (count, buildCharArray, subTuples, addTuples)

type Coord = (Int, Int)
type Grid = A.UArray Coord Char

main = do
    grid <- buildCharArray <$> readFile "inputs/03.txt"
    let corners = map fst $ filter ((== '#') . snd) $ A.assocs grid
    print $ countSquares grid alignedSquare corners
    print $ countSquares grid rotSquare corners

countSquares :: Grid -> ((Coord, Coord) -> Maybe [Coord]) -> [Coord] -> Int
countSquares _ _ [] = 0
countSquares grid f (c:cs) = count (all isTree) (mapMaybe (f . (c,)) cs) + countSquares grid f cs
    where isTree = (== Just '#') . (grid A.!?)

alignedSquare :: (Coord, Coord) -> Maybe [Coord]
alignedSquare p@((x1, y1), (x2, y2))
    | x1 == x2 || y1 == y2 = rotSquare p
    | otherwise            = Nothing

rotSquare :: (Coord, Coord) -> Maybe [Coord]
rotSquare (c1@(x1, y1), c2@(x2, y2))
    | y1 < y2   = Nothing
    | otherwise = Just [addTuples c1 v, addTuples c2 v]
    where v = (\(x, y) -> (-y, x)) $ subTuples c2 c1
