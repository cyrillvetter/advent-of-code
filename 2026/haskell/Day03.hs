import qualified Data.Array.Unboxed as A
import Data.Maybe (mapMaybe)
import Common (count, buildCharArray)
import Vec2

type Grid = A.UArray Vec2 Char

main = do
    grid <- buildCharArray <$> readFile "inputs/03.txt"
    let corners = map fst $ filter ((== '#') . snd) $ A.assocs grid
    print $ countSquares grid alignedSquare corners
    print $ countSquares grid rotSquare corners

countSquares :: Grid -> ((Vec2, Vec2) -> Maybe [Vec2]) -> [Vec2] -> Int
countSquares _ _ [] = 0
countSquares grid f (c:cs) = count (all isTree) (mapMaybe (f . (c,)) cs) + countSquares grid f cs
    where isTree = (== Just '#') . (grid A.!?)

alignedSquare :: (Vec2, Vec2) -> Maybe [Vec2]
alignedSquare p@((x1, y1), (x2, y2))
    | x1 == x2 || y1 == y2 = rotSquare p
    | otherwise            = Nothing

rotSquare :: (Vec2, Vec2) -> Maybe [Vec2]
rotSquare (c1@(x1, y1), c2@(x2, y2))
    | y1 < y2   = Nothing
    | otherwise = Just [c1 + v, c2 + v]
    where v = (\(x, y) -> (-y, x)) (c2 - c1)
