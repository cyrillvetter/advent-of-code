import qualified Data.Array.Unboxed as A
import Common (count, buildCharArray, subTuples, addTuples)
import Data.Maybe (mapMaybe)

type Coord = (Int, Int)
type Grid = A.UArray Coord Char

main = do
    grid <- buildCharArray <$> readFile "inputs/03.txt"
    let corners = map fst $ filter ((== '#') . snd) $ A.assocs grid
    print $ countSquares grid alignedSquare corners
    print $ countSquares grid rotSquare corners

countSquares :: Grid -> ((Coord, Coord) -> Maybe [Coord]) -> [Coord] -> Int
countSquares _ _ [] = 0
countSquares grid f (c:cs) = count (all ((== Just '#') . (grid A.!?))) (mapMaybe (f . (c,)) cs) + countSquares grid f cs

alignedSquare :: (Coord, Coord) -> Maybe [Coord]
alignedSquare (c1@(x1, y1), c2@(x2, y2)) =
    if y1 < y2 && x1 == x2
      then Nothing
      else Just [addTuples c1 v, addTuples c2 v]
    where v = (\(x, y) -> (-y, x)) $ subTuples c2 c1

rotSquare :: (Coord, Coord) -> Maybe [Coord]
rotSquare (c1@(_, y1), c2@(_, y2)) =
    if y1 < y2
      then Nothing
      else Just [addTuples c1 v, addTuples c2 v]
    where v = (\(x, y) -> (-y, x)) $ subTuples c2 c1
