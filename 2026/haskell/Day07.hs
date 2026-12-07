import qualified Data.Map as M
import Data.List.Split (splitOn)
import Vec2

type Loc = String
data Instr = Abs Vec2
           | Rel Vec2 Loc
           | Bet Loc Loc
           deriving (Show)
type Map = M.Map Loc Instr

main = do
    map <- M.fromList . map (parse . words) . lines <$> readFile "inputs/07.txt"
    print $ find map "SHOVEL"

find :: Map -> Loc -> Vec2
find m loc = case m M.! loc of
    Abs v   -> v
    Rel v l -> v + find m l
    Bet a b -> (find m a + find m b) `divT` 2

parse :: [String] -> (Loc, Instr)
parse [l,"is","at",v] = (l, Abs (readVec v))
parse [l,"is",v,"from",o] = (l, Rel (readVec v) o)
parse [l,"is","between",x,"and",y] = (l, Bet x y)

readVec :: String -> Vec2
readVec s = let [x,y] = splitOn "," s in (toInt x, toInt y)
    where
        toInt ('+':ds) = read ds
        toInt ds       = read ds
