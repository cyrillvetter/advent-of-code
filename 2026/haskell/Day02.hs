import Data.List (elemIndex, sortOn)
import Data.Maybe (fromJust)

colors  = "roygbv"

main = do
    input <- readFile "inputs/02.txt"
    print $ walk ('r' : input)
    print $ walk ('r' : sortOn (colIdx (reverse colors)) input)

walk :: String -> Int
walk [_] = 0
walk (a:b:cs) = dist (colIdx colors a) (colIdx colors b) + walk (b:cs)
    where dist x y = y - x + if y <= x then length colors else 0

colIdx :: String -> Char -> Int
colIdx colors = fromJust . (`elemIndex` colors)
