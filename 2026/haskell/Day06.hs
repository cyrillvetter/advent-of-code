import qualified Data.IntMap as M
import qualified Data.IntSet as S
import Data.List.Split (splitOneOf)
import Data.Bifunctor (second)

type Graph = M.IntMap S.IntSet

main = do
    input <- map (map read . splitOneOf "-,") . lines <$> readFile "inputs/06.txt"
    print $ disconnect $ foldl connect M.empty input

connect :: Graph -> [Int] -> Graph
connect g (x:xs) = foldr (uncurry (M.insertWith S.union)) g connections
    where connections = map (second S.singleton) (map (x,) xs ++ map (,x) xs)

disconnect :: Graph -> Int
disconnect g = case M.toList g of
    [(n, _)] -> n
    _        -> disconnect (M.map (S.\\ M.keysSet gone) keep)
    where (gone, keep) = M.partition ((< 4) . S.size) g
