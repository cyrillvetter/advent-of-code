import qualified Data.IntMap as M
import qualified Data.IntSet as S
import Data.List.Split (splitOneOf)

type Graph = M.IntMap S.IntSet

main = do
    input <- map (map read . splitOneOf "-,") . lines <$> readFile "inputs/06.txt"
    print $ head $ M.keys $ disconnect $ foldl connect M.empty input

connect :: Graph -> [Int] -> Graph
connect g (x:xs) = foldl (\g (i, v) -> M.insertWith S.union i (S.singleton v) g) g connections
    where connections = map (x,) xs ++ map (,x) xs

disconnect :: Graph -> Graph
disconnect g
    | M.size g == 1 = g
    | otherwise = disconnect (M.map (S.filter (`M.notMember` delete)) keep)
    where (delete, keep) = M.partition (\s -> S.size s < 4) g
