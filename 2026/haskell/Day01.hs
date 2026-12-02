import Data.List (group, sort, sortOn)

main = do
    input <- map read . lines <$> readFile "inputs/01.txt"
    print $ ids (take 3 . reverse) input
    print $ ids (take 3) input

ids :: ([Int] -> [Int]) -> [Int] -> Int
ids t = product . t . map head . sortOn length . group . sort
