import Debug.Trace (traceShow, traceShowId)

colors = "roygbv"

main = do
    input <- lines <$> readFile "inputs/04.txt"
    let subs = concatMap (`permutations` "") [1..8]
    print $ sum $ map (\i -> minimum $ map (cmpBarcode i) subs) input

cmpBarcode :: String -> String -> Int
cmpBarcode actual instr
    | and $ zipWith cmp actual (cycle instr) = length instr
    | otherwise = 10000000

cmp :: Char -> Char -> Bool
cmp '?' _ = True
cmp x y = x == y

permutations :: Int -> String -> [String]
permutations 0 s = [s]
permutations n s = concatMap (permutations (n - 1) . (: s)) colors
