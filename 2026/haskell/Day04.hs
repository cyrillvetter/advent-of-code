import Data.List (inits, nub)

main = do
    input <- lines <$> readFile "inputs/04.txt"
    print $ sum $ map barcode input
    print $ barcode $ concat input

barcode :: String -> Int
barcode bc = (+ 1) $ head $ filter (go 0) [0..]
    where
        go :: Int -> Int -> Bool
        go s e
            | s > e = True
            | otherwise = case nub $ filter (/= '?') $ pick s (e - s) bc of
                []  -> go (s + 1) e
                [_] -> go (s + 1) e
                _   -> False

pick :: Int -> Int -> [a] -> [a]
pick _ _ [] = []
pick a b l = case drop a l of
    []     -> []
    (x:xs) -> x : pick a b (drop b xs)
