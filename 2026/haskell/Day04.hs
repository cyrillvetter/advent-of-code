main = do
    input <- lines <$> readFile "inputs/04.txt"
    print $ sum $ map instructions input
    print $ instructions $ concat input

instructions :: String -> Int
instructions bc = head [p + 1 | p <- [0..], all (compatible p) [0..p]]
    where compatible s e = oneChar (pick e (s - e) bc)

oneChar :: String -> Bool
oneChar s = case filter (/= '?') s of
    []     -> True
    (c:cs) -> all (== c) cs

pick :: Int -> Int -> [a] -> [a]
pick a b l = case drop a l of
    []     -> []
    (x:xs) -> x : pick a b (drop b xs)
