type Pass = (String, (Int, Int))

main = do
    (seed, params) <- parse <$> readFile "inputs/08.txt"
    putStrLn $ p1 params seed 1

p1 :: (Int, Int) -> String -> Int -> String
p1 p@(start, len) pass n
    | length pass >= start + len = (take len . drop (start - 1)) pass
    | otherwise = p1 p (pass ++ (reverse . take n . drop (n - 1)) pass) (n + 1)

parse :: String -> Pass
parse s = (seed, (read start, read len))
    where [seed, start, len] = map (last . words) (lines s)
