import Data.List (inits, tails)

colors = "roygbv"

main = do
    input <- lines <$> readFile "inputs/04.txt"
    print input
