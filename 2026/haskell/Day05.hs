import qualified Data.IntSet as S
import Control.Monad (replicateM)
import Numeric (showOct)

main = do
    input <- map (tail . init) . words <$> readFile "inputs/05.txt"
    let total = sum . S.elems
    print $ total $ S.fromList $ map (foldl press 0) $ replicateM 3 input
    print $ total $ spam input 0 S.empty

spam :: [String] -> Int -> S.IntSet -> S.IntSet
spam btns n vis
    | n `S.notMember` vis = foldr (spam btns . press n) (S.insert n vis) btns
    | otherwise = vis

press :: Int -> String -> Int
press n b = if length (show res) <= 4 then res else n
    where
      s = show n
      res = case b of
        [a]           -> read (s ++ [a])
        '*':p         -> n * read p
        '/':d         -> n `div` read d
        [f,'-','>',t] -> read [if c == f then t else c | c <- s]
        "oct"         -> read (showOct n "")
        "bksp"        -> n `div` 10
