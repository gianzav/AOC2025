module Day3.Day3 where
import Utils
import Data.Ord (Ord(max))

solve :: FilePath -> IO ()
solve file = do
    input <- readFile file
    let parsed = map parse $ lines input
    print "hello world"
    -- print $ solve1 parsed
    -- print $ solve2 parsed

parse :: String -> [Int]
parse s = map read $ cut 1 s

maxN :: Int -> [Int] -> [Int]
maxN n = take n . sortBy (comparing Data.Ord.Down)

solve1 x = undefined
solve2 x = undefined