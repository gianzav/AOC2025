module Main where
import qualified Day1.Day1 as D1
import qualified Day2.Day2 as D2
import qualified Day3.Day3 as D3

data Solve = Solve (FilePath -> IO ()) FilePath

solves :: [(Integer, Solve)]
solves = zip [1..] [
    Solve D1.solve "app/Day1/input.txt",
    Solve D2.solve "app/Day2/input.txt",
    Solve D3.solve "app/Day3/input.txt"
    ]

main :: IO ()
main = mapM_ printSolve solves
    where
    printSolve :: (Integer, Solve) -> IO ()
    printSolve (i, Solve s f) = do
        putStrLn $ "---- Day " ++ show i ++ " ----"
        s f