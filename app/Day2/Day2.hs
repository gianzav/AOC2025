module Day2.Day2 where

import Data.List (partition)

-- Source - https://stackoverflow.com/a
-- Posted by Steve
-- Retrieved 2025-12-11, License - CC BY-SA 2.5

wordsWhen :: (Char -> Bool) -> String -> [String]
wordsWhen p s = case dropWhile p s of
 "" -> []
 s' -> w : wordsWhen p s''
   where
     (w, s'') = break p s'

solve :: FilePath -> IO ()
solve file = do
  input <- readFile file
  let parsed = map parseRange $ wordsWhen (== ',') input
  putStrLn $ "Fast solve 1 " ++ (show $ solve1' parsed)
  putStrLn $ "Slow solve 1 " ++ (show $ solve1 parsed)
  -- print $ "Slow solve 2 " ++ (show $ solve2 parsed)

type Start = Integer

type End = Integer

data Range = Range Start End

parseRange :: String -> Range
parseRange s = Range (read start :: Integer) (read end :: Integer)
  where
    start : end : [] = wordsWhen (== '-') s

cut :: Int -> [a] -> [[a]]
-- cuts a list in sublists with `i` elements each, if possible
cut _ [] = []
cut i xs = take i xs : cut i (drop i xs)

-- check if the string is made by two equal substrings
isInvalid :: Int -> String -> Bool
isInvalid _ "" = False
isInvalid _ (x : []) = False
isInvalid i s = all (== h) parts
  where
    parts = cut i s
    h = head parts

getInvalids :: (String -> Bool) -> Range -> [Integer]
getInvalids fInvalid (Range left right) = filter (fInvalid . show) [left .. right]

halfLength :: [a] -> Int
halfLength s = ceiling $ (fromIntegral $ length s) / 2.0

solve' :: (String -> Bool) -> [Range] -> Integer
solve' f ranges = sum $ foldr (\r v -> v ++ getInvalids f r) [] ranges

solve1 :: [Range] -> Integer
solve1 = solve' (\s -> isInvalid (halfLength s) s)

solve2 :: [Range] -> Integer
solve2 = solve' (\s -> isInvalid' (halfLength s) s)
  where
    isInvalid' :: Int -> String -> Bool
    isInvalid' _ "" = False
    isInvalid' 0 _ = False
    isInvalid' i s = isInvalid i s || isInvalid' (i - 1) s


type Digits = [Int]

-- very ugly but does the job
toDigits :: Integer -> Digits
toDigits 0 = []
toDigits x = (fromIntegral x `rem` 10) : toDigits (x `div` 10)

fromDigits :: Digits -> Integer
fromDigits xs = foldr (\(e,d) acc -> acc+d*(10^e)) 0 (zip [0..] (map toInteger xs))

genNumbersFrom :: Integer -> [Integer]
genNumbersFrom x =
  if odd digits
    then genNumbersFrom (10 ^ digits)
    else
      [(10 ^ hl) * x + x | x <- [from..to]] ++ genNumbersFrom (10 ^ digits)
  where
    ds = toDigits x
    digits = length ds
    hl = digits `div` 2
    (left,right) = splitAt hl ds
    (left',right') = (fromDigits left, fromDigits right)
    from = if right' < left' then right'+1 else right'
    to = (10 ^ hl) - 1

-- generate all and only the invalid numbers in the given range
genNumbers :: Range -> [Integer]
genNumbers (Range start end) = takeWhile (<= end) $ genNumbersFrom start
  
-- Efficient version of solve1, generating only the invalid numbers
solve1' :: [Range] -> Integer
solve1' ranges = sum [x | r <- ranges, x <- genNumbers r]