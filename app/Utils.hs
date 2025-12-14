module Utils where

cut :: Int -> [a] -> [[a]]
-- cuts a list in sublists with `i` elements each, if possible
cut _ [] = []
cut i xs = take i xs : cut i (drop i xs)