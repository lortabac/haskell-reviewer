module A where

beta :: [Int] -> Int
beta xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3

alpha :: [Int] -> Int
alpha xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
