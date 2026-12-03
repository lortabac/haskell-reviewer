module A where

gamma :: [Int] -> Int
gamma xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
