module A where

process :: [Int] -> Int
process [] = error "process: empty list"
process xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
