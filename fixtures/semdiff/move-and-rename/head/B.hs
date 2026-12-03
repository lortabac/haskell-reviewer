module B where

handle :: [Int] -> Int
handle xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
