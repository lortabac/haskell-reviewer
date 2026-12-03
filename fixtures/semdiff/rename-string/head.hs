module A where

handle :: [Int] -> Int
handle [] = error "handle: empty list"
handle xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
