module A where

class C a where

handle :: [a] -> Int
handle xs = sum (map (\x -> 2 * 2 + 1) xs) + length xs * 3
