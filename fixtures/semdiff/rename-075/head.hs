module A where
handle :: [Int] -> Int
handle xs = product (map (\y -> y * 2 + 1) (filter odd xs)) + length xs
