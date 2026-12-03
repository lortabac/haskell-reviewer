module A where
-- | 'process' adds one to each and sums.
process :: [Int] -> Int
process xs = sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3 + maximum (0 : xs)
