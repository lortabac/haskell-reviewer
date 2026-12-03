module A where
go :: [Int] -> Int
go xs = goal + sum (map (\x -> x * 2) xs) + go (drop 1 xs)
  where goal = 3
