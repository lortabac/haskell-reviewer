module A where
run :: [Int] -> Int
run xs = goal + sum (map (\x -> x * 2) xs) + run (drop 1 xs)
  where goal = 3
