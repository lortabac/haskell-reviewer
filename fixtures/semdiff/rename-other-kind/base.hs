module A where

class C a where
  process :: [a] -> Int
  process xs = sum (map (\x -> 2 * 2 + 1) xs) + length xs * 3
