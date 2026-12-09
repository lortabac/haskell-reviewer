module B where

other :: Int
other = 2

movedF :: [Int] -> [Int]
movedF xs = filter even (map (+ 1) xs) ++ [1, 2, 3]
