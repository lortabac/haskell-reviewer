module A where

stay :: Int
stay = 1

movedF :: [Int] -> [Int]
movedF xs = filter even (map (+ 1) xs) ++ [1, 2, 3]
