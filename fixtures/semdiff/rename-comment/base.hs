module A where

process :: [Int] -> Int
process xs =
  -- process: keep the even ones, then sum (see process below).
  sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
